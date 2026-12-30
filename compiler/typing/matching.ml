(**************************************************************************)
(*                                                                        *)
(*                                 OCaml                                  *)
(*                                                                        *)
(*             Xavier Leroy, projet Cristal, INRIA Rocquencourt           *)
(*                                                                        *)
(*   Copyright 1996 Institut National de Recherche en Informatique et     *)
(*     en Automatique.                                                    *)
(*                                                                        *)
(*   All rights reserved.  This file is distributed under the terms of    *)
(*   the GNU Lesser General Public License version 2.1, with the          *)
(*   special exception on linking described in the file LICENSE.          *)
(*                                                                        *)
(**************************************************************************)

(* Compilation of pattern matching *)

open Misc
open Asttypes
open Types
open Typedtree
open Lambda
open Parmatch
open Printf

let dbg = false

let int32_low = Int32.to_int Int32.min_int
let int32_high = Int32.to_int Int32.max_int

(* See Peyton-Jones, ``The Implementation of functional programming
   languages'', chapter 5. *)
(*
  Well, it was true at the beginning of the world.
  Now, see Lefessant-Maranget ``Optimizing Pattern-Matching'' ICFP'2001
*)

(*
   Compatibility predicate that considers potential rebindings of constructors
   of an extension type.

   "may_compat p q" returns false when p and q never admit a common instance;
   returns true when they may have a common instance.
*)

let equal_cd c1 c2 = Types.may_equal_constr c1 c2

let may_compat = Parmatch.Compat.compat ~equal_cd

and may_compats = Parmatch.Compat.compats ~equal_cd

(*
   Many functions on the various data structures of the algorithm :
     - Pattern matrices.
     - Default environments: mapping from matrices to exit numbers.
     - Contexts:  matrices whose column are partitioned into
       left and right.
     - Jump summaries: mapping from exit numbers to contexts
*)

let string_of_lam lam = Format.asprintf "%a" Printlambda.lambda lam

type matrix = pattern list list

let add_omega_column pss = List.map (fun ps -> omega :: ps) pss

type ctx = {left: pattern list; right: pattern list}

let pretty_ctx ctx =
  List.iter
    (fun {left; right} ->
      prerr_string "LEFT:";
      pretty_line left;
      prerr_string " RIGHT:";
      pretty_line right;
      prerr_endline "")
    ctx

let le_ctx c1 c2 = le_pats c1.left c2.left && le_pats c1.right c2.right

let lshift {left; right} =
  match right with
  | x :: xs -> {left = x :: left; right = xs}
  | _ -> assert false

let lforget {left; right} =
  match right with
  | _ :: xs -> {left = omega :: left; right = xs}
  | _ -> assert false

let rec small_enough n = function
  | [] -> true
  | _ :: rem -> if n <= 0 then false else small_enough (n - 1) rem

let ctx_lshift ctx =
  if small_enough 31 ctx then List.map lshift ctx
  else (* Context pruning *) get_mins le_ctx (List.map lforget ctx)

let rshift {left; right} =
  match left with
  | p :: ps -> {left = ps; right = p :: right}
  | _ -> assert false

let ctx_rshift ctx = List.map rshift ctx

(* Forget what the contexts know about the first column *)
let ctx_erase_first_col ctx =
  List.map
    (fun {left; right} ->
      match right with
      | _ :: right -> {left; right = omega :: right}
      | [] -> fatal_error "Matching.ctx_erase_first_col")
    ctx

let rec nchars n ps =
  if n <= 0 then ([], ps)
  else
    match ps with
    | p :: rem ->
      let chars, cdrs = nchars (n - 1) rem in
      (p :: chars, cdrs)
    | _ -> assert false

let rshift_num n {left; right} =
  let shifted, left = nchars n left in
  {left; right = shifted @ right}

let ctx_rshift_num n ctx = List.map (rshift_num n) ctx

(* Recombination of contexts (eg: (_,_)::p1::p2::rem ->  (p1,p2)::rem)
   All mutable fields are replaced by '_', since side-effects in
   guards can alter these fields *)

let combine {left; right} =
  match left with
  | p :: ps -> {left = ps; right = set_args_erase_mutable p right}
  | _ -> assert false

let ctx_combine ctx = List.map combine ctx

let ncols = function
  | [] -> 0
  | ps :: _ -> List.length ps

exception NoMatch
exception OrPat

let filter_matrix matcher pss =
  let rec filter_rec = function
    | (p :: ps) :: rem -> (
      match p.pat_desc with
      | Tpat_alias (p, _, _) -> filter_rec ((p :: ps) :: rem)
      | Tpat_var _ -> filter_rec ((omega :: ps) :: rem)
      | _ -> (
        let rem = filter_rec rem in
        try matcher p ps :: rem with
        | NoMatch -> rem
        | OrPat -> (
          match p.pat_desc with
          | Tpat_or (p1, p2, _) -> filter_rec [p1 :: ps; p2 :: ps] @ rem
          | _ -> assert false)))
    | [] -> []
    | _ ->
      pretty_matrix pss;
      fatal_error "Matching.filter_matrix"
  in
  filter_rec pss

let make_default matcher env =
  let rec make_rec = function
    | [] -> []
    | ([[]], i) :: _ -> [([[]], i)]
    | (pss, i) :: rem -> (
      let rem = make_rec rem in
      match filter_matrix matcher pss with
      | [] -> rem
      | [] :: _ -> ([[]], i) :: rem
      | pss -> (pss, i) :: rem)
  in
  make_rec env

let ctx_matcher p =
  let p = normalize_pat p in
  match p.pat_desc with
  | Tpat_construct (_, cstr, omegas) -> (
    fun q rem ->
      match q.pat_desc with
      | Tpat_construct (_, cstr', args)
      (* NB:  may_equal_constr considers (potential) constructor rebinding *)
        when Types.may_equal_constr cstr cstr' ->
        (p, args @ rem)
      | Tpat_any -> (p, omegas @ rem)
      | _ -> raise NoMatch)
  | (Tpat_constant _ | Tpat_interval _) when Parmatch.int_range p <> None -> (
    fun (* [p] is a piece of a split column; values matched by a context range
       that overlaps it may reach it. *)
          q
      rem
    ->
      match q.pat_desc with
      | (Tpat_constant _ | Tpat_interval _) when may_compat p q -> (p, rem)
      | Tpat_any -> (p, rem)
      | _ -> raise NoMatch)
  | Tpat_constant cst -> (
    fun q rem ->
      match q.pat_desc with
      | Tpat_constant cst' when const_compare cst cst' = 0 -> (p, rem)
      | Tpat_any -> (p, rem)
      | _ -> raise NoMatch)
  | Tpat_variant (lab, Some omega, _) -> (
    fun q rem ->
      match q.pat_desc with
      | Tpat_variant (lab', Some arg, _) when lab = lab' -> (p, arg :: rem)
      | Tpat_any -> (p, omega :: rem)
      | _ -> raise NoMatch)
  | Tpat_variant (lab, None, _) -> (
    fun q rem ->
      match q.pat_desc with
      | Tpat_variant (lab', None, _) when lab = lab' -> (p, rem)
      | Tpat_any -> (p, rem)
      | _ -> raise NoMatch)
  | Tpat_array omegas -> (
    let len = List.length omegas in
    fun q rem ->
      match q.pat_desc with
      | Tpat_array args when List.length args = len -> (p, args @ rem)
      | Tpat_any -> (p, omegas @ rem)
      | _ -> raise NoMatch)
  | Tpat_tuple omegas -> (
    let len = List.length omegas in
    fun q rem ->
      match q.pat_desc with
      | Tpat_tuple args when List.length args = len -> (p, args @ rem)
      | Tpat_any -> (p, omegas @ rem)
      | _ -> raise NoMatch)
  | Tpat_record (((_, lbl, _, _) :: _ as l), _, _rest) -> (
    (* Records are normalized *)
    let len = Array.length lbl.lbl_all in
    fun q rem ->
      match q.pat_desc with
      | Tpat_record (((_, lbl', _, _) :: _ as l'), _, _rest')
        when Array.length lbl'.lbl_all = len ->
        let l' = all_record_args l' in
        (p, List.fold_right (fun (_, _, p, _) r -> p :: r) l' rem)
      | Tpat_any -> (p, List.fold_right (fun (_, _, p, _) r -> p :: r) l rem)
      | _ -> raise NoMatch)
  | _ -> fatal_error "Matching.ctx_matcher"

let filter_ctx q ctx =
  let matcher = ctx_matcher q in

  let rec filter_rec = function
    | ({right = p :: ps} as l) :: rem -> (
      match p.pat_desc with
      | Tpat_or (p1, p2, _) ->
        filter_rec
          ({l with right = p1 :: ps} :: {l with right = p2 :: ps} :: rem)
      | Tpat_alias (p, _, _) -> filter_rec ({l with right = p :: ps} :: rem)
      | Tpat_var _ -> filter_rec ({l with right = omega :: ps} :: rem)
      | _ -> (
        let rem = filter_rec rem in
        try
          let to_left, right = matcher p ps in
          {left = to_left :: l.left; right} :: rem
        with NoMatch -> rem))
    | [] -> []
    | _ -> fatal_error "Matching.filter_ctx"
  in

  filter_rec ctx

let select_columns pss ctx =
  let n = ncols pss in
  List.fold_right
    (fun ps r ->
      List.fold_right
        (fun {left; right} r ->
          let transfert, right = nchars n right in
          try {left = lubs transfert ps @ left; right} :: r with Empty -> r)
        ctx r)
    pss []

let ctx_lub p ctx =
  List.fold_right
    (fun {left; right} r ->
      match right with
      | q :: rem -> ( try {left; right = lub p q :: rem} :: r with Empty -> r)
      | _ -> fatal_error "Matching.ctx_lub")
    ctx []

let ctx_match ctx pss =
  List.exists
    (fun {right = qs} -> List.exists (fun ps -> may_compats qs ps) pss)
    ctx

type jumps = (int * ctx list) list

let pretty_jumps (env : jumps) =
  match env with
  | [] -> ()
  | _ ->
    List.iter
      (fun (i, ctx) ->
        Printf.fprintf stderr "jump for %d\n" i;
        pretty_ctx ctx)
      env

let rec jumps_extract (i : int) = function
  | [] -> ([], [])
  | ((j, pss) as x) :: rem as all ->
    if i = j then (pss, rem)
    else if j < i then ([], all)
    else
      let r, rem = jumps_extract i rem in
      (r, x :: rem)

let rec jumps_remove (i : int) = function
  | [] -> []
  | (j, _) :: rem when i = j -> rem
  | x :: rem -> x :: jumps_remove i rem

let jumps_empty = []

and jumps_is_empty = function
  | [] -> true
  | _ -> false

let jumps_singleton i = function
  | [] -> []
  | ctx -> [(i, ctx)]

let jumps_add i pss jumps =
  match pss with
  | [] -> jumps
  | _ ->
    let rec add = function
      | [] -> [(i, pss)]
      | ((j, qss) as x) :: rem as all ->
        if (j : int) > i then x :: add rem
        else if j < i then (i, pss) :: all
        else (i, get_mins le_ctx (pss @ qss)) :: rem
    in
    add jumps

let rec jumps_union (env1 : (int * ctx list) list) env2 =
  match (env1, env2) with
  | [], _ -> env2
  | _, [] -> env1
  | ((i1, pss1) as x1) :: rem1, ((i2, pss2) as x2) :: rem2 ->
    if i1 = i2 then (i1, get_mins le_ctx (pss1 @ pss2)) :: jumps_union rem1 rem2
    else if i1 > i2 then x1 :: jumps_union rem1 env2
    else x2 :: jumps_union env1 rem2

let rec merge = function
  | env1 :: env2 :: rem -> jumps_union env1 env2 :: merge rem
  | envs -> envs

let rec jumps_unions envs =
  match envs with
  | [] -> []
  | [env] -> env
  | _ -> jumps_unions (merge envs)

let jumps_map f env = List.map (fun (i, pss) -> (i, f pss)) env

(* Pattern matching before any compilation *)

(* A case's right-hand side, kept as data until the fallthrough it may need
   is known. Encoding the guard as a term and recognizing it by shape
   afterwards would let normalization erase it: a guard that folds to false
   is not a missing guard. Simplification brings pattern variables into
   scope with lets, which must cover the guard as well as the body, so those
   accumulate here too, outermost first. *)
type action = {
  binds: (let_kind * Ident.t * Lambda.t) list;
  guard: (Lambda.t * Location.t) option;
  body: Lambda.t;
  loc: Lambda.branch_loc;
  inline_const_units: Ident.t list;
      (** Of the guard and the body, see {!Inline_const_units} *)
}

let unguarded ?(loc = no_branch_loc) ?(inline_const_units = []) body =
  {binds = []; guard = None; body; loc; inline_const_units}

let guarded ?(loc = no_branch_loc) ?(inline_const_units = []) ~guard
    ?(guard_loc = Location.none) body =
  {binds = []; guard = Some (guard, guard_loc); body; loc; inline_const_units}

(* Bring [id = e] into scope over the whole right-hand side. Like
   [Lambda.bind], an alias of a variable to itself is dropped. *)
let bind_action kind id e (a : action) =
  match e with
  | Lvar v when Ident.same v id -> a
  | _ -> {a with binds = (kind, id, e) :: a.binds}

let action_body_with ~fail ?(fail_loc = no_branch_loc) {binds; guard; body; loc}
    =
  let core =
    match guard with
    | None -> body
    | Some (g, g_loc) ->
      if_ ~loc:g_loc ~then_loc:loc ~else_loc:fail_loc g body fail
  in
  List.fold_right (fun (k, id, e) acc -> let_ k id e acc) binds core

(* For comparing actions by key. The stand-in for the fallthrough is a fresh
   variable, shared by both sides so the keys stay comparable, and impossible
   for a real action to mention. A constant such as unit would not do: it
   would make [when g => e] and [_ => if g then e else ()] compare equal, and
   merging those loses one evaluation of [g]. *)
let action_key_term ~fail a = action_body_with ~fail a

let action_free_variables {binds; guard; body; _} =
  let inner =
    match guard with
    | None -> Lambda_traverse.free_variables body
    | Some (g, _) ->
      Set_ident.union
        (Lambda_traverse.free_variables body)
        (Lambda_traverse.free_variables g)
  in
  List.fold_right
    (fun (_, id, e) acc ->
      Set_ident.union
        (Lambda_traverse.free_variables e)
        (Set_ident.remove id acc))
    binds inner

type pattern_matching = {
  mutable cases: (pattern list * action) list;
  args: (Lambda.t * let_kind) list;
  default: (matrix * int) list;
}

(* Pattern matching after application of both the or-pat rule and the
   mixture rule *)

type pm_or_compiled = {
  body: pattern_matching;
  handlers: (matrix * int * Ident.t list * pattern_matching) list;
  or_matrix: matrix;
}

type pm_half_compiled =
  | PmOr of pm_or_compiled
  | PmVar of pm_var_compiled
  | Pm of pattern_matching

and pm_var_compiled = {inside: pm_half_compiled; var_arg: Lambda.t}

type pm_half_compiled_info = {
  me: pm_half_compiled;
  matrix: matrix;
  top_default: (matrix * int) list;
}

let pretty_cases cases =
  List.iter
    (fun (ps, _l) ->
      List.iter
        (fun p ->
          prerr_string " ";
          prerr_string (Format.asprintf "%a" Parmatch.top_pretty p))
        ps;
      (*
      prerr_string " -> " ;
      Printlambda.lambda Format.str_formatter l ;
      prerr_string (Format.flush_str_formatter ()) ;
*)
      prerr_endline "")
    cases

let pretty_def def =
  prerr_endline "+++++ Defaults +++++";
  List.iter
    (fun (pss, i) ->
      Printf.fprintf stderr "Matrix for %d\n" i;
      pretty_matrix pss)
    def;
  prerr_endline "+++++++++++++++++++++"

let pretty_pm pm =
  pretty_cases pm.cases;
  if pm.default <> [] then pretty_def pm.default

let rec pretty_precompiled = function
  | Pm pm ->
    prerr_endline "++++ PM ++++";
    pretty_pm pm
  | PmVar x ->
    prerr_endline "++++ VAR ++++";
    pretty_precompiled x.inside
  | PmOr x ->
    prerr_endline "++++ OR ++++";
    pretty_pm x.body;
    pretty_matrix x.or_matrix;
    List.iter
      (fun (_, i, _, pm) ->
        eprintf "++ Handler %d ++\n" i;
        pretty_pm pm)
      x.handlers

let pretty_precompiled_res first nexts =
  pretty_precompiled first;
  List.iter
    (fun (e, pmh) ->
      eprintf "** DEFAULT %d **\n" e;
      pretty_precompiled pmh)
    nexts

(* Identifying some semantically equivalent lambda-expressions,
   Our goal here is also to
   find alpha-equivalent (simple) terms *)

(* However, as shown by PR#6359 such sharing may hinders the
   lambda-code invariant that all bound idents are unique,
   when switches are compiled to test sequences.
   The definitive fix is the systematic introduction of exit/catch
   in case action sharing is present.
*)

module Store_exp = Switch.Store (struct
  type t = Lambda.t * Lambda.branch_loc
  type key = Lambda.t
  let compare_key = compare
  let make_key (lam, _) = Lambda_traverse.make_key lam
end)

let tr_raw act =
  match Lambda_traverse.make_key act with
  | Some act -> act
  | None -> raise Exit

let same_actions = function
  | [] -> None
  | [(_, act)] -> Some act
  | (_, ((act0, _) as res0)) :: rem -> (
    try
      let raw_act0 = tr_raw act0 in
      let rec s_rec = function
        | [] -> Some res0
        | (_, (act, _)) :: rem ->
          if raw_act0 = tr_raw act then s_rec rem else None
      in
      s_rec rem
    with Exit -> None)

(* Test for swapping two clauses *)

let up_ok_action (a1 : action) (a2 : action) =
  let fail = Lambda.var (Ident.create "fallthrough") in
  (* [up_ok] lets overlapping rows with equal actions swap, which can leave one
     of them unreachable. An [@inline] constant is a literal here, so rows that
     use different units may look equal, but the import of the unreachable
     one's unit would be lost. *)
  Inline_const_units.same a1.inline_const_units a2.inline_const_units
  &&
    try tr_raw (action_key_term ~fail a1) = tr_raw (action_key_term ~fail a2)
    with Exit -> false

let up_ok (ps, act_p) l =
  List.for_all
    (fun (qs, act_q) -> up_ok_action act_p act_q || not (may_compats ps qs))
    l

(*
   The simplify function normalizes the first column of the match
     - records are expanded so that they possess all fields
     - aliases are removed and replaced by bindings in actions.
   However or-patterns are simplified differently,
     - aliases are not removed
     - or-patterns (_|p) are changed into _
*)

exception Var of pattern

let simplify_or p =
  let rec simpl_rec p =
    match p with
    | {pat_desc = Tpat_any | Tpat_var _} -> raise (Var p)
    | {pat_desc = Tpat_alias (q, id, s)} -> (
      try {p with pat_desc = Tpat_alias (simpl_rec q, id, s)}
      with Var q -> raise (Var {p with pat_desc = Tpat_alias (q, id, s)}))
    | {pat_desc = Tpat_or (p1, p2, o)} -> (
      let q1 = simpl_rec p1 in
      try
        let q2 = simpl_rec p2 in
        {p with pat_desc = Tpat_or (q1, q2, o)}
      with Var q2 -> raise (Var {p with pat_desc = Tpat_or (q1, q2, o)}))
    | {pat_desc = Tpat_record (lbls, closed, rest)} ->
      let all_lbls = all_record_args lbls in
      {p with pat_desc = Tpat_record (all_lbls, closed, rest)}
    | _ -> p
  in
  try simpl_rec p with Var p -> p

let bind_record_rest loc arg rest action =
  bind_action Strict rest.rest_ident
    (prim ~primitive:(Precord_rest rest.excluded_runtime_labels) ~args:[arg] loc)
    action

let simplify_cases args cls =
  match args with
  | [] -> assert false
  | (arg, _) :: _ ->
    let rec simplify = function
      | [] -> []
      | ((pat :: patl, action) as cl) :: rem -> (
        match pat.pat_desc with
        | Tpat_var (id, _) ->
          (omega :: patl, bind_action Alias id arg action) :: simplify rem
        | Tpat_any -> cl :: simplify rem
        | Tpat_alias (p, id, _) ->
          simplify ((p :: patl, bind_action Alias id arg action) :: rem)
        | Tpat_record ([], _, rest) ->
          let action =
            match rest with
            | None -> action
            | Some rest -> bind_record_rest pat.pat_loc arg rest action
          in
          (omega :: patl, action) :: simplify rem
        | Tpat_record (lbls, closed, rest) ->
          (* The rest is bound by [divide_record], together with the fields *)
          let full_pat =
            {
              pat with
              pat_desc = Tpat_record (all_record_args lbls, closed, rest);
            }
          in
          (full_pat :: patl, action) :: simplify rem
        | Tpat_or _ -> (
          let pat_simple = simplify_or pat in
          match pat_simple.pat_desc with
          | Tpat_or _ -> (pat_simple :: patl, action) :: simplify rem
          | _ -> simplify ((pat_simple :: patl, action) :: rem))
        | _ -> cl :: simplify rem)
      | _ -> assert false
    in

    simplify cls

(* Once matchings are simplified one can easily find
   their nature *)

let rec what_is_cases cases =
  match cases with
  | ({pat_desc = Tpat_any} :: _, _) :: rem -> what_is_cases rem
  | ({pat_desc = Tpat_var _ | Tpat_or (_, _, _) | Tpat_alias (_, _, _)} :: _, _)
    :: _ ->
    assert false (* applies to simplified matchings only *)
  | (p :: _, _) :: _ -> p
  | [] -> omega
  | _ -> assert false

(* A few operations on default environments *)
let as_matrix cases = get_mins le_pats (List.map (fun (ps, _) -> ps) cases)

let cons_default matrix raise_num default =
  match matrix with
  | [] -> default
  | _ -> (matrix, raise_num) :: default

let default_compat p def =
  List.fold_right
    (fun (pss, i) r ->
      let qss =
        List.fold_right
          (fun qs r ->
            match qs with
            | q :: rem when may_compat p q -> rem :: r
            | _ -> r)
          pss []
      in
      match qss with
      | [] -> r
      | _ -> (qss, i) :: r)
    def []

(* Or-pattern expansion, variables are a complication w.r.t. the article *)
let rec extract_vars r p =
  match p.pat_desc with
  | Tpat_var (id, _) -> Set_ident.add id r
  | Tpat_alias (p, id, _) -> extract_vars (Set_ident.add id r) p
  | Tpat_tuple pats -> List.fold_left extract_vars r pats
  | Tpat_record (lpats, _, rest) -> (
    let r = List.fold_left (fun r (_, _, p, _) -> extract_vars r p) r lpats in
    match rest with
    | None -> r
    | Some rest -> Set_ident.add rest.rest_ident r)
  | Tpat_dict entries ->
    List.fold_left (fun r {tdp_pattern} -> extract_vars r tdp_pattern) r entries
  | Tpat_construct (_, _, pats) -> List.fold_left extract_vars r pats
  | Tpat_array pats -> List.fold_left extract_vars r pats
  | Tpat_variant (_, Some p, _) -> extract_vars r p
  | Tpat_or (p, _, _) -> extract_vars r p
  | Tpat_constant _ | Tpat_interval _ | Tpat_any | Tpat_variant (_, None, _) ->
    r

exception Cannot_flatten

let mk_alpha_env arg aliases ids =
  List.map
    (fun id ->
      ( id,
        if List.mem id aliases then
          match arg with
          | Some v -> v
          | _ -> raise Cannot_flatten
        else Ident.create (Ident.name id) ))
    ids

let branch_pat_loc = function
  | Lambda.No_branch_loc -> Location.none
  | Branch_loc {pat_loc} -> pat_loc

let rec explode_or_pat arg patl mk_action rem vars aliases = function
  | {pat_desc = Tpat_or (p1, p2, _)} ->
    explode_or_pat arg patl mk_action
      (explode_or_pat arg patl mk_action rem vars aliases p2)
      vars aliases p1
  | {pat_desc = Tpat_alias (p, id, _)} ->
    explode_or_pat arg patl mk_action rem vars (id :: aliases) p
  | {pat_desc = Tpat_var (x, _)} as p ->
    let env = mk_alpha_env arg (x :: aliases) vars in
    (omega :: patl, mk_action p.pat_loc (List.map snd env)) :: rem
  | p ->
    let env = mk_alpha_env arg aliases vars in
    (alpha_pat env p :: patl, mk_action p.pat_loc (List.map snd env)) :: rem

let pm_free_variables {cases} =
  List.fold_right
    (fun (_, act) r -> Set_ident.union (action_free_variables act) r)
    cases Set_ident.empty

(* Basic grouping predicates *)
let pat_as_constr = function
  | {pat_desc = Tpat_construct (_, cstr, _)} -> cstr
  | _ -> fatal_error "Matching.pat_as_constr"

let group_constant = function
  | {pat_desc = Tpat_constant _ | Tpat_interval _} -> true
  | _ -> false

and group_constructor = function
  | {pat_desc = Tpat_construct (_, _, _)} -> true
  | _ -> false

and group_variant = function
  | {pat_desc = Tpat_variant (_, _, _)} -> true
  | _ -> false

and group_var = function
  | {pat_desc = Tpat_any} -> true
  | _ -> false

and group_tuple = function
  | {pat_desc = Tpat_tuple _ | Tpat_any} -> true
  | _ -> false

and group_record = function
  | {pat_desc = Tpat_record _ | Tpat_any} -> true
  | _ -> false

and group_array = function
  | {pat_desc = Tpat_array _} -> true
  | _ -> false

let get_group p =
  match p.pat_desc with
  | Tpat_any -> group_var
  | Tpat_constant _ | Tpat_interval _ -> group_constant
  | Tpat_construct _ -> group_constructor
  | Tpat_tuple _ -> group_tuple
  | Tpat_record _ -> group_record
  | Tpat_array _ -> group_array
  | Tpat_variant (_, _, _) -> group_variant
  | _ -> fatal_error "Matching.get_group"

(* A row starting with an or-pattern. An interval is precompiled like an
   or-pattern of its values when the rest of its row tests something: that is
   then compiled once, in a handler, instead of once per piece of the column. *)
let is_or p ps =
  match p.pat_desc with
  | Tpat_or _ -> true
  | Tpat_interval _ ->
    List.exists
      (fun q ->
        match q.pat_desc with
        | Tpat_any | Tpat_var _ -> false
        | _ -> true)
      ps
  | _ -> false

(* Conditions for appending to the Or matrix *)
let conda p q = not (may_compat p q)

and condb (act : action) ps qs = act.guard = None && Parmatch.le_pats qs ps

let or_ok p ps l =
  List.for_all
    (function
      | q :: qs, act when is_or q qs -> conda p q || condb act ps qs
      | _ -> true)
    l

(* Insert or append a pattern in the Or matrix *)

let equiv_pat p q = le_pat p q && le_pat q p

let rec get_equiv p l =
  match l with
  | ((q :: _, _) as cl) :: rem ->
    if equiv_pat p q then
      let others, rem = get_equiv p rem in
      (cl :: others, rem)
    else ([], l)
  | _ -> ([], l)

let insert_or_append p ps act ors no =
  let rec attempt seen = function
    | ((q :: qs, act_q) as cl) :: rem ->
      if is_or q qs then
        if may_compat p q then
          if
            Set_ident.is_empty (extract_vars Set_ident.empty p)
            && Set_ident.is_empty (extract_vars Set_ident.empty q)
            && equiv_pat p q
          then
            (* attempt insert, for equivalent orpats with no variables *)
            let _, not_e = get_equiv q rem in
            if
              or_ok p ps not_e
              &&
              (* check append condition for head of O *)
              List.for_all (* check insert condition for tail of O *)
                (fun cl ->
                  match cl with
                  | q :: _, _ -> not (may_compat p q)
                  | _ -> assert false)
                seen
            then
              (* insert *)
              (List.rev_append seen ((p :: ps, act) :: cl :: rem), no)
            else (* fail to insert or append *)
              (ors, (p :: ps, act) :: no)
          else if condb act_q ps qs then
            (* check condition (b) for append *)
            attempt (cl :: seen) rem
          else (ors, (p :: ps, act) :: no)
        else (* p # q, go on with append/insert *)
          attempt (cl :: seen) rem
      else
        (* q is not an or-pat, go on with append/insert *)
        attempt (cl :: seen) rem
    | _ ->
      (* [] in fact *)
      ((p :: ps, act) :: ors, no)
  in
  (* success in appending *)
  attempt [] ors

(* Reconstruct default information from half_compiled  pm list *)

let rec rebuild_matrix pmh =
  match pmh with
  | Pm pm -> as_matrix pm.cases
  | PmOr {or_matrix = m} -> m
  | PmVar x -> add_omega_column (rebuild_matrix x.inside)

let rec rebuild_default nexts def =
  match nexts with
  | [] -> def
  | (e, pmh) :: rem ->
    (add_omega_column (rebuild_matrix pmh), e) :: rebuild_default rem def

let rebuild_nexts arg nexts k =
  List.fold_right
    (fun (e, pm) k -> (e, PmVar {inside = pm; var_arg = arg}) :: k)
    nexts k

(*
  Split a matching.
    Splitting is first directed by or-patterns, then by
    tests (e.g. constructors)/variable transitions.

    The approach is greedy, every split function attempts to
    raise rows as much as possible in the top matrix,
    then splitting applies again to the remaining rows.

    Some precompilation of or-patterns and
    variable pattern occurs. Mostly this means that bindings
    are performed now,  being replaced by let-bindings
    in actions (cf. simplify_cases).

    Additionally, if the match argument is a variable, matchings whose
    first column is made of variables only are splitted further
    (cf. precompile_var).

*)

let rec split_or argo cls args def =
  let cls = simplify_cases args cls in

  let rec do_split before ors no = function
    | [] -> cons_next (List.rev before) (List.rev ors) (List.rev no)
    | ((p :: ps, act) as cl) :: rem ->
      if up_ok cl no then
        if is_or p ps then
          let ors, no = insert_or_append p ps act ors no in
          do_split before ors no rem
        else if up_ok cl ors then do_split (cl :: before) ors no rem
        else if or_ok p ps ors then do_split before (cl :: ors) no rem
        else do_split before ors (cl :: no) rem
      else do_split before ors (cl :: no) rem
    | _ -> assert false
  and cons_next yes yesor = function
    | [] -> precompile_or argo yes yesor args def []
    | rem ->
      let {me = next; matrix; top_default = def}, nexts =
        do_split [] [] [] rem
      in
      let idef = Lambda_exits.next_raise_count () in
      precompile_or argo yes yesor args
        (cons_default matrix idef def)
        ((idef, next) :: nexts)
  in

  do_split [] [] [] cls

(* Ultra-naive splitting, close to semantics, used for extension,
   as potential rebind prevents any kind of optimisation *)

and split_naive cls args def k =
  let rec split_exc cstr0 yes = function
    | [] ->
      let yes = List.rev yes in
      ( {
          me = Pm {cases = yes; args; default = def};
          matrix = as_matrix yes;
          top_default = def;
        },
        k )
    | ((p :: _, _) as cl) :: rem ->
      if group_constructor p then
        let cstr = pat_as_constr p in
        if cstr = cstr0 then split_exc cstr0 (cl :: yes) rem
        else
          let yes = List.rev yes in
          let {me = next; matrix; top_default = def}, nexts =
            split_exc cstr [cl] rem
          in
          let idef = Lambda_exits.next_raise_count () in
          let def = cons_default matrix idef def in
          ( {
              me = Pm {cases = yes; args; default = def};
              matrix = as_matrix yes;
              top_default = def;
            },
            (idef, next) :: nexts )
      else
        let yes = List.rev yes in
        let {me = next; matrix; top_default = def}, nexts =
          split_noexc [cl] rem
        in
        let idef = Lambda_exits.next_raise_count () in
        let def = cons_default matrix idef def in
        ( {
            me = Pm {cases = yes; args; default = def};
            matrix = as_matrix yes;
            top_default = def;
          },
          (idef, next) :: nexts )
    | _ -> assert false
  and split_noexc yes = function
    | [] -> precompile_var args (List.rev yes) def k
    | ((p :: _, _) as cl) :: rem ->
      if group_constructor p then
        let yes = List.rev yes in
        let {me = next; matrix; top_default = def}, nexts =
          split_exc (pat_as_constr p) [cl] rem
        in
        let idef = Lambda_exits.next_raise_count () in
        precompile_var args yes
          (cons_default matrix idef def)
          ((idef, next) :: nexts)
      else split_noexc (cl :: yes) rem
    | _ -> assert false
  in

  match cls with
  | [] -> assert false
  | ((p :: _, _) as cl) :: rem ->
    if group_constructor p then split_exc (pat_as_constr p) [cl] rem
    else split_noexc [cl] rem
  | _ -> assert false

and split_constr cls args def k =
  let ex_pat = what_is_cases cls in
  match ex_pat.pat_desc with
  | Tpat_any -> precompile_var args cls def k
  | Tpat_construct (_, {cstr_kind = Extension_constructor _}, _) ->
    split_naive cls args def k
  | _ -> (
    let group = get_group ex_pat in

    let rec split_ex yes no = function
      | [] -> (
        let yes = List.rev yes and no = List.rev no in
        match no with
        | [] ->
          ( {
              me = Pm {cases = yes; args; default = def};
              matrix = as_matrix yes;
              top_default = def;
            },
            k )
        | cl :: rem -> (
          match yes with
          | [] ->
            (* Could not success in raising up a constr matching up *)
            split_noex [cl] [] rem
          | _ ->
            let {me = next; matrix; top_default = def}, nexts =
              split_noex [cl] [] rem
            in
            let idef = Lambda_exits.next_raise_count () in
            let def = cons_default matrix idef def in
            ( {
                me = Pm {cases = yes; args; default = def};
                matrix = as_matrix yes;
                top_default = def;
              },
              (idef, next) :: nexts )))
      | ((p :: _, _) as cl) :: rem ->
        if group p && up_ok cl no then split_ex (cl :: yes) no rem
        else split_ex yes (cl :: no) rem
      | _ -> assert false
    and split_noex yes no = function
      | [] -> (
        let yes = List.rev yes and no = List.rev no in
        match no with
        | [] -> precompile_var args yes def k
        | cl :: rem ->
          let {me = next; matrix; top_default = def}, nexts =
            split_ex [cl] [] rem
          in
          let idef = Lambda_exits.next_raise_count () in
          precompile_var args yes
            (cons_default matrix idef def)
            ((idef, next) :: nexts))
      | [((ps, _) as cl)] when List.for_all group_var ps && yes <> [] ->
        (* This enables an extra division in some frequent cases :
           last row is made of variables only *)
        split_noex yes (cl :: no) []
      | ((p :: _, _) as cl) :: rem ->
        if (not (group p)) && up_ok cl no then split_noex (cl :: yes) no rem
        else split_noex yes (cl :: no) rem
      | _ -> assert false
    in

    match cls with
    | ((p :: _, _) as cl) :: rem ->
      if group p then split_ex [cl] [] rem else split_noex [cl] [] rem
    | _ -> assert false)

and precompile_var args cls def k =
  match args with
  | [] -> assert false
  | _ :: (((Lvar v as av), _) as arg) :: rargs -> (
    match cls with
    | [_] ->
      (* as splitted as it can *)
      dont_precompile_var args cls def k
    | _ -> (
      (* Precompile *)
      let var_cls =
        List.map
          (fun (ps, act) ->
            match ps with
            | _ :: ps -> (ps, act)
            | _ -> assert false)
          cls
      and var_def = make_default (fun _ rem -> rem) def in
      let {me = first; matrix}, nexts =
        split_or (Some v) var_cls (arg :: rargs) var_def
      in

      (* Compute top information *)
      match nexts with
      | [] ->
        (* If you need *)
        dont_precompile_var args cls def k
      | _ ->
        let rfirst =
          {
            me = PmVar {inside = first; var_arg = av};
            matrix = add_omega_column matrix;
            top_default = rebuild_default nexts def;
          }
        and rnexts = rebuild_nexts av nexts k in
        (rfirst, rnexts)))
  | _ -> dont_precompile_var args cls def k

and dont_precompile_var args cls def k =
  ( {
      me = Pm {cases = cls; args; default = def};
      matrix = as_matrix cls;
      top_default = def;
    },
    k )

and precompile_or argo cls ors args def k =
  match ors with
  | [] -> split_constr cls args def k
  | _ ->
    let rec do_cases = function
      | (orp :: patl, action) :: rem when is_or orp patl ->
        let others, rem = get_equiv orp rem in
        let orpm =
          {
            cases =
              (patl, action)
              :: List.map
                   (function
                     | _ :: ps, action -> (ps, action)
                     | _ -> assert false)
                   others;
            args =
              (match args with
              | _ :: r -> r
              | _ -> assert false);
            default = default_compat orp def;
          }
        in
        let vars =
          Set_ident.elements
            (Set_ident.inter
               (extract_vars Set_ident.empty orp)
               (pm_free_variables orpm))
        in
        let or_num = Lambda_exits.next_raise_count () in
        let new_patl = Parmatch.omega_list patl in

        let mk_new_action pat_loc vs =
          let loc =
            if others = [] then
              let pat_loc =
                if has_loc pat_loc then pat_loc else branch_pat_loc action.loc
              in
              branch_loc ~pat_loc Location.none
            else no_branch_loc
          in
          unguarded ~loc (staticraise or_num (List.map (fun v -> var v) vs))
        in

        let body, handlers = do_cases rem in
        ( explode_or_pat argo new_patl mk_new_action body vars [] orp,
          let mat = [[orp]] in
          (mat, or_num, vars, orpm) :: handlers )
      | cl :: rem ->
        let new_ord, new_to_catch = do_cases rem in
        (cl :: new_ord, new_to_catch)
      | [] -> ([], [])
    in

    let end_body, handlers = do_cases ors in
    let matrix = as_matrix (cls @ ors)
    and body = {cases = cls @ end_body; args; default = def} in
    ( {me = PmOr {body; handlers; or_matrix = matrix}; matrix; top_default = def},
      k )

let split_precompile argo pm =
  let {me = next}, nexts = split_or argo pm.cases pm.args pm.default in
  if
    dbg
    && (nexts <> []
       ||
       match next with
       | PmOr _ -> true
       | _ -> false)
  then (
    prerr_endline "** SPLIT **";
    pretty_pm pm;
    pretty_precompiled_res next nexts);
  (next, nexts)

(* General divide functions *)

let add_line patl_action pm =
  pm.cases <- patl_action :: pm.cases;
  pm

type cell = {pm: pattern_matching; ctx: ctx list; pat: pattern}

let add make_matching_fun division eq_key key patl_action args =
  try
    let _, cell = List.find (fun (k, _) -> eq_key key k) division in
    cell.pm.cases <- patl_action :: cell.pm.cases;
    division
  with Not_found ->
    let cell = make_matching_fun args in
    cell.pm.cases <- [patl_action];
    (key, cell) :: division

let divide make eq_key get_key get_args ctx pm =
  let rec divide_rec = function
    | (p :: patl, action) :: rem ->
      let this_match = divide_rec rem in
      add (make p pm.default ctx) this_match eq_key (get_key p)
        (get_args p patl, action)
        pm.args
    | _ -> []
  in

  divide_rec pm.cases

let divide_line make_ctx make get_args pat ctx pm =
  let rec divide_rec = function
    | (p :: patl, action) :: rem ->
      let this_match = divide_rec rem in
      add_line (get_args p patl, action) this_match
    | _ -> make pm.default pm.args
  in

  {pm = divide_rec pm.cases; ctx = make_ctx ctx; pat}

(* Then come various functions,
   There is one set of functions per matching style
   (constants, constructors etc.)

   - matcher functions are arguments to make_default (for default handlers)
   They may raise NoMatch or OrPat and perform the full
   matching (selection + arguments).


   - get_args and get_key are for the compiled matrices, note that
   selection and getting arguments are separated.

   - make_ _matching combines the previous functions for producing
   new  ``pattern_matching'' records.
*)

(* The key of a constant column is a range of constants: [(c, c)] for a
   constant [c], and the bounds of a piece of a split interval column. *)
let int_key = function
  | ( (Asttypes.Const_int lo | Const_char lo),
      (Asttypes.Const_int hi | Const_char hi) ) ->
    Some (lo, hi)
  | _ -> None

let rec matcher_const ((c1, c2) as key) p rem =
  match p.pat_desc with
  | Tpat_or (p1, p2, _) -> (
    try matcher_const key p1 rem with NoMatch -> matcher_const key p2 rem)
  | (Tpat_constant _ | Tpat_interval _) when Parmatch.int_range p <> None -> (
    match (int_key key, Parmatch.int_range p) with
    | Some (lo, hi), Some (a, b) ->
      if a <= lo && hi <= b then rem
      else if b < lo || hi < a then raise NoMatch
      else fatal_error "Matching.matcher_const: range across a piece"
    | _ -> raise NoMatch)
  | Tpat_constant c when const_compare c c1 = 0 && const_compare c c2 = 0 -> rem
  | Tpat_any -> rem
  | _ -> raise NoMatch

let get_key_constant caller = function
  | {pat_desc = Tpat_constant cst} -> (cst, cst)
  | {pat_desc = Tpat_interval (lo, hi)} -> (lo, hi)
  | p ->
    prerr_endline ("BAD: " ^ caller);
    pretty_pat p;
    assert false

let get_args_constant _ rem = rem

let make_constant_matching p def ctx = function
  | [] -> fatal_error "Matching.make_constant_matching"
  | _ :: argl ->
    let def = make_default (matcher_const (get_key_constant "make" p)) def
    and ctx = filter_ctx p ctx in
    {pm = {cases = []; args = argl; default = def}; ctx; pat = normalize_pat p}

(* The int and char ranges of the first column of the cases and of the default
   matrices, when one of them is an interval. *)
let column_int_ranges m =
  let has_interval = ref false in
  let rec heads p acc =
    match p.pat_desc with
    | Tpat_alias (p, _, _) -> heads p acc
    | Tpat_or (p1, p2, _) -> heads p1 (heads p2 acc)
    | _ -> (
      (match p.pat_desc with
      | Tpat_interval _ -> has_interval := true
      | _ -> ());
      match Parmatch.int_range p with
      | Some r -> r :: acc
      | None -> acc)
  in
  let rows acc pss =
    List.fold_left
      (fun acc -> function
        | p :: _ -> heads p acc
        | [] -> acc)
      acc pss
  in
  let ranges = rows [] (List.map fst m.cases) in
  let ranges =
    List.fold_left (fun acc (pss, _) -> rows acc pss) ranges m.default
  in
  if !has_interval then Some ranges else None

(* Divides a column with intervals into pieces cut at the bounds of all its
   ranges, so that each range covers whole pieces. A case goes to every piece
   its head covers; the number of pieces depends on the number of patterns,
   not on the width of the ranges. *)
let divide_constant_ranges ranges ctx m =
  let cuts =
    List.fold_left (fun acc (lo, hi) -> lo :: (hi + 1) :: acc) [] ranges
    |> List.sort_uniq compare |> Array.of_list
  in
  let n = Array.length cuts - 1 in
  let index x =
    (* position of [x] in [cuts] *)
    let rec search lo hi =
      let mid = (lo + hi) / 2 in
      if cuts.(mid) = x then mid
      else if cuts.(mid) < x then search (mid + 1) hi
      else search lo (mid - 1)
    in
    search 0 n
  in
  let rows = Array.make n [] and heads = Array.make n None in
  List.iter
    (fun (patl, action) ->
      match patl with
      | p :: patl -> (
        match Parmatch.int_range p with
        | Some (lo, hi) ->
          for i = index lo to index (hi + 1) - 1 do
            rows.(i) <- (get_args_constant p patl, action) :: rows.(i);
            if heads.(i) = None then heads.(i) <- Some p
          done
        | None -> ignore (get_key_constant "divide" p))
      | [] -> fatal_error "Matching.divide_constant_ranges")
    m.cases;
  let cells = ref [] in
  for i = n - 1 downto 0 do
    match heads.(i) with
    | Some p ->
      let p = Parmatch.make_int_range p cuts.(i) (cuts.(i + 1) - 1) in
      let cell = make_constant_matching p m.default ctx m.args in
      cell.pm.cases <- List.rev rows.(i);
      cells := (get_key_constant "divide" p, cell) :: !cells
    | None -> ()
  done;
  !cells

let divide_constant ctx m =
  match column_int_ranges m with
  | Some ranges -> divide_constant_ranges ranges ctx m
  | None ->
    divide make_constant_matching
      (fun (c, _) (d, _) -> const_compare c d = 0)
      (get_key_constant "divide")
      get_args_constant ctx m

(* Matching against a constructor *)

let make_field_args ~fld_info loc binding_kind arg first_pos last_pos argl =
  let rec make_args pos =
    if pos > last_pos then argl
    else
      (prim ~primitive:(Pfield (pos, fld_info)) ~args:[arg] loc, binding_kind)
      :: make_args (pos + 1)
  in
  make_args first_pos

let get_key_constr = function
  | {pat_desc = Tpat_construct (_, cstr, _)} -> cstr
  | _ -> assert false

let get_args_constr p rem =
  match p with
  | {pat_desc = Tpat_construct (_, _, args)} -> args @ rem
  | _ -> assert false

(* NB: matcher_constr applies to default matrices.

       In that context, matching by constructors of extensible
       types degrades to arity checking, due to potential rebinding.
       This comparison is performed by Types.may_equal_constr.
*)

let matcher_constr cstr =
  match cstr.cstr_arity with
  | 0 ->
    let rec matcher_rec q rem =
      match q.pat_desc with
      | Tpat_or (p1, p2, _) -> (
        try matcher_rec p1 rem with NoMatch -> matcher_rec p2 rem)
      | Tpat_construct (_, cstr', []) when Types.may_equal_constr cstr cstr' ->
        rem
      | Tpat_any -> rem
      | _ -> raise NoMatch
    in
    matcher_rec
  | 1 ->
    let rec matcher_rec q rem =
      match q.pat_desc with
      | Tpat_or (p1, p2, _) -> (
        let r1 = try Some (matcher_rec p1 rem) with NoMatch -> None
        and r2 = try Some (matcher_rec p2 rem) with NoMatch -> None in
        match (r1, r2) with
        | None, None -> raise NoMatch
        | Some r1, None -> r1
        | None, Some r2 -> r2
        | Some (a1 :: _), Some (a2 :: _) ->
          {a1 with pat_loc = Location.none; pat_desc = Tpat_or (a1, a2, None)}
          :: rem
        | _, _ -> assert false)
      | Tpat_construct (_, cstr', [arg]) when Types.may_equal_constr cstr cstr'
        ->
        arg :: rem
      | Tpat_any -> omega :: rem
      | _ -> raise NoMatch
    in
    matcher_rec
  | _ -> (
    fun q rem ->
      match q.pat_desc with
      | Tpat_or (_, _, _) -> raise OrPat
      | Tpat_construct (_, cstr', args) when Types.may_equal_constr cstr cstr'
        ->
        args @ rem
      | Tpat_any -> Parmatch.omegas cstr.cstr_arity @ rem
      | _ -> raise NoMatch)

let make_constr_matching p def ctx = function
  | [] -> fatal_error "Matching.make_constr_matching"
  | (arg, _mut) :: argl ->
    let cstr = pat_as_constr p in
    let payload_is_unboxed = Datarepr.constructor_payload_is_unboxed cstr in
    let newargs =
      if
        cstr.cstr_inlined <> None || (payload_is_unboxed && cstr.cstr_args <> [])
      then (arg, Alias) :: argl
      else
        match cstr.cstr_kind with
        | Ordinary_constructor _
          when cstr.cstr_args <> []
               && Datarepr.constructor_has_optional_shape cstr ->
          (* The payload is unwrapped unless its type rules out the object
             that represents [Some] of undefined. The patterns can't rule it
             out: a switch on the payload gets a case for each constructor,
             from the default rows of the match for those the patterns don't
             name, and takes its last case without a test, so the object can
             reach any arm. *)
          let from_option =
            match p.pat_desc with
            | Tpat_construct (_, _, [{pat_type; pat_env}])
              when Typeopt.type_cannot_contain_undefined pat_type pat_env ->
              Pval_from_option_not_nest
            | _ -> Pval_from_option
          in
          (prim ~primitive:from_option ~args:[arg] p.pat_loc, Alias) :: argl
        | Ordinary_constructor _ ->
          make_field_args p.pat_loc Alias arg 0 (cstr.cstr_arity - 1) argl
            ~fld_info:(if cstr.cstr_name = "::" then Fld_cons else Fld_variant)
        | Extension_constructor _ ->
          make_field_args p.pat_loc Alias arg 1 cstr.cstr_arity argl
            ~fld_info:Fld_extension
    in
    {
      pm =
        {
          cases = [];
          args = newargs;
          default = make_default (matcher_constr cstr) def;
        };
      ctx = filter_ctx p ctx;
      pat = normalize_pat p;
    }

let rec all_same_pat_loc loc = function
  | [] -> true
  | (_, act') :: rest ->
    branch_pat_loc act'.loc = loc && all_same_pat_loc loc rest

let single_arm_loc cases fallback =
  match cases with
  | [] -> fallback
  | (_, act) :: rest ->
    let loc = branch_pat_loc act.loc in
    if has_loc loc && all_same_pat_loc loc rest then loc else fallback

let relocate_cell_args ~switch_loc ~orig_args (cell : cell) =
  if cell.pm.args == orig_args then cell
  else
    let loc = single_arm_loc cell.pm.cases switch_loc in
    let rec relocate args =
      if args == orig_args then args
      else
        match args with
        | [] -> []
        | (Lprim {primitive; args = pargs; loc = pr_loc}, str) :: rest ->
          let rest' = relocate rest in
          if pr_loc == loc && rest' == rest then args
          else (prim ~primitive ~args:pargs loc, str) :: rest'
        | hd :: rest ->
          let rest' = relocate rest in
          if rest' == rest then args else hd :: rest'
    in
    let args' = relocate cell.pm.args in
    if args' == cell.pm.args then cell
    else {cell with pm = {cell.pm with args = args'}}

let rec relocate_cells ~switch_loc ~orig_args = function
  | [] as xs -> xs
  | ((key, cell) as pair) :: rest as xs ->
    let cell' = relocate_cell_args ~switch_loc ~orig_args cell in
    let rest' = relocate_cells ~switch_loc ~orig_args rest in
    if cell' == cell && rest' == rest then xs
    else (if cell' == cell then pair else (key, cell')) :: rest'

let divide_constructor ~switch_loc ctx pm =
  let orig_args =
    match pm.args with
    | _ :: argl -> argl
    | [] -> []
  in
  let cells =
    divide make_constr_matching Types.same_constructor get_key_constr
      get_args_constr ctx pm
  in
  relocate_cells ~switch_loc ~orig_args cells

(* Matching against a variant *)

let rec matcher_variant_const lab p rem =
  match p.pat_desc with
  | Tpat_or (p1, p2, _) -> (
    try matcher_variant_const lab p1 rem
    with NoMatch -> matcher_variant_const lab p2 rem)
  | Tpat_variant (lab1, _, _) when lab1 = lab -> rem
  | Tpat_any -> rem
  | _ -> raise NoMatch

let make_variant_matching_constant p lab def ctx = function
  | [] -> fatal_error "Matching.make_variant_matching_constant"
  | _ :: argl ->
    let def = make_default (matcher_variant_const lab) def
    and ctx = filter_ctx p ctx in
    {pm = {cases = []; args = argl; default = def}; ctx; pat = normalize_pat p}

let matcher_variant_nonconst lab p rem =
  match p.pat_desc with
  | Tpat_or (_, _, _) -> raise OrPat
  | Tpat_variant (lab1, Some arg, _) when lab1 = lab -> arg :: rem
  | Tpat_any -> omega :: rem
  | _ -> raise NoMatch

let make_variant_matching_nonconst p lab def ctx = function
  | [] -> fatal_error "Matching.make_variant_matching_nonconst"
  | (arg, _mut) :: argl ->
    let def = make_default (matcher_variant_nonconst lab) def
    and ctx = filter_ctx p ctx in
    {
      pm =
        {
          cases = [];
          args =
            ( prim
                ~primitive:(Pfield (1, Fld_poly_var_content))
                ~args:[arg] p.pat_loc,
              Alias )
            :: argl;
          default = def;
        };
      ctx;
      pat = normalize_pat p;
    }

let divide_variant ~switch_loc row ctx {cases = cl; args = al; default = def} =
  let orig_args =
    match al with
    | _ :: argl -> argl
    | [] -> []
  in
  let row = Btype.row_repr row in
  let rec divide = function
    | (({pat_desc = Tpat_variant (lab, pato, _)} as p) :: patl, action) :: rem
      -> (
      let variants = divide rem in
      if
        try Btype.row_field_repr (List.assoc lab row.row_fields) = Rabsent
        with Not_found -> true
      then variants
      else
        (* key: label of the variant case, and whether it is constant *)
        let ( = ) ((a : string), (b : bool)) (c, d) = a = c && b = d in
        match pato with
        | None ->
          add
            (make_variant_matching_constant p lab def ctx)
            variants ( = ) (lab, true) (patl, action) al
        | Some pat ->
          add
            (make_variant_matching_nonconst p lab def ctx)
            variants ( = ) (lab, false)
            (pat :: patl, action)
            al)
    | _ -> []
  in
  let variants = divide cl in
  relocate_cells ~switch_loc ~orig_args variants

(*
  Three ``no-test'' cases
  *)

(* Matching against a variable *)

let get_args_var _ rem = rem

let make_var_matching def = function
  | [] -> fatal_error "Matching.make_var_matching"
  | _ :: argl ->
    {cases = []; args = argl; default = make_default get_args_var def}

let divide_var ctx pm =
  divide_line ctx_lshift make_var_matching get_args_var omega ctx pm

(* Matching against a tuple pattern *)

let get_args_tuple arity p rem =
  match p with
  | {pat_desc = Tpat_any} -> omegas arity @ rem
  | {pat_desc = Tpat_tuple args} -> args @ rem
  | _ -> assert false

let matcher_tuple arity p rem =
  match p.pat_desc with
  | Tpat_or (_, _, _) -> raise OrPat
  | Tpat_any | Tpat_var _ -> omegas arity @ rem
  | Tpat_tuple args when List.length args = arity -> args @ rem
  | _ -> raise NoMatch

let make_tuple_matching loc arity def = function
  | [] -> fatal_error "Matching.make_tuple_matching"
  | (arg, _mut) :: argl ->
    let rec make_args pos =
      if pos >= arity then argl
      else
        (prim ~primitive:(Pfield (pos, Fld_tuple)) ~args:[arg] loc, Alias)
        :: make_args (pos + 1)
    in
    {
      cases = [];
      args = make_args 0;
      default = make_default (matcher_tuple arity) def;
    }

let divide_tuple ~switch_loc arity p ctx pm =
  let loc = single_arm_loc pm.cases switch_loc in
  divide_line (filter_ctx p)
    (make_tuple_matching loc arity)
    (get_args_tuple arity) p ctx pm

(* Matching against a record pattern *)

let record_matching_line num_fields lbl_pat_list =
  let patv = Array.make num_fields omega in
  List.iter (fun (_, lbl, pat, _) -> patv.(lbl.lbl_pos) <- pat) lbl_pat_list;
  Array.to_list patv

let get_args_record num_fields p rem =
  match p with
  | {pat_desc = Tpat_any} -> record_matching_line num_fields [] @ rem
  | {pat_desc = Tpat_record (lbl_pat_list, _, _rest)} ->
    record_matching_line num_fields lbl_pat_list @ rem
  | _ -> assert false

let matcher_record num_fields p rem =
  match p.pat_desc with
  | Tpat_or (_, _, _) -> raise OrPat
  | Tpat_any | Tpat_var _ -> record_matching_line num_fields [] @ rem
  | Tpat_record ([], _, _rest) when num_fields = 0 -> rem
  | Tpat_record (((_, lbl, _, _) :: _ as lbl_pat_list), _, _rest)
    when Array.length lbl.lbl_all = num_fields ->
    record_matching_line num_fields lbl_pat_list @ rem
  | _ -> raise NoMatch

(* The fields whose patterns still bind variables next to a rest after
   [bind_record_fields_and_rest] moves untested bindings into the action. *)
let fields_bound_next_to_rest cases =
  let add_bound positions (_, lbl, pat, _) =
    if Set_ident.is_empty (extract_vars Set_ident.empty pat) then positions
    else lbl.lbl_pos :: positions
  in
  List.fold_left
    (fun positions (patl, _) ->
      match patl with
      | {pat_desc = Tpat_record (lbls, _, Some _)} :: _ ->
        List.fold_left add_bound positions lbls
      | _ -> positions)
    [] cases

(* The read of the field [lbl] of the record [arg] *)
let record_field_access loc lbl arg =
  match lbl.lbl_repres with
  | Record_regular | Record_array ->
    prim
      ~primitive:(Pfield (lbl.lbl_pos, Lambda.fld_record lbl.lbl_runtime_name))
      ~args:[arg] loc
  | Record_inlined _ ->
    prim
      ~primitive:
        (Pfield (lbl.lbl_pos, Lambda.fld_record_inline lbl.lbl_runtime_name))
      ~args:[arg] loc
  | Record_unboxed _ -> arg
  | Record_extension ->
    prim
      ~primitive:
        (Pfield
           (lbl.lbl_pos + 1, Lambda.fld_record_extension lbl.lbl_runtime_name))
      ~args:[arg] loc

let make_record_matching loc all_labels ~bound_next_to_rest def = function
  | [] -> fatal_error "Matching.make_record_matching"
  | (arg, _mut) :: argl ->
    let rec make_args pos =
      if pos >= Array.length all_labels then argl
      else
        let lbl = all_labels.(pos) in
        let access = record_field_access loc lbl arg in
        let str =
          match lbl.lbl_mut with
          | Mutable -> StrictOpt
          | Immutable ->
            (* The rest is a copy made at the destructuring, and a field whose
               pattern binds variables next to it is read when the record is
               matched: the record may be another view of a mutable one, or be
               written by JavaScript. *)
            if List.mem pos bound_next_to_rest then StrictOpt else Alias
        in
        (access, str) :: make_args (pos + 1)
    in
    let nfields = Array.length all_labels in
    let def = make_default (matcher_record nfields) def in
    {cases = []; args = make_args 0; default = def}

(* Bind an untested field next to a rest. The destructuring reads the
   field once, so use its binding for aliases and for nested projections:
   [{inner: {i}, ...rest}] binds [inner] with [rest], then [i] from [inner]
   before the guard or body. Tests and nested rest copies must still run
   through the matcher, before the outer copy. *)
let field_bindings pat action =
  let exception Needs_match in
  let rec collect pat action =
    match pat.pat_desc with
    | Tpat_any -> None
    | Tpat_var (id, _) -> Some (id, action)
    | Tpat_alias (inner, id, _) -> (
      match collect inner action with
      | None -> Some (id, action)
      | Some (v, action) -> Some (v, bind_action Alias id (var v) action))
    | Tpat_record (fields, _, None) ->
      let id = Ident.create "match" in
      let bind_field (_, lbl, p, _) action =
        match collect p action with
        | None -> action
        | Some (v, action) ->
          let kind =
            match lbl.lbl_mut with
            | Mutable -> StrictOpt
            | Immutable -> Alias
          in
          bind_action kind v (record_field_access p.pat_loc lbl (var id)) action
      in
      let nested = List.fold_right bind_field fields action in
      if nested == action then None else Some (id, nested)
    | Tpat_record (_, _, Some _)
    | Tpat_constant _ | Tpat_interval _ | Tpat_tuple _ | Tpat_construct _
    | Tpat_variant _ | Tpat_dict _ | Tpat_array _ | Tpat_or _ ->
      raise_notrace Needs_match
  in
  try collect pat action with Needs_match -> None

(* The destructuring binds the fields in declaration order, after all the
   tests of this case. Replace their patterns by wildcards so the match does
   not read them a second time. *)
let bind_record_fields_and_rest arg ((patl, action) as case) =
  match patl with
  | ({pat_desc = Tpat_record (lbls, closed, Some rest)} as pat) :: patl ->
    let take_variable (bound, lbls, action)
        ((lid, lbl, field_pat, opt) as field) =
      match field_bindings field_pat action with
      | Some (id, action) ->
        ((id, lbl) :: bound, (lid, lbl, omega, opt) :: lbls, action)
      | None -> (bound, field :: lbls, action)
    in
    let bound, lbls, action =
      List.fold_left take_variable ([], [], action) lbls
    in
    let action =
      List.fold_left
        (fun action (id, lbl) ->
          bind_action Strict id (record_field_access pat.pat_loc lbl arg) action)
        (bind_record_rest pat.pat_loc arg rest action)
        bound
    in
    ( {pat with pat_desc = Tpat_record (List.rev lbls, closed, Some rest)}
      :: patl,
      action )
  | _ -> case

let divide_record ~switch_loc all_labels p ctx pm =
  let loc = single_arm_loc pm.cases switch_loc in
  let cases =
    match pm.args with
    | (arg, _) :: _ -> List.map (bind_record_fields_and_rest arg) pm.cases
    | [] -> pm.cases
  in
  let get_args = get_args_record (Array.length all_labels) in
  divide_line (filter_ctx p)
    (make_record_matching loc all_labels
       ~bound_next_to_rest:(fields_bound_next_to_rest cases))
    get_args p ctx {pm with cases}

(* Matching against an array pattern *)

let get_key_array = function
  | {pat_desc = Tpat_array patl} -> List.length patl
  | _ -> assert false

let get_args_array p rem =
  match p with
  | {pat_desc = Tpat_array patl} -> patl @ rem
  | _ -> assert false

let matcher_array len p rem =
  match p.pat_desc with
  | Tpat_or (_, _, _) -> raise OrPat
  | Tpat_array args when List.length args = len -> args @ rem
  | Tpat_any -> Parmatch.omegas len @ rem
  | _ -> raise NoMatch

let make_array_matching p def ctx = function
  | [] -> fatal_error "Matching.make_array_matching"
  | (arg, _mut) :: argl ->
    let len = get_key_array p in
    let rec make_args pos =
      if pos >= len then argl
      else
        ( prim ~primitive:Parrayrefu ~args:[arg; const (const_int pos)] p.pat_loc,
          StrictOpt )
        :: make_args (pos + 1)
    in
    let def = make_default (matcher_array len) def and ctx = filter_ctx p ctx in
    {
      pm = {cases = []; args = make_args 0; default = def};
      ctx;
      pat = normalize_pat p;
    }

let divide_array ~switch_loc ctx pm =
  let orig_args =
    match pm.args with
    | _ :: argl -> argl
    | [] -> []
  in
  divide make_array_matching ( = ) get_key_array get_args_array ctx pm
  |> List.map (fun (key, cell) ->
      (key, relocate_cell_args ~switch_loc ~orig_args cell))

(* Entry point *)
let handle_shared () =
  let hs = ref (fun x -> x) in
  let handle_shared act =
    match act with
    | Switch.Single (act, loc) -> (act, loc)
    | Switch.Shared (act, loc) ->
      let i, h = Lambda_exits.make_catch_delayed ~loc act in
      let ohs = !hs in
      (hs := fun act -> h (ohs act));
      (Lambda_exits.make_exit i, loc)
  in
  (hs, handle_shared)

let share_actions_tree sw d =
  let store = Store_exp.mk_store () in
  (* Default action is always shared *)
  let d =
    match d with
    | None -> None
    | Some d -> Some (store.Switch.act_store_shared d)
  in
  (* Store all other actions, preserving each arm's own location *)
  let sw =
    List.map
      (fun (cst, ((_, arm_loc) as act)) ->
        (cst, store.Switch.act_store act, arm_loc))
      sw
  in

  (* Retrieve all actions, including potential default *)
  let acts = store.Switch.act_get_shared () in

  (* Array of actual actions *)
  let hs, handle_shared = handle_shared () in
  let acts = Array.map handle_shared acts in

  (* Reconstruct default and switch list *)
  let d =
    match d with
    | None -> None
    | Some d -> Some acts.(d)
  in
  let sw =
    List.map
      (fun (cst, j, arm_loc) ->
        let act, shared_loc = acts.(j) in
        let loc = if has_branch_loc arm_loc then arm_loc else shared_loc in
        (cst, (act, loc)))
      sw
  in
  (!hs, sw, d)

(* Note: dichotomic search requires sorted input with no duplicates *)
let rec uniq_lambda_list sw =
  match sw with
  | [] | [_] -> sw
  | ((c1, _) as p1) :: ((c2, _) :: sw2 as sw1) ->
    if const_compare c1 c2 = 0 then uniq_lambda_list (p1 :: sw2)
    else p1 :: uniq_lambda_list sw1

let sort_lambda_list l =
  let l = List.stable_sort (fun (x, _) (y, _) -> const_compare x y) l in
  uniq_lambda_list l

let rec cut n l =
  if n = 0 then ([], l)
  else
    match l with
    | [] -> raise (Invalid_argument "cut")
    | a :: l ->
      let l1, l2 = cut (n - 1) l in
      (a :: l1, l2)

let rec do_tests_fail loc (fail, fail_loc) tst arg = function
  | [] -> (fail, fail_loc)
  | (c, (act, act_loc)) :: rem ->
    let next, next_loc = do_tests_fail loc (fail, fail_loc) tst arg rem in
    ( if_ ~loc ~then_loc:next_loc ~else_loc:act_loc
        (prim ~primitive:tst ~args:[arg; const (const_of_typed c)] loc)
        next act,
      no_branch_loc )

let rec do_tests_nofail loc tst arg = function
  | [] -> fatal_error "Matching.do_tests_nofail"
  | [(_, act)] -> act
  | (c, (act, act_loc)) :: rem ->
    let next, next_loc = do_tests_nofail loc tst arg rem in
    ( if_ ~loc ~then_loc:next_loc ~else_loc:act_loc
        (prim ~primitive:tst ~args:[arg; const (const_of_typed c)] loc)
        next act,
      no_branch_loc )

let make_test_sequence loc fail tst lt_tst arg const_lambda_list =
  let const_lambda_list = sort_lambda_list const_lambda_list in
  let hs, const_lambda_list, fail = share_actions_tree const_lambda_list fail in

  let rec make_test_sequence const_lambda_list =
    if List.length const_lambda_list >= 4 then split_sequence const_lambda_list
    else
      match fail with
      | None -> do_tests_nofail loc tst arg const_lambda_list
      | Some fail -> do_tests_fail loc fail tst arg const_lambda_list
  and split_sequence const_lambda_list =
    let list1, list2 =
      cut (List.length const_lambda_list / 2) const_lambda_list
    in
    let lam1, loc1 = make_test_sequence list1 in
    let lam2, loc2 = make_test_sequence list2 in
    ( if_ ~loc ~then_loc:loc1 ~else_loc:loc2
        (prim ~primitive:lt_tst
           ~args:[arg; const (const_of_typed (fst (List.hd list2)))]
           loc)
        lam1 lam2,
      no_branch_loc )
  in
  let lam, arm_loc = make_test_sequence const_lambda_list in
  (hs lam, arm_loc)

(* Action sharing for Lswitch argument *)
let share_actions_sw sw =
  (* Attempt sharing on all actions *)
  let store = Store_exp.mk_store () in
  let fail =
    match sw.sw_failaction with
    | None -> None
    | Some fail ->
      (* Fail is translated to exit, whatever happens *)
      Some (store.Switch.act_store_shared fail)
  in
  let consts =
    List.map
      (fun (i, e, loc) -> (i, store.Switch.act_store (e, loc), loc))
      sw.sw_consts
  and blocks =
    List.map
      (fun (i, e, loc) -> (i, store.Switch.act_store (e, loc), loc))
      sw.sw_blocks
  in
  let acts = store.Switch.act_get_shared () in
  let hs, handle_shared = handle_shared () in
  let acts = Array.map handle_shared acts in
  let fail =
    match fail with
    | None -> None
    | Some fail -> Some acts.(fail)
  in
  let restore (i, j, arm_loc) =
    let act, shared_loc = acts.(j) in
    let loc = if has_branch_loc arm_loc then arm_loc else shared_loc in
    (i, act, loc)
  in
  ( !hs,
    {
      sw with
      sw_consts = List.map restore consts;
      sw_blocks = List.map restore blocks;
      sw_failaction = fail;
    } )

(* Reintroduce fail action in switch argument,
   for the sake of avoiding carrying over huge switches *)

let reintroduce_fail sw =
  match sw.sw_failaction with
  | None ->
    let t = Hashtbl.create 17 in
    let seen (_, l, _) =
      match Lambda_exits.as_simple_exit l with
      | Some i ->
        let old = try Hashtbl.find t i with Not_found -> 0 in
        Hashtbl.replace t i (old + 1)
      | None -> ()
    in
    List.iter seen sw.sw_consts;
    List.iter seen sw.sw_blocks;
    let i_max = ref (-1) and max = ref (-1) in
    Hashtbl.iter
      (fun i c ->
        if
          c > !max || (c = !max && i > !i_max)
          (* tie-break for determinism: choose the largest index *)
        then (
          i_max := i;
          max := c))
      t;
    if !max >= 3 then
      let default = !i_max in
      let remove ls =
        List.filter
          (fun (_, lam, _) ->
            match Lambda_exits.as_simple_exit lam with
            | Some j -> j <> default
            | None -> true)
          ls
      in
      let sw_consts = remove sw.sw_consts in
      let sw_blocks = remove sw.sw_blocks in
      {
        sw with
        sw_consts_full =
          sw.sw_consts_full && List.length sw_consts = List.length sw.sw_consts;
        sw_consts;
        sw_blocks_full =
          sw.sw_blocks_full && List.length sw_blocks = List.length sw.sw_blocks;
        sw_blocks;
        sw_failaction = Some (Lambda_exits.make_exit default, no_branch_loc);
      }
    else sw
  | Some _ -> sw

open Switch

let rec last def = function
  | [] -> def
  | [(_, x, _)] -> x
  | _ :: rem -> last def rem

let get_edges low high l =
  match l with
  | [] -> (low, high)
  | (x, _, _) :: _ -> (x, last high l)

let as_interval_canfail fail low high l =
  let store = Store_exp.mk_store () in

  (* The action of a range [i .. j] is used for each of its values. Storing it
     as shared emits it once, as an expanded range sharing the action of each
     value used to; copies would declare its variables twice. *)
  let do_store _tag i j act =
    let i = if i < j then store.act_store_shared act else store.act_store act in
    (*
    eprintf "STORE [%s] %i %s\n" tag i (string_of_lam act) ;
*)
    i
  in

  let rec nofail_rec cur_low cur_high cur_act = function
    | [] ->
      if cur_high = high then [(cur_low, cur_high, cur_act)]
      else [(cur_low, cur_high, cur_act); (cur_high + 1, high, 0)]
    | (i, j, act_i) :: rem as all ->
      let act_index = do_store "NO" i j act_i in
      if cur_high + 1 = i then
        if act_index = cur_act then nofail_rec cur_low j cur_act rem
        else if act_index = 0 then (cur_low, i - 1, cur_act) :: fail_rec i rem
        else (cur_low, i - 1, cur_act) :: nofail_rec i j act_index rem
      else if act_index = 0 then
        (cur_low, cur_high, cur_act) :: fail_rec (cur_high + 1) all
      else
        (cur_low, cur_high, cur_act)
        :: (cur_high + 1, i - 1, 0)
        :: nofail_rec i j act_index rem
  (* The failure range ending the list runs up to [high]: values above the
     last case must reach the fail action too. *)
  and fail_rec cur_low = function
    | [] -> [(cur_low, high, 0)]
    | (i, j, act_i) :: rem ->
      let index = do_store "YES" i j act_i in
      if index = 0 then fail_rec cur_low rem
      else (cur_low, i - 1, 0) :: nofail_rec i j index rem
  in

  let init_rec = function
    | [] -> [(low, high, 0)]
    | (i, j, act_i) :: rem ->
      let index = do_store "INIT" i j act_i in
      if index = 0 then fail_rec low rem
      else if low < i then (low, i - 1, 0) :: nofail_rec i j index rem
      else nofail_rec i j index rem
  in

  (* fail has action index 0 *)
  let fail_index = do_store "FAIL" 0 0 fail in
  assert (fail_index = 0);
  let r = init_rec l in
  (Array.of_list r, store)

let as_interval_nofail l =
  let store = Store_exp.mk_store () in
  let rec some_hole = function
    | [] | [_] -> false
    | (_, i, _) :: ((j, _, _) :: _ as rem) -> j > i + 1 || some_hole rem
  in
  let rec i_rec cur_low cur_high cur_act = function
    | [] -> [(cur_low, cur_high, cur_act)]
    | (i, j, act) :: rem ->
      let act_index =
        if i < j then store.act_store_shared act else store.act_store act
      in
      if act_index = cur_act then i_rec cur_low j cur_act rem
      else (cur_low, cur_high, cur_act) :: i_rec i j act_index rem
  in
  let inters =
    match l with
    | (i, j, act) :: rem ->
      let act_index =
        (* In case there is some hole and that a switch is emitted,
           action 0 will be used as the action of unreachable
           cases (cf. switch.ml, make_switch).
           Hence, this action will be shared *)
        if some_hole rem || i < j then store.act_store_shared act
        else store.act_store act
      in
      assert (act_index = 0);
      i_rec i j act_index rem
    | _ -> assert false
  in

  (Array.of_list inters, store)

let sort_int_lambda_list l =
  List.sort
    (fun (i1, _) (i2, _) -> if i1 < i2 then -1 else if i2 < i1 then 1 else 0)
    l

(* [l] maps disjoint ranges [lo .. hi] to actions *)
let as_interval_ranges fail low high l =
  let l = List.sort (fun (i1, _, _) (i2, _, _) -> compare i1 i2) l in
  ( get_edges low high l,
    match fail with
    | None -> as_interval_nofail l
    | Some act -> as_interval_canfail act low high l )

let call_switcher_ranges ~loc fail arg low high range_lambda_list =
  let edges, (cases, actions) =
    as_interval_ranges fail low high range_lambda_list
  in
  Switch.zyva ~loc edges arg cases actions

let call_switcher ~loc fail arg low high int_lambda_list =
  call_switcher_ranges ~loc fail arg low high
    (List.map (fun (i, act) -> (i, i, act)) int_lambda_list)

let rec list_as_pat = function
  | [] -> fatal_error "Matching.list_as_pat"
  | [pat] -> pat
  | pat :: rem -> {pat with pat_desc = Tpat_or (pat, list_as_pat rem, None)}

let complete_pats_constrs = function
  | p :: _ as pats ->
    List.map (pat_of_constr p)
      (complete_constrs p (List.map get_key_constr pats))
  | _ -> assert false

(*
     Following two ``failaction'' function compute n, the trap handler
    to jump to in case of failure of elementary tests
*)

let mk_failaction_neg partial ctx def =
  match partial with
  | Partial -> (
    match def with
    | (_, idef) :: _ ->
      (Some (staticraise idef [], no_branch_loc), jumps_singleton idef ctx)
    | [] ->
      (* Act as Total, this means
         If no appropriate default matrix exists,
         then this switch cannot fail *)
      (None, jumps_empty))
  | Total -> (None, jumps_empty)

(* In line with the article and simpler than before *)
let mk_failaction_pos partial seen ctx defs =
  if dbg then (
    prerr_endline "**POS**";
    pretty_def defs;
    ());
  let rec scan_def env to_test defs =
    match (to_test, defs) with
    | [], _ | _, [] ->
      List.fold_left
        (fun (klist, jumps) (pats, i) ->
          let action = (staticraise i [], no_branch_loc) in
          let klist =
            List.fold_right
              (fun pat r -> (get_key_constr pat, action) :: r)
              pats klist
          and jumps = jumps_add i (ctx_lub (list_as_pat pats) ctx) jumps in
          (klist, jumps))
        ([], jumps_empty) env
    | _, (pss, idef) :: rem -> (
      let now, later =
        List.partition (fun (_p, p_ctx) -> ctx_match p_ctx pss) to_test
      in
      match now with
      | [] -> scan_def env to_test rem
      | _ -> scan_def ((List.map fst now, idef) :: env) later rem)
  in

  let fail_pats = complete_pats_constrs seen in
  if List.length fail_pats < 32 then (
    let fail, jmps =
      scan_def [] (List.map (fun pat -> (pat, ctx_lub pat ctx)) fail_pats) defs
    in
    if dbg then (
      eprintf "POSITIVE JUMPS [%i]:\n" (List.length fail_pats);
      pretty_jumps jmps);
    (None, fail, jmps))
  else (
    (* Too many non-matched constructors -> reduced information *)
    if dbg then eprintf "POS->NEG!!!\n%!";
    let fail, jumps = mk_failaction_neg partial ctx defs in
    if dbg then
      eprintf "FAIL: %s\n"
        (match fail with
        | None -> "<none>"
        | Some (lam, _) -> string_of_lam lam);
    (fail, [], jumps))

let combine_constant loc arg cst partial ctx def
    (const_lambda_list, total, _pats) =
  let fail, local_jumps = mk_failaction_neg partial ctx def in
  let lambda1, arm_loc =
    match (cst : Asttypes.constant) with
    | Const_int _ | Const_char _ ->
      (* [char] is an alias of [int], so a column can mix both. Its keys are
         ranges. *)
      let range_lambda_list =
        List.map
          (fun (key, l) ->
            match int_key key with
            | Some (lo, hi) -> (lo, hi, l)
            | None -> assert false)
          const_lambda_list
      in
      (* Match intervals must use ReScript's int32 bounds, not the host's.
         Otherwise the upper fail interval starts at 2147483648, which wraps
         when converted to a Lambda integer constant. *)
      call_switcher_ranges ~loc fail arg int32_low int32_high range_lambda_list
    | Const_string _ ->
      (* Note as the bytecode compiler may resort to dichotomic search,
         the clauses of stringswitch  are sorted with duplicates removed.
         This partly applies to the native code compiler, which requires
         no duplicates *)
      let const_lambda_list =
        sort_lambda_list
          (List.map (fun ((c, _), l) -> (c, l)) const_lambda_list)
      in
      let sw =
        List.map
          (fun (c, act) ->
            match c with
            | Asttypes.Const_string s -> (s, act)
            | _ -> assert false)
          const_lambda_list
      in
      let hs, sw, fail = share_actions_tree sw fail in
      let sw = List.map (fun (s, (act, arm_loc)) -> (s, act, arm_loc)) sw in
      (hs (stringswitch ~loc arg sw fail), no_branch_loc)
    | Const_float _ ->
      make_test_sequence loc fail (Pfloatcomp Cneq) (Pfloatcomp Clt) arg
        (List.map (fun ((c, _), l) -> (c, l)) const_lambda_list)
    | Const_bigint _ ->
      make_test_sequence loc fail (Pbigintcomp Cneq) (Pbigintcomp Clt) arg
        (List.map (fun ((c, _), l) -> (c, l)) const_lambda_list)
  in
  (lambda1, arm_loc, jumps_union local_jumps total)

let split_cases tag_lambda_list =
  let rec split_rec = function
    | [] -> ([], [])
    | (cstr, act) :: rem -> (
      let consts, nonconsts = split_rec rem in
      match cstr.cstr_kind with
      | Ordinary_constructor _ ->
        if cstr.cstr_args = [] then ((cstr, act) :: consts, nonconsts)
        else (consts, (cstr, act) :: nonconsts)
      | Extension_constructor _ -> assert false)
  in
  split_rec tag_lambda_list

(* refine [split_cases] and [split_variant_cases] *)
let split_variant_cases tag_lambda_list =
  let rec split_rec = function
    | [] -> ([], [])
    | ((name, is_const), act) :: rem ->
      let consts, nonconsts = split_rec rem in
      let n = Btype.hash_variant name in
      if is_const then ((n, (name, act)) :: consts, nonconsts)
      else (consts, (n, (name, act)) :: nonconsts)
  in
  let const, nonconst = split_rec tag_lambda_list in
  (sort_int_lambda_list const, sort_int_lambda_list nonconst)

let get_extension_cases tag_lambda_list =
  let rec split_rec = function
    | [] -> []
    | (cstr, act) :: rem -> (
      let nonconsts = split_rec rem in
      match cstr.cstr_kind with
      | Extension_constructor path -> (path, act) :: nonconsts
      | Ordinary_constructor _ -> assert false)
  in
  split_rec tag_lambda_list

let sort_constructor_cases cases =
  List.sort
    (fun (cstr1, _) (cstr2, _) ->
      Int.compare
        (Datarepr.constructor_position cstr1)
        (Datarepr.constructor_position cstr2))
    cases

let constructor_switch_key (cstr : Types.constructor_description) =
  Switch_constructor (Datarepr.constructor_case cstr)

(* An occurrence-specific plan for one constructor decision-tree node. It is
   deliberately local to pattern matching: [lower_constructor_matching_plan]
   immediately expresses the decision with existing Lambda control-flow
   nodes, so Lambda does not acquire another expression language. *)
type payload_presence_test = Is_present_option | Is_nonempty_list

type constructor_matching_plan =
  | Use_constructor_action of Lambda.t * branch_loc
      (** Every possible constructor reaches the same action. *)
  | Test_payload_presence of {
      test: payload_presence_test;
      absent: Lambda.t * branch_loc;
      present: Lambda.t * branch_loc;
    }
      (** A two-constructor representation whose runtime value directly
          reveals whether the payload constructor is present. *)
  | Test_boolean_value of {
      if_false: Lambda.t * branch_loc;
      if_true: Lambda.t * branch_loc;
    }  (** The predefined boolean constructors are JavaScript booleans. *)
  | Switch_on_constructors of Lambda.lambda_switch
      (** General nominal and untagged variant matching. *)

(* Whether [present], the action for a value of the option [arg], starts with a
   test of that value that takes [absent] for undefined. The presence test of
   [arg] is then redundant: undefined reaches [absent] either way. *)
let rec value_test_defaults_on_undefined ~arg ~absent present =
  let is_value = function
    | Lprim {primitive = Pval_from_option_not_nest; args = [value]} ->
      Lambda.eq_approx arg value
    | e -> Lambda.eq_approx arg e
  in
  let is_equality = function
    | Pboolcomp c
    | Pintcomp c
    | Pfloatcomp c
    | Pbigintcomp c
    | Pstringcomp c
    | Pjscomp c ->
      Some c
    | _ -> None
  in
  (* A constant that undefined is unequal to, even loosely *)
  let is_defined_constant = function
    | Lconst
        ( Const_int _ | Const_char _ | Const_string _ | Const_float _
        | Const_bigint _ | Const_js_false | Const_js_true ) ->
      true
    | _ -> false
  in
  let compares_value = function
    | [a; b] ->
      (is_value a && is_defined_constant b)
      || (is_defined_constant a && is_value b)
    | _ -> false
  in
  match present with
  | Llet
      ( Alias,
        id,
        (Lprim {primitive = Pval_from_option_not_nest; args = [value]} as def),
        body )
    when Lambda.eq_approx arg value ->
    (* The value bound to a name *)
    value_test_defaults_on_undefined ~arg:(Lambda.var id) ~absent body
    || value_test_defaults_on_undefined ~arg:def ~absent body
  | Lswitch (scrutinee, ({sw_failaction = Some (fail, _)} as sw)) ->
    is_value scrutinee
    && Lambda.eq_approx fail absent
    && switch_defaults_on_undefined sw
  | Lstringswitch (scrutinee, _, Some (fail, _), _) ->
    is_value scrutinee && Lambda.eq_approx fail absent
  (* undefined is unequal to every constant *)
  | Lifthenelse (Lprim {primitive; args}, if_true, if_false, _)
    when compares_value args -> (
    match is_equality primitive with
    | Some Cneq -> Lambda.eq_approx if_true absent
    | Some Ceq -> Lambda.eq_approx if_false absent
    | Some (Clt | Cgt | Cle | Cge) | None -> false)
  | _ -> false

(* Whether the switch [sw] on an untagged variant takes its default action for
   undefined: no case matches undefined, and each side of the switch that
   undefined can reach has the default action *)
and switch_defaults_on_undefined (sw : lambda_switch) =
  match sw.sw_dispatch with
  | Switch_variant {block_types} ->
    block_types <> []
    && (not (List.mem Variant_runtime.UnknownType block_types))
    && (not sw.sw_blocks_full)
    && (not (sw.sw_consts_full && sw.sw_consts <> []))
    && List.for_all
         (function
           | Switch_constructor (Constant {literal}), _, _ ->
             literal <> Variant_runtime.Undefined
           | _ -> true)
         sw.sw_consts
  | Switch_direct -> false

let lower_constructor_matching_plan ~loc ~arg = function
  | Use_constructor_action (action, action_loc) -> (action, action_loc)
  | Test_payload_presence
      {
        test = Is_present_option;
        absent = absent, _;
        present = present, present_loc;
      }
    when value_test_defaults_on_undefined ~arg ~absent present ->
    (present, present_loc)
  | Test_payload_presence
      {test; absent = absent, else_loc; present = present, then_loc} ->
    let condition =
      match test with
      | Is_present_option -> prim ~primitive:Pis_not_none ~args:[arg] loc
      | Is_nonempty_list ->
        prim ~primitive:(Pjscomp Cneq) ~args:[arg; const (const_int 0)] loc
    in
    (if_ ~loc ~then_loc ~else_loc condition present absent, no_branch_loc)
  | Test_boolean_value
      {if_false = if_false, else_loc; if_true = if_true, then_loc} ->
    (if_ ~loc ~then_loc ~else_loc arg if_true if_false, no_branch_loc)
  | Switch_on_constructors sw ->
    let hs, sw = share_actions_sw sw in
    let sw = reintroduce_fail sw in
    (hs (switch arg sw), no_branch_loc)

let make_constructor_matching_plan ~loc ~cstr ~(layout : Variant_runtime.layout)
    ~fail_opt ~num_consts ~num_nonconsts ~tag_lambda_list ~consts ~nonconsts =
  match (fail_opt, same_actions tag_lambda_list) with
  | None, Some (action, action_loc) ->
    Use_constructor_action (action, action_loc)
  | _ -> (
    match (num_consts, num_nonconsts, consts, nonconsts) with
    | 1, 1, [(_, absent)], [(_, present)]
      when cstr.cstr_name = "::" || cstr.cstr_name = "[]"
           || Datarepr.constructor_has_optional_shape cstr ->
      Test_payload_presence
        {
          test =
            (if Datarepr.constructor_has_optional_shape cstr then
               Is_present_option
             else Is_nonempty_list);
          absent;
          present;
        }
    | 2, 0, _, [] when cstr.cstr_name = "true" || cstr.cstr_name = "false" ->
      let find_action name =
        match
          consts
          |> List.find_map (fun (cstr, action) ->
              if cstr.cstr_name = name then Some action else None)
        with
        | Some action -> action
        | None -> assert false
      in
      Test_boolean_value
        {if_false = find_action "false"; if_true = find_action "true"}
    | _, _, _, _ ->
      let switch_cases cases =
        List.map
          (fun (cstr, (action, arm_loc)) ->
            (constructor_switch_key cstr, action, arm_loc))
          cases
      in
      Switch_on_constructors
        {
          sw_consts_full = List.length consts >= num_consts;
          sw_consts = switch_cases consts;
          sw_blocks_full = List.length nonconsts >= num_nonconsts;
          sw_blocks = switch_cases nonconsts;
          sw_failaction = fail_opt;
          sw_dispatch = Switch_variant (Variant_runtime.matching_facts layout);
          sw_loc = loc;
        })

let combine_constructor loc arg ex_pat cstr partial ctx def
    (tag_lambda_list, total1, pats) =
  let is_extension =
    match cstr.cstr_kind with
    | Extension_constructor _ -> true
    | Ordinary_constructor _ -> false
  in
  if is_extension then
    (* Special cases for extensions *)
    let fail, local_jumps = mk_failaction_neg partial ctx def in
    let lambda1, arm_loc =
      let extension_cases = get_extension_cases tag_lambda_list in
      let default, extension_cases =
        match fail with
        | None -> (
          match extension_cases with
          | (_, act) :: rem -> (act, rem)
          | _ -> assert false)
        | Some fail -> (fail, extension_cases)
      in
      match extension_cases with
      | [] -> default
      | _ ->
        let tag = Ident.create "tag" in
        let tests, _ =
          List.fold_right
            (fun (path, (act, then_loc)) (rem, else_loc) ->
              let ext = Transl_path.transl_extension_path ex_pat.pat_env path in
              ( if_ ~loc ~then_loc ~else_loc
                  (prim ~primitive:(Pstringcomp Ceq)
                     ~args:
                       [
                         prim
                           ~primitive:
                             (Pfield
                                (0, Fld_record {name = Literals.exception_id}))
                           ~args:[var tag]
                           loc;
                         ext;
                       ]
                     loc)
                  act rem,
                no_branch_loc ))
            extension_cases default
        in
        (let_ Alias tag arg tests, no_branch_loc)
    in
    (lambda1, arm_loc, jumps_union local_jumps total1)
  else
    (* Regular concrete type *)
    let layout = Datarepr.constructor_variant cstr in
    let num_consts = Variant_runtime.num_constants layout
    and num_nonconsts = Variant_runtime.num_blocks layout in
    let ncases = List.length tag_lambda_list in
    let sig_complete = ncases = Variant_runtime.length layout in
    let fail_opt, fails, local_jumps =
      if sig_complete then (None, [], jumps_empty)
      else mk_failaction_pos partial pats ctx def
    in

    let tag_lambda_list = fails @ tag_lambda_list in
    let consts, nonconsts = split_cases tag_lambda_list in
    let consts = sort_constructor_cases consts
    and nonconsts = sort_constructor_cases nonconsts in
    let plan =
      make_constructor_matching_plan ~loc ~cstr ~layout ~fail_opt ~num_consts
        ~num_nonconsts ~tag_lambda_list ~consts ~nonconsts
    in
    let lambda1, arm_loc = lower_constructor_matching_plan ~loc ~arg plan in
    (lambda1, arm_loc, jumps_union local_jumps total1)

let combine_variant loc row arg partial ctx def (tag_lambda_list, total1, _pats)
    =
  let row = Btype.row_repr row in
  let num_constr = ref 0 in
  if row.row_closed then
    List.iter
      (fun (_, f) ->
        match Btype.row_field_repr f with
        | Rabsent | Reither (true, _ :: _, _, _) -> ()
        | _ -> incr num_constr)
      row.row_fields
  else num_constr := max_int;
  let test_int_or_block arg (if_int, else_loc) (if_block, then_loc) =
    ( if_ ~loc ~then_loc ~else_loc
        (prim ~primitive:Pis_poly_var_block ~args:[arg] loc)
        if_block if_int,
      no_branch_loc )
  in
  let sig_complete = List.length tag_lambda_list = !num_constr
  and one_action = same_actions tag_lambda_list in
  (* reduandant work under bs context *)
  let fail, local_jumps =
    if
      sig_complete
      ||
      match partial with
      | Total -> true
      | _ -> false
    then (None, jumps_empty)
    else mk_failaction_neg partial ctx def
  in
  let consts, nonconsts = split_variant_cases tag_lambda_list in
  let lambda1, arm_loc =
    match (fail, one_action) with
    | None, Some act -> act
    | _, _ -> (
      match (consts, nonconsts) with
      | [(_, (_, act1))], [(_, (_, act2))] when fail = None ->
        test_int_or_block arg act1 act2
      | _, [] ->
        (* One can compare integers and pointers *)
        Polyvar_pattern_match.make_test_sequence_variant_constant loc fail arg
          consts
      | [], _ -> (
        let lam =
          Polyvar_pattern_match.call_switcher_variant_constr loc fail arg
            nonconsts
        in
        (* One must not dereference integers *)
        match fail with
        | None -> lam
        | Some fail -> test_int_or_block arg fail lam)
      | _, _ ->
        let lam_const =
          Polyvar_pattern_match.call_switcher_variant_constant loc fail arg
            consts
        and lam_nonconst =
          Polyvar_pattern_match.call_switcher_variant_constr loc fail arg
            nonconsts
        in
        test_int_or_block arg lam_const lam_nonconst)
  in
  (lambda1, arm_loc, jumps_union local_jumps total1)

let combine_array loc arg partial ctx def (len_lambda_list, total1, _pats) =
  let fail, local_jumps = mk_failaction_neg partial ctx def in
  let lambda1, arm_loc =
    let newvar = Ident.create "len" in
    let switch, arm_loc =
      call_switcher ~loc fail (var newvar) 0 max_int len_lambda_list
    in
    ( bind Alias newvar (prim ~primitive:Parraylength ~args:[arg] loc) switch,
      arm_loc )
  in
  (lambda1, arm_loc, jumps_union local_jumps total1)

(* Insertion of debugging events *)

(* let[@inline] event_branch _repr lam = lam *)

(*
   This exception is raised when the compiler cannot produce code
   because control cannot reach the compiled clause,

   Unused is raised initially in compile_test.

   compile_list (for compiling switch results) catch Unused

   comp_match_handlers (for compiling splitted matches)
   may reraise Unused


*)

exception Unused

let compile_list compile_fun division =
  let rec c_rec totals = function
    | [] -> ([], jumps_unions totals, [])
    | (key, cell) :: rem -> (
      match cell.ctx with
      | [] -> c_rec totals rem
      | _ -> (
        try
          let lambda1, arm_loc1, total1 = compile_fun cell.ctx cell.pm in
          let c_rem, total, new_pats =
            c_rec (jumps_map ctx_combine total1 :: totals) rem
          in
          ((key, (lambda1, arm_loc1)) :: c_rem, total, cell.pat :: new_pats)
        with Unused -> c_rec totals rem))
  in
  c_rec [] division

(* Is [lam] a jump to a static exit, once alias bindings are seen through?
   Those bindings are dropped along with [lam], so they are substituted into
   the raise's arguments rather than left dangling. Recognising this from the
   term itself keeps Lambda_traverse.make_key's output where it belongs - in comparisons. *)
let as_exit_call lam =
  let rec go env lam =
    match lam with
    | Lstaticraise (i, args) ->
      Some
        ( i,
          if env == Ident.empty then args
          else List.map (Lambda_traverse.subst_lambda env) args )
    | Llet (Alias, x, ex, body) ->
      go (Ident.add x (Lambda_traverse.subst_lambda env ex) env) body
    | _ -> None
  in
  go Ident.empty lam

(* Adds the static exits [lam] jumps to to [raised]. Exits cannot leave a
   function, so function bodies are skipped. *)
let rec add_raised_exits raised lam =
  match lam with
  | Lfunction _ -> ()
  | Lstaticraise (i, _) ->
    Hashtbl.replace raised i ();
    Lambda_traverse.iter (add_raised_exits raised) lam
  | _ -> Lambda_traverse.iter (add_raised_exits raised) lam

let compile_orhandlers compile_fun lambda1 arm_loc1 total1 ctx to_catch =
  (* The exits of the match and of the handlers compiled so far *)
  let raised = Hashtbl.create 16 in
  add_raised_exits raised lambda1;
  let rec do_rec r arm_loc_r total_r = function
    | [] -> (r, arm_loc_r, total_r)
    | (_, i, _, _) :: rem when not (Hashtbl.mem raised i) ->
      (* The or-pattern is unreachable, e.g. after a wildcard. Its handler is
         not compiled: with a guard and no default, its failure has no exit. *)
      do_rec r arm_loc_r total_r rem
    | (mat, i, vars, pm) :: rem -> (
      try
        let ctx = select_columns mat ctx in
        let handler_i, handler_loc, total_i = compile_fun ctx pm in
        add_raised_exits raised handler_i;
        match as_exit_call r with
        | Some (j, args) ->
          if i = j then
            ( List.fold_right2 (bind Alias) vars args handler_i,
              handler_loc,
              jumps_map (ctx_rshift_num (ncols mat)) total_i )
          else do_rec r arm_loc_r total_r rem
        | None ->
          do_rec
            (staticcatch ~loc:handler_loc r (i, vars) handler_i)
            arm_loc_r
            (jumps_union (jumps_remove i total_r)
               (jumps_map (ctx_rshift_num (ncols mat)) total_i))
            rem
      with Unused ->
        do_rec (staticcatch r (i, vars) lambda_unit) arm_loc_r total_r rem)
  in
  do_rec lambda1 arm_loc1 total1 to_catch

let compile_test compile_fun partial divide combine ctx to_match =
  let division = divide ctx to_match in
  let c_div = compile_list compile_fun division in
  match c_div with
  | [], _, _ -> (
    match mk_failaction_neg partial ctx to_match.default with
    | None, _ -> raise Unused
    | Some (l, loc), total -> (l, loc, total))
  | _ -> combine ctx to_match.default c_div

(* Attempt to avoid some useless bindings by lowering them *)

(* Approximation of v present in lam *)
let rec approx_present v = function
  | Lconst _ -> false
  | Lstaticraise (_, args) -> List.exists (fun lam -> approx_present v lam) args
  | Lprim {primitive = _; args; loc = _} ->
    List.exists (fun lam -> approx_present v lam) args
  | Llet (Alias, _, l1, l2) -> approx_present v l1 || approx_present v l2
  | Lvar vv -> Ident.same v vv
  | _ -> true

(* An alias may read a field of a mutable record through a read-only view.
   Don't lower the binding across a test that can change what it reads. *)
let rec lower_bind v arg lam =
  match lam with
  | Lifthenelse (cond, ifso, ifnot, locs) -> (
    let pcond = approx_present v cond
    and pso = approx_present v ifso
    and pnot = approx_present v ifnot in
    let rebuild ifso ifnot =
      match locs with
      | No_if_locs -> if_ cond ifso ifnot
      | If_locs {if_loc; then_loc; else_loc} ->
        if_ ~loc:if_loc ~then_loc ~else_loc cond ifso ifnot
    in
    match (pcond, pso, pnot) with
    | false, false, false -> lam
    | false, true, false when Lambda_effects.no_side_effects cond ->
      rebuild (lower_bind v arg ifso) ifnot
    | false, false, true when Lambda_effects.no_side_effects cond ->
      rebuild ifso (lower_bind v arg ifnot)
    | _, _, _ -> bind Alias v arg lam)
  | Lswitch (ls, ({sw_consts = [(i, act, loc)]; sw_blocks = []} as sw))
    when (not (approx_present v ls)) && Lambda_effects.no_side_effects ls ->
    switch ls {sw with sw_consts = [(i, lower_bind v arg act, loc)]}
  | Lswitch (ls, ({sw_consts = []; sw_blocks = [(i, act, loc)]} as sw))
    when (not (approx_present v ls)) && Lambda_effects.no_side_effects ls ->
    switch ls {sw with sw_blocks = [(i, lower_bind v arg act, loc)]}
  | Llet (Alias, vv, lv, l) ->
    if approx_present v lv then bind Alias v arg lam
    else let_ Alias vv lv (lower_bind v arg l)
  | Lvar u when Ident.same u v ->
    (* eliminate [let v = arg in v]; [lower_bind] is only used for alias
       bindings, so [arg] is pure *)
    arg
  | _ -> bind Alias v arg lam

let bind_check str v arg lam =
  match (str, arg) with
  | _, Lvar _ -> bind str v arg lam
  | Alias, _ -> lower_bind v arg lam
  | _, _ -> bind str v arg lam

let comp_exit ctx m =
  match m.default with
  | (_, i) :: _ -> (staticraise i [], no_branch_loc, jumps_singleton i ctx)
  | _ -> fatal_error "Matching.comp_exit"

let rec comp_match_handlers comp_fun partial ctx arg first_match next_matchs =
  match next_matchs with
  | [] -> comp_fun partial ctx arg first_match
  | rem -> (
    let rec c_rec body arm_loc total_body = function
      | [] -> (body, arm_loc, total_body)
      (* Hum, -1 means never taken
         | (-1,pm)::rem -> c_rec body total_body rem *)
      | (i, pm) :: rem -> (
        let ctx_i, total_rem = jumps_extract i total_body in
        match ctx_i with
        | [] -> c_rec body arm_loc total_body rem
        | _ -> (
          try
            let li, li_loc, total_i =
              comp_fun
                (match rem with
                | [] -> partial
                | _ -> Partial)
                ctx_i arg pm
            in
            c_rec
              (staticcatch ~loc:li_loc body (i, []) li)
              arm_loc
              (jumps_union total_i total_rem)
              rem
          with Unused ->
            c_rec (staticcatch body (i, []) lambda_unit) arm_loc total_rem rem))
    in
    try
      let first_lam, first_loc, total = comp_fun Partial ctx arg first_match in
      c_rec first_lam first_loc total rem
    with Unused -> (
      match next_matchs with
      | [] -> raise Unused
      | (_, x) :: xs -> comp_match_handlers comp_fun partial ctx arg x xs))

(* To find reasonable names for variables *)

(* A name for the value [pat] matches, also found under an option's [Some] *)
let id_of_pattern pat =
  match Typecore.id_of_pattern pat with
  | Some id -> Some id
  | None -> (
    match pat.pat_desc with
    | Tpat_construct (_, cstr, [payload])
      when Datarepr.constructor_has_optional_shape cstr ->
      Typecore.id_of_pattern payload
    | _ -> None)

let rec name_pattern default = function
  | (pat :: _, _) :: rem -> (
    match id_of_pattern pat with
    | Some id -> id
    | None -> name_pattern default rem)
  | _ -> Ident.create default

let arg_to_var arg cls =
  match arg with
  | Lvar v -> (v, arg)
  | _ ->
    let v = name_pattern "match" cls in
    (v, var v)

(*
  The main compilation function.
   Input:
      switch_loc=location of the enclosing match/try expression
      repr=used for inserting debug events
      partial=exhaustiveness information from Parmatch
      ctx=a context
      m=a pattern matching

   Output: a lambda term, its arm location when it represents one arm, and a
   jump summary {..., exit number -> context, .. }
*)

let rec compile_match ~switch_loc repr partial ctx m =
  match m with
  | {cases = []; args = []} -> comp_exit ctx m
  | {cases = ([], action) :: rem} -> (
    (* The row matches. An unguarded action is the result; a guarded one
       falls through to the remaining rows when the guard fails, so those
       are compiled first and become the alternative. *)
    Inline_const_units.add action.inline_const_units;
    match action.guard with
    | None ->
      (action_body_with ~fail:lambda_unit action, action.loc, jumps_empty)
    | Some (guard, _) ->
      let compile_fail () =
        compile_match ~switch_loc None partial ctx {m with cases = rem}
      in
      let fail, fail_loc, total =
        match guard with
        | Lconst c when eval_const_as_bool c = Some true ->
          (* [if_] in [action_body_with] drops [fail], so its units don't
             count *)
          let result, _dropped_units =
            Inline_const_units.collect compile_fail
          in
          result
        | _ -> compile_fail ()
      in
      ( action_body_with ~fail ~fail_loc action,
        branch_loc ~pat_loc:(branch_pat_loc action.loc) Location.none,
        total ))
  | {args = (arg, str) :: argl} ->
    let v, newarg = arg_to_var arg m.cases in
    let first_match, rem =
      split_precompile (Some v) {m with args = (newarg, Alias) :: argl}
    in
    let lam, arm_loc, total =
      comp_match_handlers
        ((if dbg then do_compile_matching_pr else do_compile_matching)
           ~switch_loc repr)
        partial ctx newarg first_match rem
    in
    (* A mutable field or array element is read once into [v] here. The code
       that the exits jump to reads it again and may see another value, as a
       guard may have changed it, so what the tests on [v] found doesn't hold
       there. *)
    let total =
      match str with
      | StrictOpt -> jumps_map ctx_erase_first_col total
      | Strict | Alias | Variable -> total
    in
    (bind_check str v arg lam, arm_loc, total)
  | _ -> assert false

(* verbose version of do_compile_matching, for debug *)

and do_compile_matching_pr ~switch_loc repr partial ctx arg x =
  prerr_string "COMPILE: ";
  prerr_endline
    (match partial with
    | Partial -> "Partial"
    | Total -> "Total");
  prerr_endline "MATCH";
  pretty_precompiled x;
  prerr_endline "CTX";
  pretty_ctx ctx;
  let ((_, _, jumps) as r) =
    do_compile_matching ~switch_loc repr partial ctx arg x
  in
  prerr_endline "JUMPS";
  pretty_jumps jumps;
  r

and do_compile_matching ~switch_loc repr partial ctx arg pmh =
  match pmh with
  | Pm pm -> (
    let pat = what_is_cases pm.cases in
    match pat.pat_desc with
    | Tpat_any ->
      compile_no_test ~switch_loc divide_var ctx_rshift repr partial ctx pm
    | Tpat_tuple patl ->
      compile_no_test ~switch_loc
        (divide_tuple ~switch_loc (List.length patl) (normalize_pat pat))
        ctx_combine repr partial ctx pm
    | Tpat_record ((_, lbl, _, _) :: _, _, _rest) ->
      compile_no_test ~switch_loc
        (divide_record ~switch_loc lbl.lbl_all (normalize_pat pat))
        ctx_combine repr partial ctx pm
    | Tpat_constant cst | Tpat_interval (cst, _) ->
      compile_test
        (compile_match ~switch_loc repr partial)
        partial divide_constant
        (combine_constant switch_loc arg cst partial)
        ctx pm
    | Tpat_construct (_, cstr, _) ->
      compile_test
        (compile_match ~switch_loc repr partial)
        partial
        (divide_constructor ~switch_loc)
        (combine_constructor switch_loc arg pat cstr partial)
        ctx pm
    | Tpat_array _ ->
      compile_test
        (compile_match ~switch_loc repr partial)
        partial (divide_array ~switch_loc)
        (combine_array switch_loc arg partial)
        ctx pm
    | Tpat_variant (_, _, row) ->
      compile_test
        (compile_match ~switch_loc repr partial)
        partial
        (divide_variant ~switch_loc !row)
        (combine_variant switch_loc !row arg partial)
        ctx pm
    | _ -> assert false)
  | PmVar {inside = pmh; var_arg = arg} ->
    let lam, arm_loc, total =
      do_compile_matching ~switch_loc repr partial (ctx_lshift ctx) arg pmh
    in
    (lam, arm_loc, jumps_map ctx_rshift total)
  | PmOr {body; handlers} ->
    let lam, arm_loc, total = compile_match ~switch_loc repr partial ctx body in
    compile_orhandlers
      (compile_match ~switch_loc repr partial)
      lam arm_loc total ctx handlers

and compile_no_test ~switch_loc divide up_ctx repr partial ctx to_match =
  let {pm = this_match; ctx = this_ctx} = divide ctx to_match in
  let lambda, arm_loc, total =
    compile_match ~switch_loc repr partial this_ctx this_match
  in
  (lambda, arm_loc, jumps_map up_ctx total)

(* The entry points *)

(*
   If there is a guard in a matching or a lazy pattern,
   then set exhaustiveness info to Partial.
   (because of side effects, assume the worst).

   Notice that exhaustiveness information is trusted by the compiler,
   that is, a match flagged as Total should not fail at runtime.
   More specifically, for instance if match y with x::_ -> x is flagged
   total (as it happens during JoCaml compilation) then y cannot be []
   at runtime. As a consequence, the static Total exhaustiveness information
   have to be downgraded to Partial, in the dubious cases where guards
   or lazy pattern execute arbitrary code that may perform side effects
   and change the subject values.
LM:
   Lazy pattern was PR#5992, initial patch by lpw25.
   I have  generalized the patch, so as to also find mutable fields.
*)

let find_in_pat pred =
  let rec find_rec p =
    pred p.pat_desc
    ||
    match p.pat_desc with
    | Tpat_alias (p, _, _) | Tpat_variant (_, Some p, _) -> find_rec p
    | Tpat_tuple ps | Tpat_construct (_, _, ps) | Tpat_array ps ->
      List.exists find_rec ps
    | Tpat_record (lpats, _, _rest) ->
      List.exists (fun (_, _, p, _) -> find_rec p) lpats
    | Tpat_dict entries ->
      List.exists (fun {tdp_pattern} -> find_rec tdp_pattern) entries
    | Tpat_or (p, q, _) -> find_rec p || find_rec q
    | Tpat_constant _ | Tpat_interval _ | Tpat_var _ | Tpat_any
    | Tpat_variant (_, None, _) ->
      false
  in
  find_rec

let have_mutable_field p =
  match p with
  | Tpat_record (lps, _, _rest) ->
    List.exists
      (fun (_, lbl, _, _) ->
        match lbl.Types.lbl_mut with
        | Mutable -> true
        | Immutable -> false)
      lps
  | Tpat_alias _ | Tpat_variant _ | Tpat_tuple _ | Tpat_construct _
  | Tpat_dict _ | Tpat_array _ | Tpat_or _ | Tpat_constant _ | Tpat_interval _
  | Tpat_var _ | Tpat_any ->
    false

let is_mutable p = find_in_pat have_mutable_field p

(* Downgrade Total when the matching reads some mutable field and has a guard.
   The guard may change the field, and the cases after it read it again: the
   value they see may match none of them. The guarded case need not read the
   field, e.g. [{c: None} => 0 | {d: true} if f() => 1 | {c: Some(x)} => x].
   Array elements are mutable too, but a Total matching on arrays has a case
   that matches any array, and the cases after a guard fall through to it. *)

let check_partial is_mutable pat_act_list = function
  | Partial -> Partial
  | Total ->
    if
      pat_act_list = []
      ||
      (* allow empty case list *)
      List.exists (fun (_, (act : action)) -> act.guard <> None) pat_act_list
      && List.exists (fun (pats, _) -> is_mutable pats) pat_act_list
    then Partial
    else Total

let check_partial = check_partial is_mutable

(* have toplevel handler when appropriate *)

let start_ctx n = [{left = []; right = omegas n}]

let check_total ~loc total lambda i handler_fun =
  if jumps_is_empty total then lambda
  else staticcatch ~loc:(branch_loc loc) lambda (i, []) (handler_fun ())

(* A failed guard can change fields that the remaining patterns read, even
   through a record type that declares them immutable. Compile the remaining
   rows as a fresh match instead of sharing the first match's projections
   and tests. Each group is partial: the new value may match no later row. *)
let guard_groups cases =
  let rec split = function
    | [] -> (false, [], [])
    | ((pat, act) as row) :: rest -> (
      let later_record, group, groups = split rest in
      match act.guard with
      | Some (guard, _)
        when later_record && not (Lambda_effects.no_side_effects guard) ->
        (true, [row], group :: groups)
      | _ ->
        let record =
          later_record
          || find_in_pat
               (function
                 | Tpat_record _ -> true
                 | _ -> false)
               pat
        in
        (record, row :: group, groups))
  in
  if List.exists (fun (_, act) -> act.guard <> None) cases then
    let _, group, groups = split cases in
    (group, groups)
  else (cases, [])

let rec compile_groups compile handler group = function
  | [] -> compile handler group Partial
  | next :: rest ->
    compile (fun () -> compile_groups compile handler next rest) group Partial

let compile_matching_group ~switch_loc repr arg handler_fun pat_act_list partial
    =
  let partial = check_partial pat_act_list partial in
  match partial with
  | Partial -> (
    let raise_num = Lambda_exits.next_raise_count () in
    let pm =
      {
        cases = List.map (fun (pat, act) -> ([pat], act)) pat_act_list;
        args = [(arg, Strict)];
        default = [([[omega]], raise_num)];
      }
    in
    try
      let lambda, _, total =
        compile_match ~switch_loc repr partial (start_ctx 1) pm
      in
      check_total ~loc:switch_loc total lambda raise_num handler_fun
    with Unused -> assert false (* ; handler_fun() *))
  | Total ->
    let pm =
      {
        cases = List.map (fun (pat, act) -> ([pat], act)) pat_act_list;
        args = [(arg, Strict)];
        default = [];
      }
    in
    let lambda, _, total =
      compile_match ~switch_loc repr partial (start_ctx 1) pm
    in
    assert (jumps_is_empty total);
    lambda

let compile_matching ~switch_loc repr handler arg cases partial =
  match guard_groups cases with
  | group, [] ->
    compile_matching_group ~switch_loc repr arg handler group partial
  | group, rest ->
    let id, saved = arg_to_var arg [] in
    bind Strict id arg
      (compile_groups
         (compile_matching_group ~switch_loc repr saved)
         handler group rest)

let partial_function loc () =
  let fname, line, char = Utf16_column.pos_info loc.Location.loc_start in
  let fname = Filename.basename fname in
  prim ~primitive:Praise
    ~args:
      [
        prim ~primitive:(Pmakeblock Blk_extension)
          ~args:
            [
              Transl_path.transl_normal_path Predef.path_match_failure;
              const
                (Const_block
                   ( Blk_tuple,
                     [const_string fname; const_int line; const_int char] ));
            ]
          loc;
      ]
    loc

let lower_dict_patterns pat_act_list =
  let lower = Dict_pattern.lowering (List.map fst pat_act_list) in
  List.map (fun (pat, act) -> (lower pat, act)) pat_act_list

let for_function loc repr param pat_act_list partial =
  let pat_act_list = lower_dict_patterns pat_act_list in
  compile_matching ~switch_loc:loc repr (partial_function loc) param
    pat_act_list partial

(* In the following two cases, exhaustiveness info is not available! *)
let for_trywith loc param pat_act_list =
  let pat_act_list = lower_dict_patterns pat_act_list in
  compile_matching ~switch_loc:loc None
    (fun () -> prim ~primitive:Praise ~args:[param] loc)
    param pat_act_list Partial

let simple_for_let loc param pat body =
  compile_matching ~switch_loc:loc None (partial_function loc) param
    (lower_dict_patterns [(pat, unguarded body)])
    Partial

(* Optimize binding of immediate tuples

   The goal of the implementation of 'for_let' below, which replaces
   'simple_for_let', is to avoid tuple allocation in cases such as
   this one:

     let (x,y) =
        let foo = ... in
        if foo then (1, 2) else (3,4)
     in bar

   The compiler easily optimizes the simple `let (x,y) = (1,2) in ...`
   case (call to Matching.for_multiple_match from Translcore), but
   didn't optimize situations where the rhs tuples are hidden under
   a more complex context.

   The idea comes from Alain Frisch who suggested and implemented
   the following compilation method, based on Lassign:

     let x = dummy in let y = dummy in
     begin
      let foo = ... in
      if foo then
        (let x1 = 1 in let y1 = 2 in x <- x1; y <- y1)
      else
        (let x2 = 3 in let y2 = 4 in x <- x2; y <- y2)
     end;
     bar

   The current implementation from Gabriel Scherer uses Lstaticcatch /
   Lstaticraise instead:

     catch
       let foo = ... in
       if foo then
         (let x1 = 1 in let y1 = 2 in exit x1 y1)
       else
        (let x2 = 3 in let y2 = 4 in exit x2 y2)
     with x y ->
       bar

   The catch/exit is used to avoid duplication of the let body ('bar'
   in the example), on 'if' branches for example; it is useless for
   linear contexts such as 'let', but we don't need to be careful to
   generate nice code because Simplif will remove such useless
   catch/exit.
*)

let for_let loc param pat body =
  match pat.pat_desc with
  | Tpat_any ->
    (* This eliminates a useless variable (and stack slot in bytecode)
       for "let _ = ...". See #6865. *)
    seq param body
  | Tpat_var (id, _) ->
    (* fast path, and keep track of simple bindings to unboxable numbers *)
    let_ Strict id param body
  | _ -> simple_for_let loc param pat body

(* Handling of tupled functions and matchings *)

(* Easy case since variables are available *)
let flatten_pattern size p =
  match p.pat_desc with
  | Tpat_tuple args -> args
  | Tpat_any -> omegas size
  | _ -> raise Cannot_flatten

let rec flatten_pat_line size p k =
  match p.pat_desc with
  | Tpat_any -> omegas size :: k
  | Tpat_tuple args -> args :: k
  | Tpat_or (p1, p2, _) -> flatten_pat_line size p1 (flatten_pat_line size p2 k)
  | Tpat_alias (p, _, _) ->
    (* Note: if this 'as' pat is here, then this is a
       useless binding, solves PR#3780 *)
    flatten_pat_line size p k
  | _ -> fatal_error "Matching.flatten_pat_line"

let flatten_cases size cases =
  List.map
    (fun (ps, action) ->
      match ps with
      | [p] -> (flatten_pattern size p, action)
      | _ -> fatal_error "Matching.flatten_cases")
    cases

let flatten_matrix size pss =
  List.fold_right
    (fun ps r ->
      match ps with
      | [p] -> flatten_pat_line size p r
      | _ -> fatal_error "Matching.flatten_matrix")
    pss []

let flatten_def size def =
  List.map (fun (pss, i) -> (flatten_matrix size pss, i)) def

let flatten_pm size args pm =
  {
    args;
    cases = flatten_cases size pm.cases;
    default = flatten_def size pm.default;
  }

let flatten_precompiled size args pmh =
  match pmh with
  | Pm pm -> Pm (flatten_pm size args pm)
  | PmOr {body = b; handlers = hs; or_matrix = m} ->
    PmOr
      {
        body = flatten_pm size args b;
        handlers =
          List.map
            (fun (mat, i, vars, pm) -> (flatten_matrix size mat, i, vars, pm))
            hs;
        or_matrix = flatten_matrix size m;
      }
  | PmVar _ -> assert false

(*
   compile_flattened is a ``comp_fun'' argument to comp_match_handlers.
   Hence it needs a fourth argument, which it ignores
*)

let compile_flattened ~switch_loc repr partial ctx _ pmh =
  match pmh with
  | Pm pm -> compile_match ~switch_loc repr partial ctx pm
  | PmOr {body = b; handlers = hs} ->
    let lam, arm_loc, total = compile_match ~switch_loc repr partial ctx b in
    compile_orhandlers
      (compile_match ~switch_loc repr partial)
      lam arm_loc total ctx hs
  | PmVar _ -> assert false

let do_for_multiple_match loc paraml handler pat_act_list partial =
  let repr = None in
  let partial = check_partial pat_act_list partial in
  let raise_num, pm1 =
    match partial with
    | Partial ->
      let raise_num = Lambda_exits.next_raise_count () in
      ( raise_num,
        {
          cases = List.map (fun (pat, act) -> ([pat], act)) pat_act_list;
          args =
            [(prim ~primitive:(Pmakeblock Blk_tuple) ~args:paraml loc, Strict)];
          default = [([[omega]], raise_num)];
        } )
    | _ ->
      ( -1,
        {
          cases = List.map (fun (pat, act) -> ([pat], act)) pat_act_list;
          args =
            [(prim ~primitive:(Pmakeblock Blk_tuple) ~args:paraml loc, Strict)];
          default = [];
        } )
  in

  try
    try
      (* Once for checking that compilation is possible *)
      let next, nexts = split_precompile None pm1 in

      let size = List.length paraml
      and idl = List.map (fun _ -> Ident.create "match") paraml in
      let args = List.map (fun id -> (var id, Alias)) idl in

      let flat_next = flatten_precompiled size args next
      and flat_nexts =
        List.map (fun (e, pm) -> (e, flatten_precompiled size args pm)) nexts
      in

      let lam, _, total =
        comp_match_handlers
          (compile_flattened ~switch_loc:loc repr)
          partial (start_ctx size) () flat_next flat_nexts
      in
      List.fold_right2 (bind Strict) idl paraml
        (match partial with
        | Partial -> check_total ~loc total lam raise_num handler
        | Total ->
          assert (jumps_is_empty total);
          lam)
    with Cannot_flatten -> (
      let lambda, _, total =
        compile_match ~switch_loc:loc None partial (start_ctx 1) pm1
      in
      match partial with
      | Partial -> check_total ~loc total lambda raise_num handler
      | Total ->
        assert (jumps_is_empty total);
        lambda)
  with Unused -> assert false (* ; partial_function loc () *)

(* PR#4828: Believe it or not, the 'paraml' argument below
   may not be side effect free. *)

let param_to_var param =
  match param with
  | Lvar v -> (v, None)
  | _ -> (Ident.create "match", Some param)

let bind_opt (v, eo) k =
  match eo with
  | None -> k
  | Some e -> Lambda.bind Strict v e k

let for_multiple_match loc paraml pat_act_list partial =
  let pat_act_list = lower_dict_patterns pat_act_list in
  let v_paraml = List.map param_to_var paraml in
  let paraml = List.map (fun (v, _) -> var v) v_paraml in
  let compile = do_for_multiple_match loc paraml in
  let handler = partial_function loc in
  List.fold_right bind_opt v_paraml
    (match guard_groups pat_act_list with
    | group, [] -> compile handler group partial
    | group, rest -> compile_groups compile handler group rest)
