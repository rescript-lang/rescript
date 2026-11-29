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

(* Generic walks over a Lambda term: which variables are free, substituting
   for them, and the canonical key two terms are compared by. Each builds only
   through Lambda's constructors, so what comes out is normalized like any
   other term. *)

open Lambda

(* Preserve the option wrapper so unchanged switch defaults do not rebuild
   their parent node. *)
let option_branch_map_sharing option f =
  match option with
  | None -> option
  | Some (value, loc) ->
    let mapped = f value in
    if mapped == value then option else Some (mapped, loc)

let rec map_cases_sharing cases f =
  match cases with
  | [] -> cases
  | (key, value, loc) :: tl ->
    let mapped = f value in
    let tl' = map_cases_sharing tl f in
    if mapped == value && tl' == tl then cases else (key, mapped, loc) :: tl'

(** [shallow_map_sharing f lam] rewrites [lam]'s immediate children with [f]
    and rebuilds the node through its smart constructor, so the result is
    normalized. A node whose children all come back physically unchanged is
    returned as-is, so a traversal that rewrites nothing allocates nothing. *)
let shallow_map_sharing (f : t -> t) (lam : t) : t =
  match lam with
  | Lvar _ | Lglobal_module _ | Lconst _ | Lbreak | Lcontinue -> lam
  | Lapply ap ->
    let fn = f ap.ap_func in
    let args = Ext_list.map_sharing ap.ap_args f in
    if fn == ap.ap_func && args == ap.ap_args then lam
    else apply ~result_not_nested:ap.ap_result_not_nested fn args ap.ap_loc
  | Lfunction {params; body; attr; loc} ->
    let body' = f body in
    if body' == body then lam else function_ ~loc ~attr ~params ~body:body'
  | Llet (k, id, e, b) ->
    let e' = f e and b' = f b in
    if e' == e && b' == b then lam else let_ k id e' b'
  | Lletrec (bs, b) ->
    let bs' = Ext_list.map_snd_sharing bs f and b' = f b in
    if bs' == bs && b' == b then lam else letrec bs' b'
  | Lprim {primitive; args; loc} ->
    let args' = Ext_list.map_sharing args f in
    if args' == args then lam else prim ~primitive ~args:args' loc
  | Lswitch (e, sw) ->
    let e' = f e in
    let consts = map_cases_sharing sw.sw_consts f in
    let blocks = map_cases_sharing sw.sw_blocks f in
    let fail = option_branch_map_sharing sw.sw_failaction f in
    if
      e' == e && consts == sw.sw_consts && blocks == sw.sw_blocks
      && fail == sw.sw_failaction
    then lam
    else
      switch e'
        {sw with sw_consts = consts; sw_blocks = blocks; sw_failaction = fail}
  | Lstringswitch (e, cases, d, loc) ->
    let e' = f e in
    let cases' = map_cases_sharing cases f in
    let d' = option_branch_map_sharing d f in
    if e' == e && cases' == cases && d' == d then lam
    else stringswitch ~loc e' cases' d'
  | Lstaticraise (i, args) ->
    let args' = Ext_list.map_sharing args f in
    if args' == args then lam else staticraise i args'
  | Lstaticcatch (b, h, hd, loc) ->
    let b' = f b and hd' = f hd in
    if b' == b && hd' == hd then lam else staticcatch ~loc b' h hd'
  | Ltrywith (b, id, h) ->
    let b' = f b and h' = f h in
    if b' == b && h' == h then lam else try_ b' id h'
  | Ltryfinally (b, fin) ->
    let b' = f b and fin' = f fin in
    if b' == b && fin' == fin then lam else try_finally b' fin'
  | Lifthenelse (a, b, c, {if_loc; then_loc; else_loc}) ->
    let a' = f a and b' = f b and c' = f c in
    if a' == a && b' == b && c' == c then lam
    else if_ ~loc:if_loc ~then_loc ~else_loc a' b' c'
  | Lsequence (a, b) ->
    let a' = f a and b' = f b in
    if a' == a && b' == b then lam else seq a' b'
  | Lwhile (a, b) ->
    let a' = f a and b' = f b in
    if a' == a && b' == b then lam else while_ a' b'
  | Lfor (id, a, b, d, c) ->
    let a' = f a and b' = f b and c' = f c in
    if a' == a && b' == b && c' == c then lam else for_ id a' b' d c'
  | Lfor_of (id, a, b) ->
    let a' = f a and b' = f b in
    if a' == a && b' == b then lam else for_of id a' b'
  | Lfor_await_of (id, a, b) ->
    let a' = f a and b' = f b in
    if a' == a && b' == b then lam else for_await_of id a' b'
  | Lassign (id, b) ->
    let b' = f b in
    if b' == b then lam else assign id b'

let is_no_branch_loc (loc : branch_loc) =
  loc == no_branch_loc
  || (loc.pat_loc = Location.none && loc.body_loc = Location.none)

let is_no_if_locs ({if_loc; then_loc; else_loc} : if_locs) =
  (if_loc == Location.none || if_loc = Location.none)
  && is_no_branch_loc then_loc && is_no_branch_loc else_loc

let rec drop_cases_sharing :
    'a. ('a * t * branch_loc) list -> ('a * t * branch_loc) list = function
  | [] as cases -> cases
  | (key, arm, arm_loc) :: tl as cases ->
    let arm' = drop_locations arm in
    let tl' = drop_cases_sharing tl in
    if arm' == arm && is_no_branch_loc arm_loc && tl' == tl then cases
    else (key, arm', no_branch_loc) :: tl'

and drop_opt_branch_sharing = function
  | None as opt -> opt
  | Some (arm, arm_loc) as opt ->
    let arm' = drop_locations arm in
    if arm' == arm && is_no_branch_loc arm_loc then opt
    else Some (arm', no_branch_loc)

and drop_locations (lam : t) : t =
  let loc = Location.none in
  match lam with
  | Lapply {ap_func; ap_args; ap_loc; ap_result_not_nested} ->
    (* The mark is a fact about the value at this module's types, so it is
       kept for the module that inlines this body *)
    let ap_func' = drop_locations ap_func in
    let ap_args' = Ext_list.map_sharing ap_args drop_locations in
    if
      (ap_loc == loc || ap_loc = loc)
      && ap_func' == ap_func && ap_args' == ap_args
    then lam
    else apply ~result_not_nested:ap_result_not_nested ap_func' ap_args' loc
  | Lfunction {params; body; attr; loc = fn_loc} ->
    let body' = drop_locations body in
    if (fn_loc == loc || fn_loc = loc) && body' == body then lam
    else function_ ~loc ~attr ~params ~body:body'
  | Lprim {primitive; args; loc = prim_loc} ->
    let args' = Ext_list.map_sharing args drop_locations in
    if (prim_loc == loc || prim_loc = loc) && args' == args then lam
    else prim ~primitive ~args:args' loc
  | Lifthenelse (a, b, c, locs) ->
    let a' = drop_locations a in
    let b' = drop_locations b in
    let c' = drop_locations c in
    if a' == a && b' == b && c' == c && is_no_if_locs locs then lam
    else if_ a' b' c'
  | Lswitch (e, sw) ->
    let e' = drop_locations e in
    let sw_consts' = drop_cases_sharing sw.sw_consts in
    let sw_blocks' = drop_cases_sharing sw.sw_blocks in
    let sw_failaction' = drop_opt_branch_sharing sw.sw_failaction in
    if
      e' == e && sw_consts' == sw.sw_consts && sw_blocks' == sw.sw_blocks
      && sw_failaction' == sw.sw_failaction
      && (sw.sw_loc == loc || sw.sw_loc = loc)
    then lam
    else
      switch e'
        {
          sw with
          sw_consts = sw_consts';
          sw_blocks = sw_blocks';
          sw_failaction = sw_failaction';
          sw_loc = loc;
        }
  | Lstringswitch (e, sw, d, sw_loc) ->
    let e' = drop_locations e in
    let sw' = drop_cases_sharing sw in
    let d' = drop_opt_branch_sharing d in
    if e' == e && sw' == sw && d' == d && (sw_loc == loc || sw_loc = loc) then
      lam
    else stringswitch e' sw' d'
  | Lstaticcatch (e1, xs, e2, handler_loc) ->
    let e1' = drop_locations e1 in
    let e2' = drop_locations e2 in
    if e1' == e1 && e2' == e2 && is_no_branch_loc handler_loc then lam
    else staticcatch e1' xs e2'
  | _ -> shallow_map_sharing drop_locations lam

(*
   Those keys are later compared with Stdlib.compare.
   For that reason, they should not include cycles.
*)

exception Not_simple

let max_raw = 32

let make_key e =
  let count = ref 0 (* Used for controling size *)
  and make_key = Ident.make_key_generator () in
  (* make_key is used for normalizing let-bound variables *)
  let rec tr_rec env e =
    incr count;
    if !count > max_raw then raise_notrace Not_simple;
    (* Too big ! *)
    match e with
    | Lvar id -> ( try Ident.find_same id env with Not_found -> e)
    | Lglobal_module _ | Lconst _ -> e
    | Lapply ap ->
      (* The mark stays: actions with equal keys are shared *)
      apply ~result_not_nested:ap.ap_result_not_nested (tr_rec env ap.ap_func)
        (tr_recs env ap.ap_args) Location.none
    | Llet (Alias, x, ex, e) ->
      (* Ignore aliases -> substitute *)
      let ex = tr_rec env ex in
      tr_rec (Ident.add x ex env) e
    | Llet ((Strict | StrictOpt), x, ex, Lvar v) when Ident.same v x ->
      tr_rec env ex
    | Llet (str, x, ex, e) ->
      (* Because of side effects, keep other lets with normalized names *)
      let ex = tr_rec env ex in
      let y = make_key x in
      let_ str y ex (tr_rec (Ident.add x (var y) env) e)
    | Lprim {primitive = p; args = es; loc = _} ->
      prim ~primitive:p ~args:(tr_recs env es) Location.none
    | Lswitch (e, sw) -> switch (tr_rec env e) (tr_sw env sw)
    | Lstringswitch (e, sw, d, _) ->
      stringswitch (tr_rec env e)
        (List.map (fun (s, e, _) -> (s, tr_rec env e, no_branch_loc)) sw)
        (tr_opt env d)
    | Lstaticraise (i, es) -> staticraise i (tr_recs env es)
    | Lstaticcatch (e1, xs, e2, _) ->
      staticcatch (tr_rec env e1) xs (tr_rec env e2)
    | Ltrywith (e1, x, e2) -> try_ (tr_rec env e1) x (tr_rec env e2)
    | Ltryfinally (e1, e2) -> try_finally (tr_rec env e1) (tr_rec env e2)
    | Lifthenelse (cond, ifso, ifnot, _) ->
      if_ (tr_rec env cond) (tr_rec env ifso) (tr_rec env ifnot)
    | Lsequence (e1, e2) -> seq (tr_rec env e1) (tr_rec env e2)
    | Lbreak -> break
    | Lcontinue -> continue
    | Lassign (x, e) -> assign x (tr_rec env e)
    | Lletrec _ | Lfunction _ | Lfor _ | Lfor_of _ | Lfor_await_of _ | Lwhile _
      ->
      raise_notrace Not_simple
  and tr_recs env es = List.map (tr_rec env) es
  and tr_sw env sw =
    {
      sw with
      sw_consts =
        List.map
          (fun (i, e, _) -> (i, tr_rec env e, no_branch_loc))
          sw.sw_consts;
      sw_blocks =
        List.map
          (fun (i, e, _) -> (i, tr_rec env e, no_branch_loc))
          sw.sw_blocks;
      sw_failaction = tr_opt env sw.sw_failaction;
      sw_loc = Location.none;
    }
  and tr_opt env = function
    | None -> None
    | Some (e, _) -> Some (tr_rec env e, no_branch_loc)
  in

  try Some (tr_rec Ident.empty e) with Not_simple -> None

let rec exists_cases cases f =
  match cases with
  | [] -> false
  | (_, e, _) :: tl -> f e || exists_cases tl f

let exists_opt_branch opt f =
  match opt with
  | None -> false
  | Some (e, _) -> f e

(* Does any immediate child satisfy [f]? Short-circuits. *)
let shallow_exists (f : t -> bool) (lam : t) : bool =
  match lam with
  | Lvar _ | Lglobal_module _ | Lconst _ | Lbreak | Lcontinue -> false
  | Lapply {ap_func; ap_args} -> f ap_func || List.exists f ap_args
  | Lfunction {body} -> f body
  | Llet (_, _, arg, body) -> f arg || f body
  | Lletrec (decl, body) -> f body || Ext_list.exists_snd decl f
  | Lprim {args} -> List.exists f args
  | Lswitch (arg, {sw_consts; sw_blocks; sw_failaction}) ->
    f arg || exists_cases sw_consts f || exists_cases sw_blocks f
    || exists_opt_branch sw_failaction f
  | Lstringswitch (arg, cases, default, _) ->
    f arg || exists_cases cases f || exists_opt_branch default f
  | Lstaticraise (_, args) -> List.exists f args
  | Lstaticcatch (e1, _, e2, _) -> f e1 || f e2
  | Ltrywith (e1, _, e2) | Ltryfinally (e1, e2) -> f e1 || f e2
  | Lifthenelse (e1, e2, e3, _) -> f e1 || f e2 || f e3
  | Lsequence (e1, e2) -> f e1 || f e2
  | Lwhile (e1, e2) -> f e1 || f e2
  | Lfor (_, e1, e2, _, e3) -> f e1 || f e2 || f e3
  | Lfor_of (_, e1, e2) | Lfor_await_of (_, e1, e2) -> f e1 || f e2
  | Lassign (_, e) -> f e

let iter f lam =
  ignore
    (shallow_exists
       (fun x ->
         f x;
         false)
       lam)

let free_ids get l =
  let fv = ref Set_ident.empty in
  let rec free l =
    iter free l;
    fv := List.fold_left (fun acc id -> Set_ident.add id acc) !fv (get l);
    match l with
    | Lfunction {params} ->
      List.iter (fun param -> fv := Set_ident.remove param !fv) params
    | Llet (_str, id, _arg, _body) -> fv := Set_ident.remove id !fv
    | Lletrec (decl, _body) ->
      List.iter (fun (id, _exp) -> fv := Set_ident.remove id !fv) decl
    | Lstaticcatch (_e1, (_, vars), _e2, _) ->
      List.iter (fun id -> fv := Set_ident.remove id !fv) vars
    | Ltrywith (_e1, exn, _e2) -> fv := Set_ident.remove exn !fv
    | Lfor (v, _e1, _e2, _dir, _e3) -> fv := Set_ident.remove v !fv
    | Lfor_of (v, _e1, _e2) | Lfor_await_of (v, _e1, _e2) ->
      fv := Set_ident.remove v !fv
    | Lassign (id, _e) -> fv := Set_ident.add id !fv
    | Lvar _ | Lglobal_module _ | Lconst _ | Lapply _ | Lprim _ | Lswitch _
    | Lstringswitch _ | Lstaticraise _ | Ltryfinally _ | Lifthenelse _
    | Lsequence _ | Lbreak | Lcontinue | Lwhile _ ->
      ()
  in
  free l;
  !fv

let free_variables l =
  free_ids
    (function
      | Lvar id -> [id]
      | _ -> [])
    l

let assigned_variables l =
  let assigned = ref Set_ident.empty in
  (* [visit] is the one callback of the walk, where [iter] would allocate a
     closure for each node *)
  let rec walk l =
    (match l with
    | Lassign (id, _) -> assigned := Set_ident.add id !assigned
    | _ -> ());
    ignore (shallow_exists visit l)
  and visit l =
    walk l;
    false
  in
  walk l;
  !assigned

(* Substitution rebuilds through [shallow_map_sharing], so the result is
   normalized and an untouched subterm is returned physically unchanged. *)
let subst_lambda s lam =
  let rec subst l =
    match l with
    | Lvar id -> ( try Ident.find_same id s with Not_found -> l)
    | _ -> shallow_map_sharing subst l
  in
  subst lam
