(* Copyright (C) 2015 - 2016 Bloomberg Finance L.P.
 * Copyright (C) 2017 - Hongbo Zhang, Authors of ReScript 
 * This program is free software: you can redistribute it and/or modify
 * it under the terms of the GNU Lesser General Public License as published by
 * the Free Software Foundation, either version 3 of the License, or
 * (at your option) any later version.
 *
 * In addition to the permissions granted to you by the LGPL, you may combine
 * or link a "work that uses the Library" with a publicly distributed version
 * of this file to produce a combined library or application, then distribute
 * that combined work under the terms of your choosing, with no requirement
 * to comply with the obligations normally placed on you by section 4 of the
 * LGPL version 3 (or the corresponding section of a later version of the LGPL
 * should you choose to use a later version).
 *
 * This program is distributed in the hope that it will be useful,
 * but WITHOUT ANY WARRANTY; without even the implied warranty of
 * MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
 * GNU Lesser General Public License for more details.
 * 
 * You should have received a copy of the GNU Lesser General Public License
 * along with this program; if not, write to the Free Software
 * Foundation, Inc., 59 Temple Place - Suite 330, Boston, MA 02111-1307, USA. *)

type outcome = Eval_false | Eval_true | Eval_unknown

let id_is_for_sure_true_in_boolean (tbl : Lam_stats.ident_tbl) id =
  match Hash_ident.find_opt tbl id with
  | Some
      (Normal_optional
         {
           payload =
             Lconst (Const_js_false | Const_js_null | Const_js_undefined _);
         }) ->
    Eval_false
  | Some (Constant Const_js_true) -> Eval_true
  | Some (Constant (Const_int i)) -> if i = 0l then Eval_false else Eval_true
  | Some (Constant (Const_js_false | Const_js_null | Const_js_undefined _)) ->
    Eval_false
  | Some
      ( Normal_optional _ | ImmutableBlock _ | Constant _ | Module _
      | FunctionId _
      | OptionalBlock (_, (Null | Null_undefined)) )
  | None ->
    Eval_unknown

let is_const_some (cst : Lambda.structured_constant) : bool =
  match cst with
  | Const_some _ -> true
  | _ -> false

(* How deep inlining may nest: simplifying an inlined body can inline the
   functions it calls, and so on. Without a bound, a chain of small functions
   that each call the previous one gets the whole chain inlined into every
   function, which is quadratic in the length of the chain. Functions marked
   [@inline] are always inlined. *)
let max_inline_depth = 4

(* Case-of-case for options.

   Once inlined, a chain like [x->Option.map(f)->Option.getOr(d)] is
   {[ let y = if x is Some then Some(f(x)) else None in
      if y is Some then val(y) else d ]}
   The second test only finds out which branch of the first one ran.
   [fold_option_test] moves it into those branches:
   {[ if x is Some then f(x) else d ]}
   A branch that ends in [Some(e)] takes the [Some] side, with [e] for the
   payload. A branch that ends in [None] takes the other side. A branch that
   ends in any other option tests it there. This is what a hand-written
   [switch] compiles to. The pass works bottom-up, so a chain folds from its
   first helper on, and each fold gives the next one known branches. *)

(* How a branch of an option-valued term ends *)
type option_leaf =
  | Leaf_some of Lambda.t * [`Boxed | `Unboxed | `Value of Lambda.t]
      (** A [Some], with its payload. The tag says what the option's value
          is, which the fold puts in place of a use of [y] itself.
          - [`Boxed]: the option is built by [Psome], so its value may wrap
            the payload, as [Some(None)] wraps [undefined]. The fold has no
            value for [y]. When the [Some] side is [y] itself, the branch
            stays as it is; any other use of [y] stops the fold.
          - [`Unboxed]: the option is built by [Psome_not_nest], or is a
            variable recorded as such a [Some], so its value is the
            payload itself.
          - [`Value v]: the option's value is [v]. Either [v] is a variable
            tested to be [Some] on the way to this branch, whose payload is
            [val_from_option(v)], or [v] is a constant [Some] that
            allocates nothing, such as [Some(1)]: its payload is the
            constant [1], and [Some(1)] itself compiles to [1]. *)
  | Leaf_none
  | Leaf_unknown  (** any other option, tested where it is *)
  | Leaf_jump  (** a branch that does not return: a static exit or a raise *)

exception Not_foldable

(* Whether [z] is recorded as a [Some] built by [Psome_not_nest], whose
   value is its payload *)
let is_not_nested_some (tbl : Lam_stats.ident_tbl) z =
  match Hash_ident.find_opt tbl z with
  | Some (Normal_optional {not_nested}) -> not_nested
  | _ -> false

(* Record [p] as a [Some] built by [Psome_not_nest] whose payload is [p]
   itself. The fold binds [p] to the payload of such a [Some] and puts [p]
   in place of the option, so the record of the option goes with it. With
   this record, a test of [p] the fold does not see, through an alias or in
   code inlined in a later round, is still resolved, and the next fold knows
   [p] as a [Some]. [collect_info] keeps the record for the next rounds and
   copies it to the aliases of [p]. *)
let record_not_nested_some (tbl : Lam_stats.ident_tbl) p =
  Hash_ident.replace tbl p
    (Normal_optional {payload = Lambda.var p; not_nested = true})

let option_leaf ~tbl ~some_vars (lam : Lambda.t) : option_leaf =
  match lam with
  | Lprim {primitive = Psome; args = [e]} -> Leaf_some (e, `Boxed)
  | Lprim {primitive = Psome_not_nest; args = [e]} -> Leaf_some (e, `Unboxed)
  | Lconst (Const_js_undefined _) -> Leaf_none
  (* A constant [Some] that allocates nothing, such as [Some(1)]. A constant
     [Some(None)] or [Some()] allocates its box, so it is tested where it
     is. *)
  | Lconst (Const_some c as cst) when not (Lambda.const_is_allocating cst) ->
    Leaf_some (Lambda.const c, `Value lam)
  | Lvar z when is_not_nested_some tbl z -> Leaf_some (lam, `Unboxed)
  | Lvar z when List.exists (Ident.same z) some_vars ->
    Leaf_some
      ( Lambda.prim ~primitive:Pval_from_option ~args:[lam] Location.none,
        `Value lam )
  | Lstaticraise _ | Lprim {primitive = Praise} -> Leaf_jump
  | Lvar _ | Lconst _ | Lapply _ | Lprim _ | Lglobal_module _ -> Leaf_unknown
  | Lfunction _ | Lassign _ | Lletrec _ | Ltrywith _ | Ltryfinally _ | Lwhile _
  | Lfor _ | Lfor_of _ | Lfor_await_of _ | Lbreak | Lcontinue
  (* the branches, which [map_option_leaves] enters *)
  | Llet _ | Lsequence _ | Lifthenelse _ | Lswitch _ | Lstringswitch _
  | Lstaticcatch _ ->
    raise_notrace Not_foldable

(* The most nodes a fold visits in each of three walks: the two walks of
   the option it tests, whose branches hold the folds of the helpers before
   it, one to count its leaves and one to rewrite them, and the rewrite of
   the two branches of the test, where a chain written with [let]s holds the
   rest of the chain. Without a bound, a chain of n helpers would take time
   quadratic in n. *)
let max_option_walk = 500

(* [lam] with [f] applied to the leaf of each branch. In the then branch of
   [if z is Some], [z] is known to be [Some]. A branch that ends in a [try],
   a loop, a function or a [let rec] raises [Not_foldable], as these are not
   walked, and so does a walk longer than [max_option_walk]. *)
let map_option_leaves ~tbl (f : option_leaf -> Lambda.t -> Lambda.t)
    (lam : Lambda.t) : Lambda.t =
  let budget = ref max_option_walk in
  let rec go some_vars (lam : Lambda.t) : Lambda.t =
    decr budget;
    if !budget < 0 then raise_notrace Not_foldable;
    match lam with
    | Llet (kind, id, e, body) ->
      let body' = go some_vars body in
      if body' == body then lam else Lambda.let_ kind id e body'
    | Lsequence (e, rest) ->
      let rest' = go some_vars rest in
      if rest' == rest then lam else Lambda.seq e rest'
    | Lifthenelse (cond, then_, else_, locs) -> (
      let then' =
        match cond with
        | Lprim {primitive = Pis_not_none; args = [Lvar z]} ->
          go (z :: some_vars) then_
        | _ -> go some_vars then_
      in
      let else' = go some_vars else_ in
      if then' == then_ && else' == else_ then lam
      else
        match locs with
        | No_if_locs -> Lambda.if_ cond then' else'
        | If_locs {if_loc; then_loc; else_loc} ->
          Lambda.if_ ~loc:if_loc ~then_loc ~else_loc cond then' else')
    | Lswitch (arg, sw) ->
      let consts = cases some_vars sw.sw_consts in
      let blocks = cases some_vars sw.sw_blocks in
      let fail = default some_vars sw.sw_failaction in
      if
        consts == sw.sw_consts && blocks == sw.sw_blocks
        && fail == sw.sw_failaction
      then lam
      else
        Lambda.switch arg
          {sw with sw_consts = consts; sw_blocks = blocks; sw_failaction = fail}
    | Lstringswitch (arg, cs, d, loc) ->
      let cs' = cases some_vars cs and d' = default some_vars d in
      if cs' == cs && d' == d then lam else Lambda.stringswitch ~loc arg cs' d'
    | Lstaticcatch (body, exit, handler, loc) ->
      let body' = go some_vars body and handler' = go some_vars handler in
      if body' == body && handler' == handler then lam
      else Lambda.staticcatch ~loc body' exit handler'
    | _ -> f (option_leaf ~tbl ~some_vars lam) lam
  and cases :
      'k.
      Ident.t list ->
      ('k * Lambda.t * Lambda.branch_loc) list ->
      ('k * Lambda.t * Lambda.branch_loc) list =
   fun some_vars cs ->
    Ext_list.map_sharing cs (fun ((k, arm, loc) as case) ->
        let arm' = go some_vars arm in
        if arm' == arm then case else (k, arm', loc))
  and default some_vars d =
    match d with
    | None -> d
    | Some (arm, loc) ->
      let arm' = go some_vars arm in
      if arm' == arm then d else Some (arm', loc)
  in
  go [] lam

(* Whether [lam] may be copied: a variable, or a constant that allocates
   nothing *)
let is_small (lam : Lambda.t) =
  match lam with
  | Lvar _ -> true
  | Lconst c -> not (Lambda.const_is_allocating c)
  | _ -> false

(* [lam] with the option [y] known to be [Some(payload)], or [None] when
   [payload] is [None]. [value ()] gives the code for [y] itself. Both may be
   copied, so they are variables or constants. *)
let subst_known_option ~budget y ~(payload : Lambda.t option)
    ~(value : unit -> Lambda.t) (lam : Lambda.t) : Lambda.t =
  let rec go (lam : Lambda.t) : Lambda.t =
    decr budget;
    if !budget < 0 then raise_notrace Not_foldable;
    match (lam, payload) with
    | Lprim {primitive = Pis_not_none; args = [Lvar v]}, _ when Ident.same v y
      ->
      Lambda.const (if payload <> None then Const_js_true else Const_js_false)
    | ( Lprim
          {
            primitive = Pval_from_option | Pval_from_option_not_nest;
            args = [Lvar v];
          },
        Some payload )
      when Ident.same v y ->
      payload
    | Lvar v, _ when Ident.same v y -> value ()
    | _ -> Lambda_traverse.shallow_map_sharing go lam
  in
  go lam

(* Whether [a], the [Some] side of a test of [y], may be copied into
   several branches: it is a variable such as [y] itself, a constant that
   allocates nothing, or the payload of [y]. In each branch that ends in a
   [Some] built by [Psome_not_nest] or in a variable known to be a [Some],
   [subst_known_option] turns [y] and its payload into a variable or a
   constant, so the copies add no code. In a branch that ends in a [Some]
   built by [Psome], an [a] that is [y] itself keeps the branch as it is,
   and any other use of [y] stops the fold. In [orElse(b)->getOr(d)],
   [a] is the payload of [y]. *)
let is_small_payload_use y (a : Lambda.t) =
  is_small a
  ||
  match a with
  | Lprim
      {
        primitive = Pval_from_option | Pval_from_option_not_nest;
        args = [Lvar v];
      } ->
    Ident.same v y
  | _ -> false

(* [e] if it may be copied, else a variable that [bind] binds to [e] *)
let share name (e : Lambda.t) : Lambda.t * (Lambda.t -> Lambda.t) =
  if is_small e then (e, Fun.id)
  else
    let id = Ident.rename name in
    (Lambda.var id, Lam_util.refine_let ~kind:Strict id e)

(* [let y = c in if y is Some then a else b], with the test moved into the
   branches of [c]. A branch of [c] that ends in [Some(e)] gets a copy of
   [a], one that ends in [None] gets a copy of [b], and one that ends in any
   other option gets a test of that option, with a copy of each. A branch
   that raises or jumps away gets nothing. The result is [None], and
   nothing is folded, when:
   - no branch of [c] is known to be [Some] or [None], so the fold would
     only move the test;
   - more than one branch of [c] ends in an option that is not known. Each
     such branch gets a new test, so with at most one a fold adds at most
     one test, and a chain does not copy the tests of the rest of it into
     every branch of a [switch];
   - [a] would be copied more than once and is not what
     [is_small_payload_use] allows;
   - [b] would be copied more than once and is not a variable or a
     constant that allocates nothing ([is_small]);
   - [a] uses [y] inside a larger term, as in [(y, 1)], in a branch that
     ends in a [Some] built by [Psome], which gives no value for [y] (see
     [option_leaf]). When [a] is [y] itself, that branch stays as it is;
   - a walk is longer than [max_option_walk]. *)
let fold_option_test ~tbl ~locs y (c : Lambda.t) (a : Lambda.t) (b : Lambda.t) :
    Lambda.t option =
  let a_is_y =
    match a with
    | Lvar v -> Ident.same v y
    | _ -> false
  in
  (* The branches of [c] known to be [Some] or [None], those that end in
     another option, and the copies of [a] and [b] the fold would make *)
  let known = ref 0 and unknowns = ref 0 in
  let a_copies = ref 0 and b_copies = ref 0 in
  let count leaf lam =
    (match leaf with
    | Leaf_some _ ->
      incr known;
      incr a_copies
    | Leaf_none ->
      incr known;
      incr b_copies
    | Leaf_unknown ->
      incr unknowns;
      incr a_copies;
      incr b_copies
    | Leaf_jump -> ());
    lam
  in
  match map_option_leaves ~tbl count c with
  | exception Not_foldable -> None
  | _ when !known = 0 || !unknowns > 1 -> None
  | _ when !a_copies > 1 && not (is_small_payload_use y a) -> None
  | _ when !b_copies > 1 && not (is_small b) -> None
  | _ -> (
    let budget = ref max_option_walk in
    match
      subst_known_option ~budget y ~payload:None
        ~value:(fun () -> Lambda.const Lambda.const_shape_none)
        b
    with
    | exception Not_foldable -> None
    | b -> (
      let some_branch ~payload ~value =
        subst_known_option ~budget y ~payload:(Some payload) ~value a
      in
      (* The test that stays is the one the fold moved, so it keeps its
       locations *)
      let if_ cond then_ else_ =
        match (locs : Lambda.if_locs) with
        | No_if_locs -> Lambda.if_ cond then_ else_
        | If_locs {if_loc; then_loc; else_loc} ->
          Lambda.if_ ~loc:if_loc ~then_loc ~else_loc cond then_ else_
      in
      let fold_leaf leaf lam =
        match leaf with
        | Leaf_jump -> lam
        | Leaf_none -> b
        (* The [Some] side is [y] itself, as in [orElse], or in [getOr] on
           an option that is not nested, whose
           [val_from_option_not_nest(y)] is [y]. The leaf then stays an
           option that the next fold knows to be a [Some]. A [Some] built
           by [Psome] stays as it is. *)
        | Leaf_some (_, `Boxed) when a_is_y -> lam
        | Leaf_some (e, `Unboxed) when a_is_y ->
          (* The branch becomes [let p = e in p], with [p] recorded as a
             [Some], so that the next fold, such as [isSome], knows it is
             one. The [let] is built directly: [share] would let
             [refine_let] turn [let p = e in p] back into [e], the record of
             [p] as a [Some] would go with [p], and the next fold would test
             [e] again. Keeping [Psome_not_nest(e)] instead would leave a
             [Some] where the value is used, which costs a temporary in the
             JavaScript, as in inline_twin_test's [throws] and
             [nestedChains]. *)
          let p = Ident.rename y in
          record_not_nested_some tbl p;
          Lambda.let_ Strict p e (Lambda.var p)
        | Leaf_some (e, kind) -> (
          let payload, bind = share y e in
          match kind with
          | `Unboxed ->
            (* The value of the option is its payload, so a new variable for
             the payload is a [Some] too *)
            (match payload with
            | Lvar p when payload != e -> record_not_nested_some tbl p
            | _ -> ());
            bind (some_branch ~payload ~value:(fun () -> payload))
          | `Value value -> bind (some_branch ~payload ~value:(fun () -> value))
          | `Boxed ->
            bind
              (some_branch ~payload ~value:(fun () ->
                   raise_notrace Not_foldable)))
        | Leaf_unknown ->
          let value, bind = share y lam in
          let payload, bind_payload =
            share y
              (Lambda.prim ~primitive:Pval_from_option ~args:[value]
                 Location.none)
          in
          bind
            (if_
               (Lambda.prim ~primitive:Pis_not_none ~args:[value] Location.none)
               (bind_payload (some_branch ~payload ~value:(fun () -> value)))
               b)
      in
      match map_option_leaves ~tbl fold_leaf c with
      | exception Not_foldable -> None
      | folded -> Some folded))

let simplify_alias (meta : Lam_stats.t) (lam : Lambda.t) : Lambda.t =
  let inline_depth = ref 0 in
  (* The variables bound to a value of another module, as in [let f = M.f]
     or [let {f} = module(M)]: a call of one is a call of [M.f], which the
     case for other modules' functions below inlines *)
  let module_values : Lambda.t Hash_ident.t = Hash_ident.create 17 in
  let rec simpl (lam : Lambda.t) : Lambda.t =
    match lam with
    | Llet
        ( _,
          id,
          (Lprim
             {primitive = Pfield (_, Fld_module _); args = [Lglobal_module _]}
           as value),
          _ ) ->
      Hash_ident.replace module_values id value;
      Lambda_traverse.shallow_map_sharing simpl lam
    (* [let y = c in k], in three steps.

       1. If [c] is [Some(v)], [y] is recorded as that [Some] once [c] is
       simplified and before [k] is, for the test and unwrap cases below.
       [collect_info] made a record before this pass, but with the old [v];
       simplifying [v] may make it a constant or a variable (e.g. [f()]
       inlined to [41]). This also covers a [Some] argument bound to the
       parameter of a call inlined here.

       2. If [k] then is a test of [y], [fold_option_test] moves it into the
       branches of [c].

       3. A consequence of step 1: when [c] is [Some(v)], the record has
       resolved the tests of [y] in [k] already, so step 2 sees none. All
       of [k] is then the [Some] side, and the fold is given it as such. The
       record alone would keep [y] bound to the [Some]: an unwrap of [y]
       stays a call when [v] may not be copied, and [y] read as a value
       stays the [Some], which hides a constant [v] from the code after it.
       The fold binds [v] and puts it in their place: [let y = Some(f()) in
       g(val(y))] becomes [let p = f() in g(p)].

       An exported [y] keeps its binding, so only step 1 applies to it.
       [kind] is never [Variable]: only [Lam_pass_sroa], which runs later,
       makes those. *)
    | Llet (kind, y, c, k) -> (
      let c' = simpl c in
      let is_some =
        match c' with
        | Lprim {primitive = (Psome | Psome_not_nest) as primitive; args = [v]}
          ->
          Hash_ident.replace meta.ident_tbl y
            (Normal_optional
               {payload = v; not_nested = primitive = Psome_not_nest});
          true
        | _ -> false
      in
      let k' = simpl k in
      let folded =
        if Set_ident.mem y meta.export_idents then None
        else
          match k' with
          | Lifthenelse
              (Lprim {primitive = Pis_not_none; args = [Lvar v]}, a, b, locs)
            when Ident.same v y ->
            fold_option_test ~tbl:meta.ident_tbl ~locs y c' a b
          | _ when is_some ->
            (* No branch of [c'] is [None], so the [None] side goes nowhere *)
            fold_option_test ~tbl:meta.ident_tbl ~locs:No_if_locs y c' k'
              (Lambda.const Lambda.const_shape_none)
          | _ -> None
      in
      match folded with
      | Some lam -> lam
      | None -> if c' == c && k' == k then lam else Lambda.let_ kind y c' k')
    (* The same for an option tested where it is built, as in
       [Option.isSome(Option.map(x, f))] *)
    | Lprim {primitive = Pis_not_none; args = [c]; loc}
      when match c with
           | Lvar _ -> false
           | _ -> true -> (
      let c' = simpl c in
      match
        fold_option_test ~tbl:meta.ident_tbl ~locs:No_if_locs
          (Ident.create "opt") c'
          (Lambda.const Const_js_true)
          (Lambda.const Const_js_false)
      with
      | Some lam -> lam
      | None ->
        if c' == c then lam
        else Lambda.prim ~primitive:Pis_not_none ~args:[c'] loc)
    | Lapply {ap_func = Lvar v; ap_args; ap_loc; ap_result_not_nested}
      when Hash_ident.mem module_values v ->
      simpl
        (Lambda.apply ~result_not_nested:ap_result_not_nested
           (Hash_ident.find module_values v)
           ap_args ap_loc)
    (* In JSX preserve mode, keep a JSX tag like [M.make] as it is: flattening
       it may give a variable with a lowercase name, which JSX reads as an
       intrinsic element (#7432) *)
    | Lprim
        {
          primitive = Pjsx _ as primitive;
          args = (Lprim {primitive = Pfield (_, _)} as tag) :: rest;
          loc;
        }
      when !((Clflags.current ()).jsx_preserve) ->
      let rest' = Ext_list.map_sharing rest simpl in
      if rest' == rest then lam
      else Lambda.prim ~primitive ~args:(tag :: rest') loc
    | Lprim {primitive = Pfield (i, info) as primitive; args = [arg]; loc} -> (
      (* ATTENTION:
         Main use case, we should detect inline all immutable block .. *)
      match simpl arg with
      | Lvar v as l ->
        Lam_util.field_flatten_get
          (fun _ ->
            if l == arg then lam else Lambda.prim ~primitive ~args:[l] loc)
          v i info meta.ident_tbl
      | l -> if l == arg then lam else Lambda.prim ~primitive ~args:[l] loc)
    | Lprim
        {
          primitive = (Pval_from_option | Pval_from_option_not_nest) as p;
          args = [(Lvar v as lvar)];
        } as x -> (
      match Hash_ident.find_opt meta.ident_tbl v with
      | Some (OptionalBlock (l, _)) -> l
      (* [v] bound to [Some(l)]: unwrapping gives back [l], whether or not
         it was nested. Only substitute forms that are safe to repeat. *)
      | Some (Normal_optional {payload = Lvar _ as l}) -> l
      | Some (Normal_optional {payload = Lconst c as l})
        when not (Lambda.const_is_allocating c) ->
        l
      (* [v] bound to [some_not_nest(l)]: the option is [l] as it is, so
         [v] itself is the payload *)
      | Some (Normal_optional {not_nested = true}) -> lvar
      (* The type at the unwrap says the option is its payload *)
      | _ -> if p = Pval_from_option_not_nest then lvar else x)
    | Lifthenelse
        ( Lprim {primitive = Pis_not_none; args = [Lvar id]; loc = prim_loc},
          l2,
          l3,
          locs ) -> (
      let if_loc, then_loc, else_loc =
        match locs with
        | No_if_locs ->
          (Location.none, Lambda.no_branch_loc, Lambda.no_branch_loc)
        | If_locs {if_loc; then_loc; else_loc} -> (if_loc, then_loc, else_loc)
      in
      let cond_loc = if Lambda.has_loc if_loc then if_loc else prim_loc in
      match Hash_ident.find_opt meta.ident_tbl id with
      | Some (Constant c) when is_const_some c -> simpl l2
      | Some (ImmutableBlock _ | Normal_optional _) -> simpl l2
      | Some (OptionalBlock (l, Null)) ->
        Lambda.if_ ~loc:if_loc ~then_loc ~else_loc
          (Lambda.not_ cond_loc
             (Lambda.prim ~primitive:Pis_null ~args:[l] cond_loc))
          (simpl l2) (simpl l3)
      | Some (OptionalBlock (l, Null_undefined)) ->
        Lambda.if_ ~loc:if_loc ~then_loc ~else_loc
          (Lambda.not_ cond_loc
             (Lambda.prim ~primitive:Pis_null_undefined ~args:[l] cond_loc))
          (simpl l2) (simpl l3)
      | Some _ | None -> Lambda_traverse.shallow_map_sharing simpl lam)
    (* could be the code path
       {[ match x with
         | h::hs ->
       ]}
    *)
    | Lifthenelse (l1, l2, l3, _) -> (
      match l1 with
      | Lvar id -> (
        match id_is_for_sure_true_in_boolean meta.ident_tbl id with
        | Eval_true -> simpl l2
        | Eval_false -> simpl l3
        | Eval_unknown -> Lambda_traverse.shallow_map_sharing simpl lam)
      | _ -> Lambda_traverse.shallow_map_sharing simpl lam)
    (* complicated
           1. inline this function
           2. ...
           exports.Make=
           function(funarg)
       {var $$let=Make(funarg);
         return [0, $$let[5],... $$let[16]]}
    *)
    | Lapply
        {
          ap_func =
            Lprim
              {
                primitive = Pfield (_, Fld_module {name = fld_name});
                args = [Lglobal_module ident];
                _;
              } as l1;
          ap_args = args;
          ap_loc;
          ap_result_not_nested;
        } -> (
      match Lam_compile_env.query_external_id_info ident fld_name with
      | {
       persistent_closed_lambda = Some (Lfunction ({params; body} as lfunction));
      }
      (* A body stored in the other module's .cmj: only [@inline] functions
         and functors store one. Every full call of it is inlined, unless the
         body reads a global that [%%raw] code of this module shadows. *)
        when List.compare_lengths params args = 0
             && Lambda.lfunction_can_be_inlined lfunction
             && Lam_analysis.find_raw_declared meta.raw_declared body = None ->
        (* An argument without side effects that the body reads once takes
           the parameter's place, instead of a binding of its own *)
        let _, param_map =
          Lam_closure.is_closed_with_map Set_ident.empty params body
        in
        simpl
          (Lam_beta_reduce.propagate_beta_reduce_with_map
             ~result_not_nested:ap_result_not_nested meta param_map params body
             args)
      | _ ->
        let fn = simpl l1 in
        let args' = Ext_list.map_sharing args simpl in
        if fn == l1 && args' == args then lam
        else
          Lambda.apply ~result_not_nested:ap_result_not_nested fn args' ap_loc)
    (* Function inlining interact with other optimizations...

       - parameter attributes
       - scope issues
       - code bloat
    *)
    | Lapply
        {ap_func = Lvar v as fn; ap_args = args; ap_loc; ap_result_not_nested}
      -> (
      (* Check info for always inlining *)
      let ap_args = Ext_list.map_sharing args simpl in
      let[@local] normal () =
        let fn' = simpl fn in
        if fn' == fn && ap_args == args then lam
        else
          Lambda.apply ~result_not_nested:ap_result_not_nested fn' ap_args
            ap_loc
      in
      match Hash_ident.find_opt meta.ident_tbl v with
      | Some
          (FunctionId
             {
               lambda =
                 Some
                   ( Lfunction ({params; body; attr = {is_a_functor}} as m),
                     rec_flag );
             })
        when Lambda.lfunction_can_be_inlined m ->
        if List.compare_lengths ap_args params = 0 then
          if
            is_a_functor (* && (Set_ident.mem meta.export_idents v) && false *)
            && not (Lam_analysis.has_raw_code_reading_variables body)
          then
            (* TODO: check l1 if it is exported,
               if so, maybe not since in that case,
               we are going to have two copy?
            *)
            (* Check: recursive applying may result in non-termination *)
            (* Ir_log.dwarn __LOC__ "beta .. %s/%d" v.name v.stamp ; *)
            simpl
              (Lam_beta_reduce.propagate_beta_reduce
                 ~result_not_nested:ap_result_not_nested meta params body
                 ap_args)
          else if Lam_analysis.ok_to_inline_fun_when_app m ap_args then
            let param_map =
              Lam_closure.is_closed_with_map meta.export_idents params body
            in
            let is_export_id = Set_ident.mem v meta.export_idents in
            match (is_export_id, param_map) with
            | false, (_, param_map) | true, (true, param_map) -> (
              match rec_flag with
              | Lam_rec ->
                Lam_beta_reduce.propagate_beta_reduce_with_map
                  ~result_not_nested:ap_result_not_nested meta param_map params
                  body ap_args
              | Lam_self_rec -> normal ()
              | Lam_non_rec ->
                if
                  List.exists (fun lam -> Lam_hit.hit_variable v lam) ap_args
                  (*avoid nontermination, e.g, `g(g)`*)
                then normal ()
                else if
                  !inline_depth >= max_inline_depth
                  && m.attr.inline <> Always_inline
                then normal ()
                else (
                  incr inline_depth;
                  let inlined =
                    simpl
                      (Lam_beta_reduce.propagate_beta_reduce_with_map
                         ~result_not_nested:ap_result_not_nested meta param_map
                         params body ap_args)
                  in
                  decr inline_depth;
                  inlined))
            | _ -> normal ()
          else normal ()
        else normal ()
      | Some _ | None -> normal ())
    | Lapply
        {
          ap_func = Lfunction ({params; body} as lfunction);
          ap_args = args;
          ap_result_not_nested;
        }
      when List.compare_lengths params args = 0
           && Lam_analysis.can_inline_body lfunction ->
      let _, param_map =
        Lam_closure.is_closed_with_map Set_ident.empty params body
      in
      simpl
        (Lam_beta_reduce.propagate_beta_reduce_with_map
           ~result_not_nested:ap_result_not_nested meta param_map params body
           args)
    | Lstringswitch (l, sw, d, loc) -> (
      let known_constant =
        match l with
        | Lvar s -> (
          match Hash_ident.find_opt meta.ident_tbl s with
          | Some (Constant c) -> Some c
          | Some _ | None -> None)
        | _ -> None
      in
      match known_constant with
      | Some c ->
        (* Switch on the constant the scrutinee is bound to. *)
        Lambda.stringswitch ~loc (Lambda.const c)
          (List.map (fun (k, arm, arm_loc) -> (k, simpl arm, arm_loc)) sw)
          (Option.map (fun (arm, arm_loc) -> (simpl arm, arm_loc)) d)
      | None -> Lambda_traverse.shallow_map_sharing simpl lam)
    | Lswitch (Lvar s, sw) -> (
      (* Take the case for the constant the scrutinee is bound to. When no
         case is chosen, keep the variable: a block constant would be built
         again. *)
      match Hash_ident.find_opt meta.ident_tbl s with
      | Some (Constant c) -> (
        match Lambda.switch (Lambda.const c) sw with
        | Lswitch (_, sw') when sw' == sw ->
          Lambda_traverse.shallow_map_sharing simpl lam
        | action -> simpl action)
      | Some _ | None -> Lambda_traverse.shallow_map_sharing simpl lam)
    | _ -> Lambda_traverse.shallow_map_sharing simpl lam
  in
  simpl lam
