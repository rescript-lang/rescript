(***********************************************************************)
(*                                                                     *)
(*                                OCaml                                *)
(*                                                                     *)
(*            Xavier Leroy, projet Cristal, INRIA Rocquencourt         *)
(*                                                                     *)
(*  Copyright 1996 Institut National de Recherche en Informatique et   *)
(*  en Automatique.  All rights reserved.  This file is distributed    *)
(*  under the terms of the Q Public License version 1.0.               *)
(*                                                                     *)
(***********************************************************************)
(* Adapted for Javascript backend : Hongbo Zhang,  *)

let lets_helper ~assignable (count_var : Ident.t -> Lam_pass_count.used_info)
    lam : Lambda.t =
  let subst : Lambda.t Hash_ident.t = Hash_ident.create 16 in
  let string_table : string Hash_ident.t = Hash_ident.create 16 in
  let used v = (count_var v).times > 0 in
  let rec simplif (lam : Lambda.t) =
    match lam with
    | Lvar v -> (
      match Hash_ident.find_opt subst v with
      | Some lam -> lam
      | None -> lam)
    | Llet ((Strict | Alias | StrictOpt), v, Lvar w, l2)
      when not (Set_ident.mem w assignable) ->
      (* A variable some [Lassign] assigns may change between the binding and
         a read of [v], so [v] keeps its own binding. *)
      Hash_ident.add subst v (simplif (Lambda.var w));
      simplif l2
    | Llet (Alias, v, l1, l2) -> (
      (* For alias, [l1] is pure, we can always inline,
          when captured, we should avoid recomputation
      *)
      match (count_var v, l1) with
      | {times = 0; _}, _ -> simplif l2
      | {times = 1; captured = false}, _
      | {times = 1; captured = true}, Lvar _
      | ( _,
          ( Lconst
              ( Const_int _ | Const_assertfalse | Const_constructor _
              | Const_char _ | Const_float _ | Const_bigint _ | Const_polyvar _
              | Const_js_true | Const_js_false | Const_js_undefined _ )
          (* could be poly-variant [`A] -> [65a]*)
          | Lprim {primitive = Pfield _; args = [Lglobal_module _]} ) )
      (* Note for some constant which is not
         inlined, we can still record it and
         do constant folding independently
      *)
        ->
        Hash_ident.add subst v (simplif l1);
        simplif l2
      (* A captured constant is moved into the closure only when it allocates
         nothing: a block would be a new one on each call. *)
      | {times = 1; captured = true}, Lconst c
        when not (Lambda.const_is_allocating c) ->
        Hash_ident.add subst v (simplif l1);
        simplif l2
      | _, Lconst (Const_string s) ->
        (* only "" added for later inlining *)
        Hash_ident.add string_table v s;
        Lambda.let_ Alias v l1 (simplif l2)
      (* we need move [simplif l2] later, since adding Hash does have side effect *)
      | _ ->
        (* [simplif] records substitutions as it goes, and the body was
           already being simplified before the bound expression here, so keep
           that order explicit. *)
        let l2' = simplif l2 in
        let l1' = simplif l1 in
        if l1' == l1 && l2' == l2 then lam else Lambda.let_ Alias v l1' l2'
        (* for Alias, in most cases [l1] is already simplified *))
    | Llet ((StrictOpt as kind), v, l1, lbody) -> (
      if
        (* can not be inlined since [l1] depend on the store
           {[
             let v = [|1;2;3|]
           ]}
            get [StrictOpt] here,  we can not inline v,
            since the value of [v] can be changed

            GPR #1476
            Note to pass the sanitizer, we do need remove dead code (not just best effort)
            This logic is tied to {!Lam_pass_count.count}
           {[
             if kind = Strict || used v then count bv l1
           ]}
            If the code which should be removed is not removed, it will hold references
            to other variables which is already removed.
        *)
        not (used v)
      then simplif lbody (* GPR #1476 *)
      else
        let l1 = simplif l1 in
        match l1 with
        | Lconst (Const_string s) ->
          Hash_ident.add string_table v s;
          (* we need move [simplif lbody] later, since adding Hash does have side effect *)
          Lambda.let_ Alias v l1 (simplif lbody)
        | _ ->
          Lam_util.refine_let ~original:lam ~assignable ~kind v l1
            (simplif lbody)
        (* TODO: check if it is correct rollback to [StrictOpt]? *))
    | Llet (((Strict | Variable) as kind), v, l1, l2) -> (
      if not (used v) then
        let l1 = simplif l1 in
        let l2 = simplif l2 in
        if Lam_analysis.no_side_effects l1 then l2 else Lambda.seq l1 l2
      else
        let l1 = simplif l1 in

        match (kind, l1) with
        | Strict, Lconst (Const_string s) ->
          Hash_ident.add string_table v s;
          Lambda.let_ Alias v l1 (simplif l2)
        | _ ->
          Lam_util.refine_let ~original:lam ~assignable ~kind v l1 (simplif l2))
    | Lapply
        {
          ap_func = Lfunction ({params; body} as lfunction);
          ap_args = args;
          ap_result_not_nested;
        }
      when List.compare_lengths params args = 0
           && Lambda.lfunction_can_be_inlined lfunction ->
      simplif
        (Lam_beta_reduce.no_names_beta_reduce ~assignable
           ~result_not_nested:ap_result_not_nested params body args)
    | Lprim {primitive = Pstringadd; args = [l; r]; loc} -> (
      let l' = simplif l in
      let r' = simplif r in
      let opt_l =
        match l' with
        | Lconst (Const_string ls) -> Some ls
        | Lvar i -> Hash_ident.find_opt string_table i
        | _ -> None
      in
      match opt_l with
      | None -> Lambda.prim ~primitive:Pstringadd ~args:[l'; r'] loc
      | Some l_s -> (
        let opt_r =
          match r' with
          | Lconst (Const_string rs) -> Some rs
          | Lvar i -> Hash_ident.find_opt string_table i
          | _ -> None
        in
        match opt_r with
        | None -> Lambda.prim ~primitive:Pstringadd ~args:[l'; r'] loc
        | Some r_s -> Lambda.const (Const_string (l_s ^ r_s))))
    | _ -> Lambda_traverse.shallow_map_sharing simplif lam
  in
  simplif lam

(* To transform let-bound references into variables *)
let apply_lets ~assignable occ lambda =
  let count_var v =
    match Hash_ident.find_opt occ v with
    | None -> Lam_pass_count.dummy_info ()
    | Some v -> v
  in
  lets_helper ~assignable count_var lambda

let simplify_lets (lam : Lambda.t) : Lambda.t =
  (* The count and the rewrite reduce immediately applied functions alike.
     See [Lam_pass_remove_alias.simplify_alias] for [assignable]. *)
  let assignable = Lambda_traverse.assigned_variables lam in
  let occ = Lam_pass_count.collect_occurs ~assignable lam in
  apply_lets ~assignable occ lam
