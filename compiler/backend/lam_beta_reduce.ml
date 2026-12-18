(* Copyright (C) 2015-2016 Bloomberg Finance L.P.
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

(*
     A naive beta reduce would break the invariants of the optmization.


     The sane but slowest  way:
       when we do a beta reduction, we need rename all variables inlcuding
       let-bound ones

     A conservative one:
       - for internal one
         rename params and let bound variables
       - for external one (seriaized)
         if it's enclosed environment should be good enough
         so far, we only inline enclosed lambdas
     TODO: rename

    Optimizations:
    {[
      (fun x y -> ...     ) 100 3
    ]}
    we can bound [x] to [100] in a single step
*)
let param_table params new_params =
  let tbl = Hash_ident.create (List.length params) in
  List.iter2 (Hash_ident.add tbl) params new_params;
  tbl

(* Whether [body] reads [param] only before it runs code with side effects.
   A read in code that may run later, such as a function or a loop, does not
   count as before. *)
let read_before_effects param (body : Lambda.t) =
  let exception Read_after_effects in
  let effects = ref false in
  let rec walk (lam : Lambda.t) =
    match lam with
    | Lvar v ->
      if !effects && Ident.same v param then raise_notrace Read_after_effects
    | Lconst _ | Lglobal_module _ -> ()
    | Lprim {primitive; args} ->
      (match (Lam_analysis.callee_read primitive, args) with
      | Some (0, Effects), _ ->
        effects := true;
        List.iter walk args
      | Some (1, Effects), receiver :: rest ->
        walk receiver;
        effects := true;
        List.iter walk rest
      | _ -> List.iter walk args);
      if (not !effects) && Lam_analysis.prim_barrier primitive args then
        effects := true
    | Lapply {ap_func; ap_args} ->
      walk ap_func;
      List.iter walk ap_args;
      effects := true
    | Llet (_, _, arg, body) ->
      walk arg;
      walk body
    | Lsequence (a, b) ->
      walk a;
      walk b
    | Lifthenelse (cond, then_, else_, _) ->
      walk cond;
      let before = !effects in
      walk then_;
      let after_then = !effects in
      effects := before;
      walk else_;
      effects := !effects || after_then
    | Lfunction _ | Lletrec _ | Lswitch _ | Lstringswitch _ | Lstaticraise _
    | Lstaticcatch _ | Ltrywith _ | Ltryfinally _ | Lwhile _ | Lfor _
    | Lfor_of _ | Lfor_await_of _ | Lassign _ | Lbreak | Lcontinue ->
      if Lam_hit.hit_variable param lam then raise_notrace Read_after_effects;
      if (not !effects) && not (Lam_analysis.no_side_effects lam) then
        effects := true
  in
  match walk body with
  | () -> true
  | exception Read_after_effects -> false

(* The arguments of a call run left to right, then the body. Putting the
   argument for [param] where [body] reads it instead moves it after the
   arguments to its right and the code of [body] before the read. That changes
   nothing when it reads no state that may change. One that only reads may
   still move when no argument to its right has side effects
   ([effects_after]) and [body] reads it before any. *)
let can_move ~effects_after param body (arg : Lambda.t) =
  Lam_analysis.delay_safe arg
  || Lam_analysis.no_side_effects arg
     && (not effects_after)
     && read_before_effects param body

(* For each argument, whether an argument to its right has side effects *)
let effects_after args =
  snd
    (List.fold_right
       (fun arg (effects, acc) ->
         (effects || not (Lam_analysis.no_side_effects arg), effects :: acc))
       args (false, []))

(* An argument marked [Pnot_nested_option] holds an option whose payload
   cannot be [undefined], so [body] unwraps its parameter with
   [Pval_from_option_not_nest], which reads the value directly, and passes
   it on to other calls marked too. That holds for this call only: the
   argument may be a variable whose own type differs, through [Obj.magic] or
   a coercion. So [body] is rewritten and the argument passed without the
   mark, so that a variable can still be substituted. *)
let unmark_arguments params (body : Lambda.t) (args : Lambda.t list) =
  let marked, args =
    List.fold_right2
      (fun param (arg : Lambda.t) (marked, args) ->
        match arg with
        | Lprim {primitive = Pnot_nested_option; args = [arg]} ->
          (Set_ident.add param marked, arg :: args)
        | _ -> (marked, arg :: args))
      params args (Set_ident.empty, [])
  in
  if Set_ident.is_empty marked then (body, args)
  else
    let rec unwrap (lam : Lambda.t) =
      match lam with
      | Lprim {primitive = Pval_from_option; args = [(Lvar param as var)]; loc}
        when Set_ident.mem param marked ->
        Lambda.prim ~primitive:Pval_from_option_not_nest ~args:[var] loc
      | Lapply {ap_func; ap_args; ap_loc; ap_result_not_nested} ->
        let mark (arg : Lambda.t) =
          match arg with
          | Lvar param when Set_ident.mem param marked ->
            Lambda.prim ~primitive:Pnot_nested_option ~args:[arg] ap_loc
          | _ -> unwrap arg
        in
        let ap_func' = unwrap ap_func in
        let ap_args' = Ext_list.map_sharing ap_args mark in
        if ap_func' == ap_func && ap_args' == ap_args then lam
        else
          Lambda.apply ~result_not_nested:ap_result_not_nested ap_func' ap_args'
            ap_loc
      | _ -> Lambda_traverse.shallow_map_sharing unwrap lam
    in
    (unwrap body, args)

(* [body] is the body of a function inlined at a call whose own type is an
   option whose payload cannot be [undefined] ([ap_result_not_nested]). So a
   [Some(v)] the body returns needs no wrapping, and a call it returns gets
   the same mark, so that it can be inlined the same way. Only the code in
   return position is rewritten: a [Some] bound to a variable first is left
   as it is. The entry points below run this before the arguments are
   substituted, so that only the body's own [Some]s and calls are
   rewritten, not an argument that ends up in return position. *)
let rec mark_result (body : Lambda.t) : Lambda.t =
  match body with
  | Lprim {primitive = Psome; args = [v]; loc} ->
    Lambda.prim ~primitive:Psome_not_nest ~args:[v] loc
  | Lapply {ap_func; ap_args; ap_loc; ap_result_not_nested = false} ->
    (* Every call is built by [Lambda.apply], whose shortcuts depend on the
       function and arguments only, so they leave this one a call *)
    Lambda.apply ~result_not_nested:true ap_func ap_args ap_loc
  | Llet (kind, id, arg, rest) ->
    let rest' = mark_result rest in
    if rest' == rest then body else Lambda.let_ kind id arg rest'
  | Lletrec (bindings, rest) ->
    let rest' = mark_result rest in
    if rest' == rest then body else Lambda.letrec bindings rest'
  | Lsequence (first, rest) ->
    let rest' = mark_result rest in
    if rest' == rest then body else Lambda.seq first rest'
  | Lifthenelse (cond, then_, else_, locs) -> (
    let then' = mark_result then_ and else' = mark_result else_ in
    if then' == then_ && else' == else_ then body
    else
      match locs with
      | No_if_locs -> Lambda.if_ cond then' else'
      | If_locs {if_loc; then_loc; else_loc} ->
        Lambda.if_ ~loc:if_loc ~then_loc ~else_loc cond then' else')
  | Lswitch (arg, sw) ->
    let consts = mark_cases sw.sw_consts in
    let blocks = mark_cases sw.sw_blocks in
    let fail = mark_option sw.sw_failaction in
    if
      consts == sw.sw_consts && blocks == sw.sw_blocks
      && fail == sw.sw_failaction
    then body
    else
      Lambda.switch arg
        {sw with sw_consts = consts; sw_blocks = blocks; sw_failaction = fail}
  | Lstringswitch (arg, cases, default, loc) ->
    let cases' = mark_cases cases in
    let default' = mark_option default in
    if cases' == cases && default' == default then body
    else Lambda.stringswitch ~loc arg cases' default'
  | Lstaticcatch (rest, handler_id, handler, loc) ->
    let rest' = mark_result rest and handler' = mark_result handler in
    if rest' == rest && handler' == handler then body
    else Lambda.staticcatch ~loc rest' handler_id handler'
  | Ltrywith (rest, id, handler) ->
    let rest' = mark_result rest and handler' = mark_result handler in
    if rest' == rest && handler' == handler then body
    else Lambda.try_ rest' id handler'
  | Ltryfinally (rest, finally) ->
    let rest' = mark_result rest in
    if rest' == rest then body else Lambda.try_finally rest' finally
  (* Already marked, or not a result this body builds: a variable is a
     parameter or bound before, a primitive such as an argument mark only
     passes on a value, and a function's body returns from that function *)
  | Lapply {ap_result_not_nested = true}
  | Lprim _ | Lvar _ | Lglobal_module _ | Lconst _ | Lfunction _
  | Lstaticraise _ | Lwhile _ | Lfor _ | Lfor_of _ | Lfor_await_of _ | Lassign _
  | Lbreak | Lcontinue ->
    body

and mark_cases :
    'a.
    ('a * Lambda.t * Lambda.branch_loc) list ->
    ('a * Lambda.t * Lambda.branch_loc) list = function
  | [] -> []
  | ((k, arm, loc) as hd) :: tl as cases ->
    let arm' = mark_result arm in
    let tl' = mark_cases tl in
    if arm' == arm && tl' == tl then cases
    else (if arm' == arm then hd else (k, arm', loc)) :: tl'

and mark_option (lam : (Lambda.t * Lambda.branch_loc) option) =
  match lam with
  | None -> lam
  | Some (l, loc) ->
    let l' = mark_result l in
    if l' == l then lam else Some (l', loc)

(* The body of a function inlined at a call: [result_not_nested] is the
   call's own mark ([ap_result_not_nested]) *)
let inlined_body ~result_not_nested params body args =
  let body = if result_not_nested then mark_result body else body in
  unmark_arguments params body args

let propagate_beta_reduce ~result_not_nested (meta : Lam_stats.t)
    (params : Ident.t list) (body : Lambda.t) (args : Lambda.t list) =
  let body, args = inlined_body ~result_not_nested params body args in
  match Lam_beta_reduce_util.simple_beta_reduce params body args with
  | Some x -> x
  | None ->
    let rest_bindings, rev_new_params =
      List.fold_left2
        (fun (rest_bindings, acc) old_param ((arg : Lambda.t), effects_after) ->
          match arg with
          | Lconst c when not (Lambda.const_has_identity c) ->
            (rest_bindings, arg :: acc)
          | Lvar _ when can_move ~effects_after old_param body arg ->
            (rest_bindings, arg :: acc)
          | _ ->
            let p = Ident.rename old_param in
            ((p, arg) :: rest_bindings, Lambda.var p :: acc))
        ([], []) params
        (List.combine args (effects_after args))
    in
    let new_body =
      Lam_bounded_vars.rewrite
        (param_table (List.rev params) rev_new_params)
        body
    in
    (* [rest_bindings] is in reverse parameter order; folding left makes the
       first parameter's binding outermost, so arguments evaluate in call
       order. *)
    List.fold_left
      (fun l (param, (arg : Lambda.t)) ->
        (match arg with
        | Lprim {primitive = Pmakeblock info; args; _}
          when Lambda.is_immutable_block info ->
          Hash_ident.replace meta.ident_tbl param
            (Lam_util.kind_of_lambda_block args)
        | _ -> ());
        Lam_util.refine_let ~kind:Strict param arg l)
      new_body rest_bindings

let propagate_beta_reduce_with_map ~result_not_nested (meta : Lam_stats.t)
    (map : Lam_var_stats.stats Map_ident.t) params body args =
  let body, args = inlined_body ~result_not_nested params body args in
  match Lam_beta_reduce_util.simple_beta_reduce params body args with
  | Some x -> x
  | None ->
    let rest_bindings, rev_new_params =
      List.fold_left2
        (fun (rest_bindings, acc) old_param ((arg : Lambda.t), effects_after) ->
          let bind () =
            let p = Ident.rename old_param in
            ((p, arg) :: rest_bindings, Lambda.var p :: acc)
          in
          match arg with
          | Lconst c when not (Lambda.const_has_identity c) ->
            (rest_bindings, arg :: acc)
          | Lvar _ ->
            if can_move ~effects_after old_param body arg then
              (rest_bindings, arg :: acc)
            else bind ()
          | Lglobal_module _ -> bind ()
          | _ ->
            if
              Lam_analysis.no_side_effects arg
              && Lam_var_stats.top_and_used_zero_or_one
                   (Map_ident.find old_param map)
              && can_move ~effects_after old_param body arg
            then (rest_bindings, arg :: acc)
            else bind ())
        ([], []) params
        (List.combine args (effects_after args))
    in
    let new_body =
      Lam_bounded_vars.rewrite
        (param_table (List.rev params) rev_new_params)
        body
    in
    (* See above: fold left so arguments evaluate in call order. *)
    List.fold_left
      (fun l (param, (arg : Lambda.t)) ->
        (match arg with
        | Lprim {primitive = Pmakeblock info; args}
          when Lambda.is_immutable_block info ->
          Hash_ident.replace meta.ident_tbl param
            (Lam_util.kind_of_lambda_block args)
        | _ -> ());
        Lam_util.refine_let ~kind:Strict param arg l)
      new_body rest_bindings

let no_names_beta_reduce params body args =
  let body, args = unmark_arguments params body args in
  match Lam_beta_reduce_util.simple_beta_reduce params body args with
  | Some x -> x
  | None ->
    (* Fold right, so that the first parameter's binding is outermost and the
       arguments evaluate in call order *)
    List.fold_right2
      (fun param arg l -> Lam_util.refine_let ~kind:Strict param arg l)
      params args body
