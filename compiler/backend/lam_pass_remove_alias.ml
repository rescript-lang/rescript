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
    (* [let id = Some(v) in body]: record [id] as [Some(v)] for the unwrap
       case below. [collect_info] made a record before this pass, but with
       the old [v]; simplifying [v] may make it a constant or a variable
       (e.g. [f()] inlined to [41]). So the record is made here, after [v]
       and before [body], also for a [Some] argument bound to the parameter
       of a call inlined here. [kind] is never [Variable]: only
       [Lam_pass_sroa], which runs later, makes those. *)
    | Llet
        ( kind,
          id,
          Lprim
            {primitive = (Psome | Psome_not_nest) as primitive; args = [v]; loc},
          body ) ->
      let v' = simpl v in
      Hash_ident.replace meta.ident_tbl id
        (Normal_optional {payload = v'; not_nested = primitive = Psome_not_nest});
      let body' = simpl body in
      if v' == v && body' == body then lam
      else Lambda.let_ kind id (Lambda.prim ~primitive ~args:[v'] loc) body'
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
