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

(* refine_let normalises let-bindings so we avoid redundant locals while
   preserving the semantics encoded by Lambda's let_kind.  Downstream passes at
   the JS backend interpret the k-tag as the shape of code they are allowed to
   emit:
     Strict     --> emit `const x = e; body`, with `e` evaluated exactly once.
                    Reordering `e` or duplicating it would be incorrect.
     StrictOpt  --> emit either `const x = e; body` (when `x` is used) or drop
                    the declaration entirely (when DCE prunes `x`).  Duplicating
                    `e` remains forbidden.
     Alias      --> emit `const x = e; body` or substitute `e` directly at each
                    use site, removing the binding if convenient.
     Variable   --> emit a thunked shape like `function() { return e; }` or keep
                    the original `let` without forcing; evaluation must stay
                    deferred.

   The function implements this contract through ordered rewrite clauses:
   - (Return)      [let[k] x = e in x]               ⟶ e
   - (Prim)        [let[k] x = e in prim p x]        ⟶ prim p e   (p ≠ makeblock)
   - (Call)        [let[k] x = e in f x]             ⟶ f e        (x not captured in f)
                     both when e may run after what the call evaluates first
   - (Alias)       [let[k] x = e in body]            ⟶ let[Alias] x = e in body
                     when k ∈ {Strict, StrictOpt} and SafeAlias(e)
   - (Strict λ)    [let[Strict] x = fn in body]      ⟶ let[StrictOpt] x = fn in body
   - (Strict Pure) [let[Strict] x = e in body]       ⟶ let[StrictOpt] x = e in body
                     when no_side_effects(e)
   Falling through keeps the original binding.  Only the Alias clause changes
   evaluation strategy downstream, so we keep its predicate intentionally
   syntactic and narrow. *)
(* [original] is the binding this one was taken apart from, if any. When
   nothing is refined it is handed back untouched rather than rebuilt.
   [assignable] are the variables some [Lassign] assigns. *)
let refine_let ?original ~assignable ~kind param (arg : Lambda.t) (l : Lambda.t)
    : Lambda.t =
  (* A JSX element whose only argument is its tag keeps the tag bound: a
     function bound by [let] gets the binding's name, which React shows *)
  let keeps_binding = function
    | Lambda.Pmakeblock _ | Pjsx _ -> true
    | _ -> false
  in
  (* JavaScript evaluates the callee of a call before the arguments, so
     [f(e)] runs [e] after [f], while the binding ran it before. This is
     [Lam_analysis.conflict] with one walk of [arg], or none: what is safe to
     delay has no side effects. *)
  let may_follow (callee : Lam_analysis.motion) =
    match callee with
    | Anywhere -> true
    | Reads -> Lam_analysis.no_side_effects arg
    | Effects -> Lam_analysis.delay_safe ~assignable arg
  in
  (* SafeAlias is the predicate that justifies the (Alias) rewrite
       let[k] x = e in body  -->  let[Alias] x = e in body
     for strict bindings.  Turning a binding into [Alias] authorises JS codegen
     to inline [e] at every use site or drop `const x = e` entirely, so every
     clause below must ensure that duplicate evaluation of [e] is equivalent to
     the single eager evaluation promised by [Strict]/[StrictOpt]. *)
  let rec is_safe_to_alias (lam : Lambda.t) =
    match lam with
    | Lvar v ->
      (* var --> emitting multiple reads is identical to the original eager
           evaluation, so codegen may inline them freely, unless an [Lassign]
           may change the variable between the binding and a read. *)
      not (Set_ident.mem v assignable)
    | Lconst _ ->
      (* const --> emitting multiple `const` reads is identical to the
           original eager evaluation, so codegen may inline them freely. *)
      true
    | Lprim {primitive = Ptemplate [_]; args = []; _} ->
      (* A template without interpolations is a JavaScript literal. Repeating
         it preserves both its runtime value and its source spelling. *)
      true
    | Lprim {primitive = Pfield (_, Fld_module _); args = [Lglobal_module _]; _}
      ->
      (* field read --> access hits an immutable module block; inlining emits
           the same read the eager binding would have performed once. *)
      true
    | Lprim {primitive = Pfield (_, Fld_module _); args = [Lvar v]; _} ->
      (* The same, unless an [Lassign] may make [v] another module. *)
      not (Set_ident.mem v assignable)
    | Lprim {primitive = Psome_not_nest; args = [inner]; _} ->
      (* some_not_nest(inner) --> expands to two explicit rewrites:
             let[k] x = inner  --> let[Alias] x = inner
             let[Alias] x = inner --> let[Alias] x = Some(inner)
           The recursive call discharges the first arrow; the constructor wrap is
           allocation-free in JS, so the second arrow preserves the single eager
           evaluation promised by Strict/StrictOpt. *)
      is_safe_to_alias inner
    | _ -> false
  in
  match ((kind : Lambda.let_kind), arg, l) with
  | _, _, Lvar w when Ident.same w param ->
    (* If the body immediately returns the binding (e.g. `{ let x = value; x }`),
         we skip creating `x` and keep `value`. There is no `rec`, so `value`
         cannot refer back to `x`, and we avoid generating a redundant local. *)
    arg
  | _, _, Lprim {primitive; args = [Lvar w]; loc; _}
    when Ident.same w param
         && (not (keeps_binding primitive))
         && ((not (Lam_analysis.reads_callee primitive)) || may_follow Reads) ->
    (* When we immediately feed the binding into a primitive, like
         `{ let x = value; Array.length(x) }`, we inline the primitive call
         with `value`. Only the call of an external function does something
         before its argument, which is to read the function, so evaluation
         order and side effects stay the same. *)
    Lambda.prim ~primitive ~args:[arg] loc
  | ( _,
      _,
      Lapply {ap_func = fn; ap_args = [Lvar w]; ap_loc; ap_result_not_nested} )
    when Ident.same w param
         && (not (Lam_hit.hit_variable param fn))
         && may_follow (Lam_analysis.motion ~assignable fn) ->
    (* For a function call such as `{ let x = value; someFn(x) }`, we can
         rewrite to `someFn(value)` as long as the callee does not capture `x`
         and `value` may run after it: not `{ let x = c.n; next()(x) }`, where
         `next()` may assign `c.n`. *)
    Lambda.apply ~result_not_nested:ap_result_not_nested fn [arg] ap_loc
  | (Strict | StrictOpt), arg, _ when is_safe_to_alias arg ->
    (* `Strict` and `StrictOpt` bindings both evaluate the RHS immediately
         (with `StrictOpt` allowing later elimination if unused). When that RHS
         is pure — `{ let x = Some(value); ... }`, `{ let x = 3; ... }`, or a module
         field read — we mark it as an alias so downstream passes can inline the
         original expression and drop the temporary. *)
    Lambda.let_ Alias param arg l
  | Strict, Lfunction _, _ ->
    (* If we eagerly evaluate a function binding such as
         `{ let makeGreeting = () => "hi"; ... }`, we end up allocating the
         closure immediately. Downgrading `Strict` to `StrictOpt` preserves the
         original laziness while still letting later passes inline when safe. *)
    Lambda.let_ StrictOpt param arg l
  | Strict, _, _ when Lam_analysis.no_side_effects arg ->
    (* A strict binding whose expression has no side effects — think
         `{ let x = computePure(); use(x); }` — can be relaxed to `StrictOpt`.
         This keeps the original semantics yet allows downstream passes to skip
         evaluating `x` when it turns out to be unused. *)
    Lambda.let_ StrictOpt param arg l
  | kind, _, _ -> (
    match original with
    | Some (Lambda.Llet (kind', param', arg', l') as o)
      when kind' = kind && Ident.same param' param && arg' == arg && l' == l ->
      o
    | _ -> Lambda.let_ kind param arg l)

let alias_ident_or_global (meta : Lam_stats.t) (k : Ident.t) (v : Ident.t)
    (v_kind : Lam_id_kind.t) =
  (* treat rec as Strict, k is assigned to v 
     {[ let k = v ]}
  *)
  match v_kind with
  | NA -> (
    match Hash_ident.find_opt meta.ident_tbl v with
    | None -> ()
    | Some ident_info -> Hash_ident.replace meta.ident_tbl k ident_info)
  | ident_info -> Hash_ident.replace meta.ident_tbl k ident_info

(* share -- it is safe to share most properties,
    for arity, we might be careful, only [Alias] can share,
    since two values have same type, can have different arities
    TODO: check with reference pass, it might break 
    since it will create new identifier, we can avoid such issue??

    actually arity is a dynamic property, for a reference, it can 
    be changed across 
    we should treat
    reference specially. or maybe we should track any 
    mutable reference
*)

(* How we destruct the immutable block 
   depend on the block name itself, 
   good hints to do aggressive destructing
   1. the variable is not exported
      like [matched] -- these are blocks constructed temporary
   2. how the variable is used 
      if it is guarateed to be 
   - non export 
   - and non escaped (there is no place it is used as a whole)
      then we can always destruct it 
      if some fields are used in multiple places, we can create 
      a temporary field 

   3. It would be nice that when the block is mutable, its 
       mutable fields are explicit, since wen can not inline an mutable block access
*)

let element_of_lambda (lam : Lambda.t) : Lam_id_kind.element =
  match lam with
  | Lvar _ | Lconst _
  | Lprim
      {
        primitive = Pfield (_, Fld_module _);
        args = [(Lglobal_module _ | Lvar _)];
        _;
      } ->
    SimpleForm lam
  (* | Lfunction _  *)
  | _ -> NA

let kind_of_lambda_block (xs : Lambda.t list) : Lam_id_kind.t =
  ImmutableBlock (Ext_list.map_to_array xs (fun x -> element_of_lambda x))

let field_flatten_get lam v i info (tbl : Lam_id_kind.t Hash_ident.t) : Lambda.t
    =
  match Hash_ident.find_opt tbl v with
  | Some (Module g) ->
    Lambda.prim
      ~primitive:(Pfield (i, info))
      ~args:[Lambda.global_module g]
      Location.none
  | Some (ImmutableBlock arr) -> (
    match arr.(i) with
    | NA -> lam ()
    | SimpleForm l -> l
    | exception _ -> lam ())
  | Some (Constant (Const_block (Blk_record {fields}, ls))) -> (
    match info with
    | Fld_record {name} -> (
      let found = ref None in
      for i = 0 to Array.length fields - 1 do
        if fst fields.(i) = name then found := Ext_list.nth_opt ls i
      done;
      match !found with
      | Some c when not (Lambda.const_is_allocating c) -> Lambda.const c
      | _ -> lam ())
    | _ -> lam ())
  | Some (Constant (Const_block (_, ls))) -> (
    match Ext_list.nth_opt ls i with
    | None -> lam ()
    | Some x when not (Lambda.const_is_allocating x) -> Lambda.const x
    | Some _ -> lam ())
  | Some _ | None -> lam ()

let not_function (lam : Lambda.t) =
  match lam with
  | Lfunction _ -> false
  | _ -> true
(* 
let is_var (lam : Lambda.t) id =   
  match lam with 
  | Lvar id0 -> Ident.same id0 id 
  | _ -> false *)

(* TODO: we need create 
   1. a smart [let] combinator, reusable beta-reduction 
   2. [lapply fn args info] 
   here [fn] should get the last tail
   for example 
   {[
     lapply (let a = 3 in let b = 4 in fun x y -> x + y) 2 3 
   ]}   
*)
