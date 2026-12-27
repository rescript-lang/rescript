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

let no_side_effects = Lambda_effects.no_side_effects

(* The Lambda counterpart of [Lam_compile.delay_safe]: [lam] has no side
   effects and reads nothing that other code can change, so evaluating it
   later gives the same value. Fields of records, which may be mutable,
   arrays and dictionaries can change. A variable can't: only
   [Lam_pass_sroa] makes [Lassign]s (checked by [Lam_check.check]), and the code
   it moves can't reach the variables it assigns (see [Lam_pass_sroa.replace]). *)
let rec delay_safe ?(var = fun _ -> true) (lam : Lambda.t) =
  match lam with
  | Lvar id -> var id
  | Lconst _ | Lfunction _ | Lglobal_module _ -> true
  | Lifthenelse (a, b, c, _) ->
    delay_safe ~var a && delay_safe ~var b && delay_safe ~var c
  | Lprim {primitive; args} -> (
    List.for_all (delay_safe ~var) args
    &&
    match primitive with
    | Pdivint | Pmodint | Pdivbigint | Pmodbigint | Ppowbigint ->
      (* they raise unless an operand is a suitable constant *)
      Lambda_effects.prim_no_side_effects primitive args
    | Pfield
        ( _,
          ( Fld_module _ | Fld_tuple | Fld_poly_var_tag | Fld_poly_var_content
          | Fld_extension | Fld_variant | Fld_cons ) )
    (* values and fresh blocks *)
    | Ptypeof | Psome | Psome_not_nest | Pnot_nested_option | Pmakeblock _
    | Pjs_object_create _ | Pmakearray | Pmakelist | Pmakedict | Ptemplate _
    | Pstringadd | Pstringlength | Pstringcomp _ | Pstringorder | Pstringmin
    | Pstringmax | Psequand | Psequor | Pnot | Pboolcomp _ | Pboolorder
    | Pboolmin | Pboolmax | Pnegint | Paddint | Psubint | Pmulint | Ppowint
    | Pandint | Porint | Pxorint | Pnotint | Plslint | Plsrint | Pasrint
    | Pintcomp _ | Pintorder | Pintmin | Pintmax | Pintoffloat | Pfloatofint
    | Pnegfloat | Pmodfloat | Paddfloat | Psubfloat | Pmulfloat | Pdivfloat
    | Ppowfloat | Pfloatcomp _ | Pfloatorder | Pfloatmin | Pfloatmax
    | Pnegbigint | Paddbigint | Psubbigint | Pmulbigint | Pandbigint | Porbigint
    | Pxorbigint | Pnotbigint | Plslbigint | Pasrbigint | Pbigintcomp _
    | Pbigintorder | Pbigintmin | Pbigintmax | Phash_mixint | Phash_mixstring
    | Phash_finalmix | Pis_null_undefined | Pjscomp _ | Pnull_to_opt
    | Pnull_undefined_to_opt | Pis_null | Pis_not_none | Pval_from_option
    | Pval_from_option_not_nest | Pis_poly_var_block ->
      true
    (* reads of the heap, and primitives with side effects *)
    | Pfield (_, (Fld_record _ | Fld_record_inline _ | Fld_record_extension _))
    | Pdebugger | Psetfield _ | Pduprecord | Precord_rest _ | Pjs_call _
    | Pjsx _ | Pjs_object_get _ | Pjs_object_set _ | Praise | Pobjcomp _
    | Pobjorder | Pobjmin | Pobjmax | Pobjtag | Pobjsize | Parraylength
    | Parrayrefu | Parraysetu | Parrayrefs | Pdict_has | Pawait | Pimport _
    | Pinit_mod | Pupdate_mod | Pcreate_extension _ | Pcaught_to_exn
    | Praw_js_code _ | Pjs_fn_method | Ptagged_template _ | Pdict_spread
    | Parray_spread | Plist_spread ->
      false)
  | Llet _ | Lletrec _ | Lapply _ | Lswitch _ | Lstringswitch _ | Lstaticraise _
  | Lstaticcatch _ | Ltrywith _ | Ltryfinally _ | Lsequence _ | Lwhile _
  | Lfor _ | Lfor_of _ | Lfor_await_of _ | Lassign _ | Lbreak | Lcontinue ->
    false

(* A live record copy can run getters as it enumerates its source. Treat it
   as a barrier to moving other reads without changing dead-copy removal. *)
let prim_barrier primitive args =
  match (primitive : Lambda.primitive) with
  | Precord_rest _ | Pduprecord -> true
  | _ -> not (Lambda_effects.prim_no_side_effects primitive args)

type motion = Anywhere | Reads | Effects

(* Direct imports read module bindings. Other JavaScript lookups may run
   getters before the operands that follow them. *)
let callee_read (primitive : Lambda.primitive) =
  match primitive with
  | Pjs_call
      {ffi = {kind = Decl_val _ | Decl_new _; module_ = Some _; scopes = []}} ->
    Some (0, Reads)
  | Pjs_call {ffi = {kind = Decl_val _ | Decl_new _}} -> Some (0, Effects)
  | Pjs_call {ffi = {kind = Decl_send _}} -> Some (1, Effects)
  | Pjs_call
      {
        ffi =
          {kind = Decl_set _ | Decl_get_index | Decl_set_index; scopes = _ :: _};
      } ->
    Some (1, Effects)
  | _ -> None

let motion lam : motion =
  if delay_safe lam then Anywhere
  else if no_side_effects lam then Reads
  else Effects

let conflict (a : motion) (b : motion) =
  match (a, b) with
  | Anywhere, _ | _, Anywhere | Reads, Reads -> false
  | Effects, (Reads | Effects) | Reads, Effects -> true

(* Size of a lambda that is too big to inline, e.g. one containing a loop *)
let too_big = 1000

exception Limit_reached

(*
   Estimate the size of a lambda for inlining. Callers only compare it with
   small thresholds, so stop counting once [limit] is reached: the result is
   the size if it is below [limit], and [limit] otherwise.
*)
let size_upto ~limit (lam : Lambda.t) =
  assert (limit <= too_big);
  let total = ref 0 in
  let add n =
    total := !total + n;
    if !total >= limit then raise_notrace Limit_reached
  in
  (* Constants count their leaves, and stop at the limit too: a large constant
     list or record should not be walked completely. *)
  let rec constant (c : Lambda.structured_constant) =
    match c with
    | Const_int _ | Const_assertfalse | Const_constructor _ | Const_char _
    | Const_float _ | Const_bigint _ | Const_polyvar _ | Const_js_null
    | Const_js_undefined _ | Const_module_alias | Const_js_true | Const_js_false
    | Const_string _ ->
      add 1
    | Const_some s -> constant s
    | Const_block (_, str) -> List.iter constant str
  in
  let rec size (lam : Lambda.t) =
    match lam with
    | Lvar _ -> add 1
    | Lconst c -> constant c
    | Llet (_, _, l1, l2) ->
      add 1;
      size l1;
      size l2
    | Lletrec _ -> add too_big
    | Lprim
        {
          primitive = Pfield (_, Fld_module _);
          args = [(Lglobal_module _ | Lvar _)];
          _;
        } ->
      add 1
    | Lprim {primitive = Praise | Pis_not_none | Pnot_nested_option; args = [l]}
      ->
      size l
    | Lglobal_module _ -> add 1
    | Lprim {primitive = Praw_js_code _} -> add too_big
    | Lprim {args = ll; _} ->
      add 1;
      List.iter size ll
    (* complicated
           1. inline this function
           2. ...
           exports.Make=
           function(funarg)
       {var $$let=Make(funarg);
         return [0, $$let[5],... $$let[16]]}
    *)
    | Lapply {ap_func; ap_args; _} ->
      size ap_func;
      List.iter size ap_args
    | Lfunction {body} -> size body
    | Lswitch _ -> add too_big
    | Lstringswitch (_, _, _, _) -> add too_big
    | Lstaticraise (_i, ls) ->
      add 1;
      List.iter size ls
    | Lstaticcatch _ -> add too_big
    | Ltrywith _ | Ltryfinally _ -> add too_big
    | Lifthenelse (l1, l2, l3, _) ->
      add 1;
      size l1;
      size l2;
      size l3
    | Lsequence (l1, l2) ->
      size l1;
      size l2
    | Lbreak | Lcontinue -> add 1
    | Lwhile _ -> add too_big
    | Lfor _ -> add too_big
    | Lfor_of _ | Lfor_await_of _ -> add too_big
    | Lassign (_, v) ->
      add 1;
      size v
    (* This is side effectful,  be careful *)
  in
  match size lam with
  | () -> !total
  | exception Limit_reached -> limit

let args_all_const (args : Lambda.t list) =
  List.for_all
    (fun (x : Lambda.t) ->
      match x with
      | Lconst _ -> true
      | _ -> false)
    args

let exit_inline_size = 7

let small_inline_size = 5

(** destruct pattern will work better 
    if it is closed lambda, otherwise
    you can not do full evaluation

    We still should avoid inline too big code, 

    ideally we should also evaluate its size after inlining, 
    since after partial evaluation, it might still be *very big*
*)
let destruct_pattern (body : Lambda.t) params args =
  let rec aux v params args =
    match (params, args) with
    | x :: xs, b :: bs -> if Ident.same x v then Some b else aux v xs bs
    | [], _ -> None
    | _ :: _, [] -> assert false
  in
  match body with
  | Lswitch (Lvar v, switch) -> (
    match aux v params args with
    | Some (Lambda.Lconst _ as lam) ->
      size_upto ~limit:small_inline_size (Lambda.switch lam switch)
      < small_inline_size
    | Some _ | None -> false)
  | Lifthenelse (Lvar v, then_, else_, _) -> (
    (* -FIXME *)
    match aux v params args with
    | Some (Lconst _ as lam) ->
      size_upto ~limit:small_inline_size (Lambda.if_ lam then_ else_)
      < small_inline_size
    | Some _ | None -> false)
  | _ -> false

let raw_declared (lam : Lambda.t) =
  let names = ref Set_string.empty in
  let rec collect (lam : Lambda.t) =
    match lam with
    | Lprim
        {
          primitive =
            Praw_js_code {code_info = Stmt (Js_stmt_unknown {declared})};
        } ->
      names :=
        List.fold_left (fun names n -> Set_string.add n names) !names declared
    | _ -> Lambda_traverse.iter collect lam
  in
  collect lam;
  !names

(* The JavaScript globals that the externals called in [lam] read *)
let external_globals lam =
  let names = ref Set_string.empty in
  let rec collect (lam : Lambda.t) =
    (match lam with
    | Lprim {primitive = Pjs_call {ffi} | Pjsx {jsx_ffi = ffi}} ->
      Option.iter
        (fun name -> names := Set_string.add name !names)
        (External_ffi_types.global_root ffi)
    | _ -> ());
    Lambda_traverse.iter collect lam
  in
  collect lam;
  !names

let find_raw_declared declared lam =
  if Set_string.is_empty declared then None
  else Set_string.choose_opt (Set_string.inter declared (external_globals lam))

let rec has_raw_code_reading_variables (lam : Lambda.t) =
  match lam with
  | Lprim {primitive = Praw_js_code raw} -> Js_raw_info.may_read_variables raw
  | _ -> Lambda_traverse.shallow_exists has_raw_code_reading_variables lam

(* Whether a call of the function can be replaced by its body. This renames or
   removes the parameters and variables of the function, which raw code in the
   body reads by name, so such a function stays a function. *)
let can_inline_body (lfunction : Lambda.lfunction) =
  Lambda.lfunction_can_be_inlined lfunction
  && not (has_raw_code_reading_variables lfunction.body)

(** Hints to inlining *)
let ok_to_inline_fun_when_app (m : Lambda.lfunction) (args : Lambda.t list) =
  match m.attr.inline with
  | Always_inline -> not (has_raw_code_reading_variables m.body)
  | Never_inline -> false
  | Default_inline -> (
    match m with
    | {body; params} ->
      let s = size_upto ~limit:10 body in
      s < small_inline_size
      || destruct_pattern body params args
      || (args_all_const args && s < 10 && no_side_effects body))
