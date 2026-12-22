(* Copyright (C) 2015-2016 Bloomberg Finance L.P.
 * Copyright (C) 2017 -  Hongbo Zhang, Authors of ReScript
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

let local_external_apply loc ~(pval_prim : string)
    ~(pval_type : Parsetree.core_type) (args : Parsetree.expression list) :
    Parsetree.expression_desc =
  let local_module_name = "J" and local_fun_name = "unsafe_expr" in
  Pexp_letmodule
    ( {txt = local_module_name; loc},
      Ast_helper.Mod.structure ~loc
        [
          Ast_helper.Str.primitive ~loc
            {
              pval_name = {txt = local_fun_name; loc};
              pval_type;
              pval_loc = loc;
              pval_prim = Some pval_prim;
              pval_jsx_component = None;
              pval_attributes = [];
            };
        ],
      Ast_helper.Exp.apply ~loc
        (Ast_helper.Exp.ident ~loc
           {txt = Ldot (Lident local_module_name, local_fun_name); loc})
        (List.map (fun x -> (Asttypes.Nolabel, x)) args) )

(* An inlined int constant is emitted as a 32-bit JS integer, so a literal
   outside that range cannot be inlined. *)
let inline_int_of_literal ~loc s =
  match Int32.of_string_opt s with
  | Some i -> i
  | None ->
    Loc_report.raise_errorf ~loc
      "This @inline integer constant is outside the int range (-2147483648 to \
       2147483647)."

let inline_const_of_expression (expression : Parsetree.expression) :
    External_ffi_types.inline_const option =
  match (Ast_payload.unwrap_braces expression).pexp_desc with
  | Pexp_constant (Pconst_string _)
  | Pexp_template {source_segments = [_]; values = []} -> (
    match Ast_payload.semantic_string_of_expression expression with
    | Some semantic -> Some (Const_string semantic)
    | None -> assert false)
  | Pexp_constant (Pconst_integer (s, None)) ->
    Some (Const_int (inline_int_of_literal ~loc:expression.pexp_loc s))
  | Pexp_constant (Pconst_integer (s, Some 'n')) ->
    let positive, digits = Bigint_utils.parse_bigint s in
    Some (Const_bigint {positive; digits})
  | Pexp_constant (Pconst_float (s, None)) -> Some (Const_float s)
  | Pexp_construct ({txt = Lident (("true" | "false") as txt)}, {txt = []}) ->
    Some (Const_bool (txt = "true"))
  | _ -> None

(* Whether two constants are the same value, whatever their spelling:
   [1.0] and [1.00], or [0x10n] and [16n]. *)
let same_inline_const (a : External_ffi_types.inline_const)
    (b : External_ffi_types.inline_const) =
  match (a, b) with
  | Const_float a, Const_float b -> float_of_string a = float_of_string b
  | Const_bigint a, Const_bigint b ->
    Bigint_utils.compare (a.positive, a.digits) (b.positive, b.digits) = 0
  | _ -> a = b

(* A signature's [@inline(constant)] declaration *)
let inline_const_of_attributes (attributes : Parsetree.attributes) =
  match Ast_attributes.has_inline_payload attributes with
  | Some ((_, PStr [{pstr_desc = Pstr_eval (expression, _)}]) as attr) -> (
    match inline_const_of_expression expression with
    | Some const -> Some (attr, const)
    | None -> None)
  | Some _ | None -> None

(* In a structure, [@inline] and [@inline(always)] make a constant, as they
   make a function always inlined, and so does a constant payload, which
   repeats the value as a signature writes it: [@inline("x") let x = "x"].
   Any other payload, [never] included, leaves an ordinary value, which
   Translattribute then reports as for a function. *)
let constant_payload ((_, payload) : Parsetree.attribute) =
  match payload with
  | PStr [] -> true
  | PStr [{pstr_desc = Pstr_eval (expression, [])}] -> (
    match (Ast_payload.unwrap_braces expression).pexp_desc with
    | Pexp_ident {txt = Lident "always"} -> true
    | _ -> Option.is_some (inline_const_of_expression expression))
  | _ -> false

(* The shape of a structure's [@inline let x = e] or [@inline let x: t = e],
   with its name, annotation and [@inline] attribute. [e] still has to be a
   constant. A recursive binding, a pattern, or a [type a.] or ['a.]
   annotation makes an ordinary [let]. *)
let inline_binding (rec_flag : Asttypes.rec_flag)
    (bindings : Parsetree.value_binding list) =
  match (rec_flag, bindings) with
  | Nonrecursive, [({pvb_pat; pvb_constraint = None; pvb_attributes} as vb)]
    -> (
    let shape =
      match pvb_pat.ppat_desc with
      | Ppat_var name -> Some (name, None)
      | Ppat_constraint ({ppat_desc = Ppat_var _}, {ptyp_desc = Ptyp_poly _}) ->
        None
      | Ppat_constraint ({ppat_desc = Ppat_var name}, annotation) ->
        Some (name, Some annotation)
      | _ -> None
    in
    match (shape, Ast_attributes.has_inline_payload pvb_attributes) with
    | Some (name, annotation), Some attr when constant_payload attr ->
      Some (vb, name, annotation, attr)
    | _ -> None)
  | _ -> None

let inline_const_literal rec_flag bindings =
  match inline_binding rec_flag bindings with
  | Some ({pvb_expr}, _, _, _) -> Some pvb_expr
  | None -> None

(* The declaration of a structure's [@inline] constant, typed as its
   annotation, or else as its literal. *)
let inline_const_of_binding rec_flag bindings =
  match inline_binding rec_flag bindings with
  | None -> None
  | Some ({pvb_expr; pvb_attributes; pvb_loc}, pval_name, annotation, attr) -> (
    match inline_const_of_expression pvb_expr with
    | None -> None
    | Some const ->
      (match attr with
      | {loc}, PStr [{pstr_desc = Pstr_eval (payload, [])}] -> (
        match inline_const_of_expression payload with
        | Some payload_const when not (same_inline_const payload_const const) ->
          Loc_report.prerr_warning loc
            (Warnings.Attribute_payload
               ("inline", "It differs from the value, which is used instead"))
        | Some _ | None -> ())
      | _ -> ());
      let pval_type =
        match (annotation, const) with
        | Some annotation, _ -> annotation
        | None, Const_string _ -> Ast_literal.type_string ()
        | None, Const_int _ -> Ast_literal.type_int ()
        | None, Const_float _ -> Ast_literal.type_float
        | None, Const_bool _ -> Ast_literal.type_bool ()
        | None, Const_bigint _ -> Ast_literal.type_bigint
      in
      Some
        ( {
            Parsetree.pval_name;
            pval_type;
            pval_prim = None;
            pval_attributes = pvb_attributes;
            pval_jsx_component = None;
            pval_loc = pvb_loc;
          },
          (attr, const) ))
