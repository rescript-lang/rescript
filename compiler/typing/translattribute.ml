(**************************************************************************)
(*                                                                        *)
(*                                 OCaml                                  *)
(*                                                                        *)
(*                      Pierre Chambart, OCamlPro                         *)
(*                                                                        *)
(*   Copyright 2015 Institut National de Recherche en Informatique et     *)
(*     en Automatique.                                                    *)
(*                                                                        *)
(*   All rights reserved.  This file is distributed under the terms of    *)
(*   the GNU Lesser General Public License version 2.1, with the          *)
(*   special exception on linking described in the file LICENSE.          *)
(*                                                                        *)
(**************************************************************************)

type t = Parsetree.attribute

let is_inline_attribute (attr : t) =
  match attr with
  | {txt = "inline"}, _ -> true
  | _ -> false

let find_attribute p (attributes : t list) =
  match List.filter p attributes with
  | [] -> None
  | [attr] -> Some attr
  | _ :: ({txt; loc}, _) :: _ ->
    Loc_report.prerr_warning loc (Warnings.Duplicated_attribute txt);
    None

let parse_inline_attribute (attr : t option) : Lambda.inline_attribute =
  match attr with
  | None -> Default_inline
  | Some ({txt; loc}, payload) -> (
    let open Parsetree in
    (* the 'inline' attribute can be used as
       [@inline], [@inline never] or [@inline always].
       [@inline] is equivalent to [@inline always] *)
    let warning txt =
      Warnings.Attribute_payload
        (txt, "It must be either empty, 'always' or 'never'")
    in
    match payload with
    | PStr [] -> Always_inline
    | PStr [{pstr_desc = Pstr_eval (expression, [])}] -> (
      match (Ast_payload.unwrap_braces expression).pexp_desc with
      | Pexp_ident {txt = Longident.Lident "never"} -> Never_inline
      | Pexp_ident {txt = Longident.Lident "always"} -> Always_inline
      | _ ->
        Loc_report.prerr_warning loc (warning txt);
        Default_inline)
    | _ ->
      Loc_report.prerr_warning loc (warning txt);
      Default_inline)

let get_inline_attribute l =
  parse_inline_attribute (find_attribute is_inline_attribute l)

let add_inline_attribute (expr : Lambda.t) loc attributes =
  match (expr, get_inline_attribute attributes) with
  | expr, Default_inline -> expr
  | Lfunction ({attr} as funct), inline ->
    (match attr.inline with
    | Default_inline -> ()
    | Always_inline | Never_inline ->
      Loc_report.prerr_warning loc (Warnings.Duplicated_attribute "inline"));
    let attr = {attr with inline} in
    Lambda.function_ ~loc:funct.loc ~attr ~params:funct.params ~body:funct.body
  | expr, Always_inline ->
    Loc_report.prerr_warning loc (Warnings.Misplaced_attribute "inline");
    expr
  | expr, Never_inline ->
    Loc_report.prerr_warning loc (Warnings.Misplaced_attribute "inline");
    expr

let check_attribute (e : Typedtree.expression) (({txt; loc}, _) : t) =
  match txt with
  | "inline" -> (
    match e.exp_desc with
    | Texp_function _ -> ()
    | _ -> Loc_report.prerr_warning loc (Warnings.Misplaced_attribute txt))
  | "tailcall" -> (
    match e.exp_desc with
    | Texp_apply _ -> ()
    | _ -> Loc_report.prerr_warning loc (Warnings.Misplaced_attribute txt))
  | "inlined" ->
    (* Call-site inlining hints are not supported *)
    Loc_report.prerr_warning loc (Warnings.Misplaced_attribute txt)
  | _ -> ()

let record_tailcall (e : Typedtree.expression) =
  match e.exp_desc with
  | Texp_apply _ -> (
    let is_tailcall_attribute (({txt; _}, _) : t) = txt = "tailcall" in
    match find_attribute is_tailcall_attribute e.exp_attributes with
    | Some ({loc; _}, PStr []) ->
      Tailcall_check.record ~call_loc:e.exp_loc ~attribute_loc:loc
    | Some ({loc; _}, _) ->
      Loc_report.prerr_warning loc
        (Warnings.Attribute_payload ("tailcall", "It must be empty."))
    | None -> ())
  | _ -> ()

let check_attribute_on_module (e : Typedtree.module_expr) (({txt; loc}, _) : t)
    =
  match txt with
  | "inline" -> (
    match e.mod_desc with
    | Tmod_functor _ -> ()
    | _ -> Loc_report.prerr_warning loc (Warnings.Misplaced_attribute txt))
  | "inlined" ->
    (* Call-site inlining hints are not supported *)
    Loc_report.prerr_warning loc (Warnings.Misplaced_attribute txt)
  | _ -> ()
