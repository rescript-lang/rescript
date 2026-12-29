(**************************************************************************)
(*                                                                        *)
(*                                 OCaml                                  *)
(*                                                                        *)
(*                         Alain Frisch, LexiFi                           *)
(*                                                                        *)
(*   Copyright 2012 Institut National de Recherche en Informatique et     *)
(*     en Automatique.                                                    *)
(*                                                                        *)
(*   All rights reserved.  This file is distributed under the terms of    *)
(*   the GNU Lesser General Public License version 2.1, with the          *)
(*   special exception on linking described in the file LICENSE.          *)
(*                                                                        *)
(**************************************************************************)

(* A generic Parsetree mapping class *)

(*
[@@@warning "+9"]
  (* Ensure that record patterns don't miss any field. *)
*)

open Parsetree
open Ast_helper0
open Location
module Pt = Parsetree0

let jsx_prop_loc_attr = "res.jsxPropLoc"
let jsx_spread_loc_attr = "res.jsxSpreadLoc"

let wrap_with_loc_attr attr_name loc (expr : Pt.expression) =
  let attr : Pt.attribute = (Location.mkloc attr_name loc, Pt.PStr []) in
  {expr with pexp_attributes = attr :: expr.pexp_attributes}

type mapper = {
  attribute: mapper -> attribute -> Pt.attribute;
  attributes: mapper -> attribute list -> Pt.attribute list;
  case: mapper -> case -> Pt.case;
  cases: mapper -> case list -> Pt.case list;
  constructor_declaration:
    mapper -> constructor_declaration -> Pt.constructor_declaration;
  expr: mapper -> expression -> Pt.expression;
  extension: mapper -> extension -> Pt.extension;
  extension_constructor:
    mapper -> extension_constructor -> Pt.extension_constructor;
  include_declaration: mapper -> include_declaration -> Pt.include_declaration;
  include_description: mapper -> include_description -> Pt.include_description;
  label_declaration: mapper -> label_declaration -> Pt.label_declaration;
  location: mapper -> Location.t -> Location.t;
  module_binding: mapper -> module_binding -> Pt.module_binding;
  module_declaration: mapper -> module_declaration -> Pt.module_declaration;
  module_expr: mapper -> module_expr -> Pt.module_expr;
  module_type: mapper -> module_type -> Pt.module_type;
  module_type_declaration:
    mapper -> module_type_declaration -> Pt.module_type_declaration;
  open_description: mapper -> open_description -> Pt.open_description;
  pat: mapper -> pattern -> Pt.pattern;
  payload: mapper -> payload -> Pt.payload;
  signature: mapper -> signature -> Pt.signature;
  signature_item: mapper -> signature_item -> Pt.signature_item;
  structure: mapper -> structure -> Pt.structure;
  structure_item: mapper -> structure_item -> Pt.structure_item;
  typ: mapper -> core_type -> Pt.core_type;
  type_declaration: mapper -> type_declaration -> Pt.type_declaration;
  type_extension: mapper -> type_extension -> Pt.type_extension;
  type_kind: mapper -> type_kind -> Pt.type_kind;
  value_binding: mapper -> value_binding -> Pt.value_binding;
  value_description: mapper -> value_description -> Pt.value_description;
  with_constraint: mapper -> with_constraint -> Pt.with_constraint;
}

let map_fst f (x, y) = (f x, y)
let map_tuple f1 f2 (x, y) = (f1 x, f2 y)
let map_tuple3 f1 f2 f3 (x, y, z) = (f1 x, f2 y, f3 z)
let map_opt f = function
  | None -> None
  | Some x -> Some (f x)
let map_constant = function
  | Pconst_integer (s, suffix) -> Pt.Pconst_integer (s, suffix)
  | Pconst_char {semantic} -> Pconst_char semantic
  | Pconst_string payload ->
    Pconst_string (String_literal.string_source payload, Some "js")
  | Pconst_float (s, suffix) -> Pconst_float (s, suffix)

let template_attr = (Location.mknoloc "res.template", Pt.PStr [])

(* v0 spells raw JavaScript as the extension it is written as, with the source
   in a ["js"]-delimited string. *)
let raw_extension sub ~name ~name_loc (source : Parsetree.raw_source) :
    Pt.extension =
  let constant ~attrs ({txt; loc} : string Location.loc) =
    Ast_helper0.Exp.constant ~loc:(sub.location sub loc) ~attrs
      (Pt.Pconst_string (txt, Some "js"))
  in
  let expression =
    match source with
    | Raw_string source -> constant ~attrs:[] source
    | Raw_template source -> constant ~attrs:[template_attr] source
  in
  ( {txt = name; loc = sub.location sub name_loc},
    Pt.PStr
      [
        Ast_helper0.Str.eval
          ~loc:(sub.location sub (Ast_raw.payload_loc source))
          expression;
      ] )

let add_template_attr attrs =
  if List.exists (fun ({txt}, _) -> txt = "res.template") attrs then attrs
  else template_attr :: attrs

let for_of_attr_name = "_res.for_of"
let for_await_of_attr_name = "_res.for_await_of"
let finally_attr_name = "_res.finally"
let ppx_context_string_attr_name = "_res.ppx_context_string"

let has_ppx_context_string_attr attrs =
  List.exists (fun ({txt}, _) -> txt = ppx_context_string_attr_name) attrs

let remove_ppx_context_string_attr attrs =
  List.filter
    (fun ({Location.txt}, _) -> txt <> ppx_context_string_attr_name)
    attrs

let map_loc sub {loc; txt} = {loc = sub.location sub loc; txt}

(* v0 has the source of the name of an object field or a polymorphic variant,
   between the quotes *)
let quoted_name_loc sub {loc; txt} =
  map_loc sub {loc; txt = String_literal.string_source txt}

(* v0 has no array or list literals with spreads, [Pexp_spread]: they're the
   calls of [Primitive_array.spread] and [Primitive_list.spread] they used to be
   parsed into, whose [spread] carries the [res.spread] marker. The argument is
   an array of the [Ast_spread.parts]; [Ast_mapper_from0] decodes the parts
   with ghost locations back into the items. *)
let spread_marker = "res.spread"

let spread_call ~loc ~attrs kind elements =
  Ast_helper.Exp.apply ~loc ~attrs
    (Ast_helper.Exp.ident ~loc
       ~attrs:[(Location.mknoloc spread_marker, PStr [])]
       (Location.mkloc
          (Longident.Ldot
             (Longident.Lident (Ast_spread.module_name kind), "spread"))
          loc))
    [
      ( Asttypes.Nolabel,
        Ast_helper.Exp.array ~loc (Ast_spread.parts kind elements) );
    ]

(* v0 has no array access: it's the call it used to be parsed into. The marker
   on [Array.get] or [Array.set] tells it from a call written by hand, which
   [Ast_mapper_from0] leaves as it is. *)
let array_access_marker = "res.arrayAccess"

(* Internal Parsetree0 bridge metadata; public res.* attributes pass through. *)

(* Marks the v0 function [__x => f(__x, y)] that stands for [f(_, y)]. A
   function written by hand has no marker and stays a function. *)
let placeholder_apply_marker = "_res.placeholder_apply"
let record_rest_attr_name = "_res.record_rest"
let constructor_args_attr_name = "_res.constructor_args"

let add_constructor_args_attr attrs =
  (Location.mknoloc constructor_args_attr_name, Pt.PStr []) :: attrs

(* See the constructor argument bridge contract at Ast_mapper_from0.decode_args. *)
let encode_args ~map ~tuple ~attrs ~mark_args args =
  match List.map map args with
  | [] -> (None, attrs)
  | [arg] -> (Some arg, attrs)
  | args ->
    let attrs = if mark_args then add_constructor_args_attr attrs else attrs in
    (Some (tuple args), attrs)

let add_record_rest_attr ~rest attrs =
  (Location.mknoloc record_rest_attr_name, Pt.PPat (rest, None)) :: attrs

let record_rest_to_pattern sub (rest : record_pat_rest) =
  let loc = sub.location sub rest.rest_loc in
  let name = map_loc sub rest.rest_name in
  let pat = Ast_helper0.Pat.var ~loc name in
  match rest.rest_type with
  | None -> pat
  | Some typ -> Ast_helper0.Pat.constraint_ ~loc pat (sub.typ sub typ)

module T = struct
  (* Type expressions for the core language *)

  let row_field sub = function
    | Rtag (l, attrs, b, groups) ->
      let map_group {loc; txt = args} =
        let loc = sub.location sub loc in
        match List.map (sub.typ sub) args with
        | [arg] -> arg
        | args ->
          let typ = Ast_helper0.Typ.tuple ~loc args in
          {
            typ with
            ptyp_attributes = add_constructor_args_attr typ.ptyp_attributes;
          }
      in
      Pt.Rtag
        ( quoted_name_loc sub l,
          sub.attributes sub attrs,
          b,
          List.map map_group groups )
    | Rinherit t -> Rinherit (sub.typ sub t)

  let object_field sub = function
    | Otag (l, attrs, t) ->
      Pt.Otag (quoted_name_loc sub l, sub.attributes sub attrs, sub.typ sub t)
    | Oinherit t -> Oinherit (sub.typ sub t)

  let map sub {ptyp_desc = desc; ptyp_loc = loc; ptyp_attributes = attrs} =
    let open Typ in
    let loc = sub.location sub loc in
    let attrs = sub.attributes sub attrs in
    match desc with
    | Ptyp_any -> any ~loc ~attrs ()
    | Ptyp_var s -> var ~loc ~attrs s
    | Ptyp_arrow {params; ret} ->
      (* Re-curry the n-ary arrow into the v0 chain of unary arrows, and wrap
         the head in function$(_, [#Has_arityN]).

         v0 arrows have a single attribute slot for what the current parsetree
         splits into node attributes and argument attributes. Keep the split
         recoverable: when node attributes are present, separate the two lists
         with an internal marker that [Ast_mapper_from0] strips again. Without
         node attributes (the common case) the encoding is unchanged. *)
      let arity = List.length params in
      let rec build (params : Parsetree.arg list) =
        match params with
        | [] -> sub.typ sub ret
        | (arg : Parsetree.arg) :: rest ->
          let arg_lbl, arg_attrs, arg_typ0 =
            match arg with
            | Parg_type {attrs; lbl; typ} -> (lbl, attrs, sub.typ sub typ)
            | Parg_fixed {attrs; lbl; value; loc} ->
              (* v0 spells a fixed argument [_ [@as value]], with [json] as a
                 [json]-delimited string, as before [json] was an ordinary
                 tagged template. [@as] and [_] get their own locations, from
                 which [Ast_fixed_arg] restores the argument's. *)
              let as_loc = Ast_fixed_arg.as_name_loc loc in
              let as_attr =
                match value.txt with
                | Pfixed_json source ->
                  ( {txt = "as"; loc = sub.location sub as_loc},
                    Pt.PStr
                      [
                        Ast_helper0.Str.eval
                          ~loc:(sub.location sub value.loc)
                          (Ast_helper0.Exp.constant
                             ~loc:(sub.location sub source.loc)
                             (Pt.Pconst_string (source.txt, Some "json")));
                      ] )
                | Pfixed_int _ | Pfixed_string _ | Pfixed_template _ ->
                  sub.attribute sub
                    (Ast_fixed_arg.to_attribute ~loc:as_loc value)
              in
              ( lbl,
                attrs,
                Ast_helper0.Typ.any
                  ~loc:(sub.location sub (Ast_fixed_arg.underscore_loc loc))
                  ~attrs:[as_attr] () )
          in
          let lbl = Asttypes.to_noloc arg_lbl in
          let arg_attrs = sub.attributes sub arg_attrs in
          let is_head = List.length rest = arity - 1 in
          let merged_attrs =
            if is_head && attrs <> [] then
              attrs
              @ ( {txt = "_res.arrow_node_attrs"; loc = Location.none},
                  Pt.PStr [] )
                :: arg_attrs
            else arg_attrs
          in
          let arrow_loc =
            if is_head then loc
            else {loc with loc_start = arg_typ0.ptyp_loc.loc_start}
          in
          arrow ~loc:arrow_loc ~attrs:merged_attrs lbl arg_typ0 (build rest)
      in
      let typ0 = build params in
      let arity_string = "Has_arity" ^ string_of_int arity in
      let arity_type =
        Ast_helper0.Typ.variant ~loc
          [Rtag (Location.mknoloc arity_string, [], true, [])]
          Closed None
      in
      Ast_helper0.Typ.constr ~loc
        {txt = Lident "function$"; loc}
        [typ0; arity_type]
    | Ptyp_tuple tyl -> tuple ~loc ~attrs (List.map (sub.typ sub) tyl)
    | Ptyp_constr (lid, tl) ->
      constr ~loc ~attrs (map_loc sub lid) (List.map (sub.typ sub) tl)
    | Ptyp_object (l, o) ->
      object_ ~loc ~attrs (List.map (object_field sub) l) o
    | Ptyp_alias (t, s) -> alias ~loc ~attrs (sub.typ sub t) s
    | Ptyp_variant (rl, b, ll) ->
      variant ~loc ~attrs
        (List.map (row_field sub) rl)
        b
        (Option.map (List.map String_literal.string_source) ll)
    | Ptyp_poly (sl, t) ->
      poly ~loc ~attrs (List.map (map_loc sub) sl) (sub.typ sub t)
    | Ptyp_package (lid, l) ->
      package ~loc ~attrs (map_loc sub lid)
        (List.map (map_tuple (map_loc sub) (sub.typ sub)) l)
    | Ptyp_extension x -> extension ~loc ~attrs (sub.extension sub x)

  let map_type_declaration sub
      ({
         ptype_name;
         ptype_params;
         ptype_cstrs;
         ptype_kind;
         ptype_private;
         ptype_manifest;
         ptype_loc;
       } as decl) =
    Type.mk (map_loc sub ptype_name)
      ~params:(List.map (map_fst (sub.typ sub)) ptype_params)
      ~priv:ptype_private
      ~cstrs:
        (List.map
           (map_tuple3 (sub.typ sub) (sub.typ sub) (sub.location sub))
           ptype_cstrs)
      ~kind:(sub.type_kind sub ptype_kind)
      ?manifest:(map_opt (sub.typ sub) ptype_manifest)
      ~loc:(sub.location sub ptype_loc)
      ~attrs:(sub.attributes sub (Ast_helper.Type.declaration_attributes decl))

  let map_type_kind sub = function
    | Ptype_abstract -> Pt.Ptype_abstract
    | Ptype_variant l ->
      Ptype_variant (List.map (sub.constructor_declaration sub) l)
    | Ptype_record l -> Ptype_record (List.map (sub.label_declaration sub) l)
    | Ptype_open -> Ptype_open

  let map_constructor_arguments sub = function
    | Pcstr_tuple l -> Pt.Pcstr_tuple (List.map (sub.typ sub) l)
    | Pcstr_record l -> Pt.Pcstr_record (List.map (sub.label_declaration sub) l)

  let map_type_extension sub
      {
        ptyext_path;
        ptyext_params;
        ptyext_constructors;
        ptyext_private;
        ptyext_attributes;
      } =
    Te.mk (map_loc sub ptyext_path)
      (List.map (sub.extension_constructor sub) ptyext_constructors)
      ~params:(List.map (map_fst (sub.typ sub)) ptyext_params)
      ~priv:ptyext_private
      ~attrs:(sub.attributes sub ptyext_attributes)

  let map_extension_constructor_kind sub = function
    | Pext_decl (ctl, cto) ->
      Pt.Pext_decl (map_constructor_arguments sub ctl, map_opt (sub.typ sub) cto)
    | Pext_rebind li -> Pext_rebind (map_loc sub li)

  let map_extension_constructor sub
      {pext_name; pext_kind; pext_loc; pext_attributes} =
    Te.constructor (map_loc sub pext_name)
      (map_extension_constructor_kind sub pext_kind)
      ~loc:(sub.location sub pext_loc)
      ~attrs:(sub.attributes sub pext_attributes)
end

module MT = struct
  (* Type expressions for the module language *)

  let map sub {pmty_desc = desc; pmty_loc = loc; pmty_attributes = attrs} =
    let open Mty in
    let loc = sub.location sub loc in
    let attrs = sub.attributes sub attrs in
    match desc with
    | Pmty_ident s -> ident ~loc ~attrs (map_loc sub s)
    | Pmty_alias s -> alias ~loc ~attrs (map_loc sub s)
    | Pmty_signature sg -> signature ~loc ~attrs (sub.signature sub sg)
    | Pmty_functor (s, mt1, mt2) ->
      functor_ ~loc ~attrs (map_loc sub s)
        (Option.map (sub.module_type sub) mt1)
        (sub.module_type sub mt2)
    | Pmty_with (mt, l) ->
      with_ ~loc ~attrs (sub.module_type sub mt)
        (List.map (sub.with_constraint sub) l)
    | Pmty_typeof me -> typeof_ ~loc ~attrs (sub.module_expr sub me)
    | Pmty_extension x -> extension ~loc ~attrs (sub.extension sub x)

  let map_with_constraint sub = function
    | Pwith_type (lid, d) ->
      Pt.Pwith_type (map_loc sub lid, sub.type_declaration sub d)
    | Pwith_module (lid, lid2) ->
      Pwith_module (map_loc sub lid, map_loc sub lid2)
    | Pwith_typesubst (lid, d) ->
      Pwith_typesubst (map_loc sub lid, sub.type_declaration sub d)
    | Pwith_modsubst (s, lid) -> Pwith_modsubst (map_loc sub s, map_loc sub lid)

  let map_signature_item sub {psig_desc = desc; psig_loc = loc} =
    let open Sig in
    let loc = sub.location sub loc in
    match desc with
    | Psig_value vd -> value ~loc (sub.value_description sub vd)
    | Psig_type (rf, l) -> type_ ~loc rf (List.map (sub.type_declaration sub) l)
    | Psig_typext te -> type_extension ~loc (sub.type_extension sub te)
    | Psig_exception ed -> exception_ ~loc (sub.extension_constructor sub ed)
    | Psig_module x -> module_ ~loc (sub.module_declaration sub x)
    | Psig_recmodule l ->
      rec_module ~loc (List.map (sub.module_declaration sub) l)
    | Psig_modtype x -> modtype ~loc (sub.module_type_declaration sub x)
    | Psig_open x -> open_ ~loc (sub.open_description sub x)
    | Psig_include x -> include_ ~loc (sub.include_description sub x)
    | Psig_extension (x, attrs) ->
      extension ~loc (sub.extension sub x) ~attrs:(sub.attributes sub attrs)
    | Psig_attribute x -> attribute ~loc (sub.attribute sub x)
end

module M = struct
  (* Value expressions for the module language *)

  let map sub {pmod_loc = loc; pmod_desc = desc; pmod_attributes = attrs} =
    let open Mod in
    let loc = sub.location sub loc in
    let attrs = sub.attributes sub attrs in
    match desc with
    | Pmod_ident x -> ident ~loc ~attrs (map_loc sub x)
    | Pmod_structure str -> structure ~loc ~attrs (sub.structure sub str)
    | Pmod_functor (arg, arg_ty, body) ->
      functor_ ~loc ~attrs (map_loc sub arg)
        (Option.map (sub.module_type sub) arg_ty)
        (sub.module_expr sub body)
    | Pmod_apply (m1, m2) ->
      apply ~loc ~attrs (sub.module_expr sub m1) (sub.module_expr sub m2)
    | Pmod_constraint (m, mty) ->
      constraint_ ~loc ~attrs (sub.module_expr sub m) (sub.module_type sub mty)
    | Pmod_unpack e -> unpack ~loc ~attrs (sub.expr sub e)
    | Pmod_extension x -> extension ~loc ~attrs (sub.extension sub x)
    | Pmod_await m ->
      (* Single v0 attribute slot for two nodes, in the order of the
         attribute encoding of module [await] that PPXs know: the inner
         module's attributes, the [res.await] marker, then the await node's
         own attributes, e.g. [[@a; res.await; @b]] for [await @b (@a M)].
         The marker carries the await node's location. *)
      let m = sub.module_expr sub m in
      {
        m with
        pmod_attributes =
          m.pmod_attributes
          @ ((Location.mkloc "res.await" loc, Pt.PStr []) :: attrs);
      }

  let map_structure_item sub {pstr_loc = loc; pstr_desc = desc} =
    let open Str in
    let loc = sub.location sub loc in
    match desc with
    | Pstr_eval (x, attrs) ->
      eval ~loc ~attrs:(sub.attributes sub attrs) (sub.expr sub x)
    | Pstr_value (r, vbs) -> value ~loc r (List.map (sub.value_binding sub) vbs)
    | Pstr_primitive vd -> primitive ~loc (sub.value_description sub vd)
    | Pstr_type (rf, l) -> type_ ~loc rf (List.map (sub.type_declaration sub) l)
    | Pstr_typext te -> type_extension ~loc (sub.type_extension sub te)
    | Pstr_exception ed -> exception_ ~loc (sub.extension_constructor sub ed)
    | Pstr_module x -> module_ ~loc (sub.module_binding sub x)
    | Pstr_recmodule l -> rec_module ~loc (List.map (sub.module_binding sub) l)
    | Pstr_modtype x -> modtype ~loc (sub.module_type_declaration sub x)
    | Pstr_open x -> open_ ~loc (sub.open_description sub x)
    | Pstr_include x -> include_ ~loc (sub.include_declaration sub x)
    | Pstr_extension (x, attrs) ->
      extension ~loc (sub.extension sub x) ~attrs:(sub.attributes sub attrs)
    | Pstr_raw {name_loc; source; attrs} ->
      extension ~loc
        (raw_extension sub ~name:"raw" ~name_loc source)
        ~attrs:(sub.attributes sub attrs)
    | Pstr_attribute x -> attribute ~loc (sub.attribute sub x)
end

module E = struct
  let jsx_attr sub =
    sub.attribute sub (Location.mknoloc "JSX", Parsetree.PStr [])

  let offset_position (pos : Lexing.position) (offset : int) : Lexing.position =
    if offset <= 0 then pos
    else
      let open Lexing in
      let rec aux pos offset =
        if offset <= 0 then pos
        else if offset <= pos.pos_cnum - pos.pos_bol then
          (* We're on the same line *)
          {pos with pos_cnum = pos.pos_cnum - offset}
        else
          (* Move to previous line and continue *)
          let remaining = offset - (pos.pos_cnum - pos.pos_bol) in
          aux
            {
              pos with
              pos_lnum = pos.pos_lnum - 1;
              pos_cnum = pos.pos_bol;
              pos_bol = max 0 (pos.pos_bol - remaining);
            }
            remaining
      in
      aux pos offset

  let jsx_unit_expr =
    Ast_helper0.Exp.construct ~loc:Ast_helper0.default_loc
      {txt = Lident "()"; loc = Ast_helper0.default_loc}
      None

  let map_jsx_props sub props =
    props
    |> List.map (function
      | JSXPropPunning (is_optional, name) ->
        let ident =
          Exp.ident ~loc:name.loc
            {txt = Longident.Lident name.txt; loc = name.loc}
        in
        let label =
          if is_optional then Asttypes.Noloc.Optional name.txt
          else Asttypes.Noloc.Labelled name.txt
        in
        (label, ident)
      | JSXPropValue (name, is_optional, value) ->
        let label =
          if is_optional then Asttypes.Noloc.Optional name.txt
          else Asttypes.Noloc.Labelled name.txt
        in
        ( label,
          sub.expr sub value |> wrap_with_loc_attr jsx_prop_loc_attr name.loc )
      | JSXPropSpreading (loc, value) ->
        ( Asttypes.Noloc.Labelled "_spreadProps",
          sub.expr sub value |> wrap_with_loc_attr jsx_spread_loc_attr loc ))

  let map_jsx_children sub loc children =
    match children with
    | xs ->
      let list_expr = Ast_helper.Exp.make_list_expression loc xs None in
      sub.expr sub list_expr

  (* Value expressions for the core language *)

  let map sub ({pexp_loc = loc; pexp_desc = desc; pexp_attributes = attrs} as e)
      =
    let open Exp in
    let loc = sub.location sub loc in
    let is_ppx_context_string = has_ppx_context_string_attr attrs in
    let attrs = sub.attributes sub (remove_ppx_context_string_attr attrs) in
    match desc with
    | Pexp_braces {expr; braces_loc} ->
      let inner = sub.expr sub expr in
      {
        inner with
        pexp_attributes =
          attrs
          @ ( Location.mkloc "res.braces" (sub.location sub braces_loc),
              Pt.PStr [] )
            :: inner.pexp_attributes;
      }
    | Pexp_ident x -> ident ~loc ~attrs (map_loc sub x)
    | Pexp_constant (Pconst_string payload) when is_ppx_context_string ->
      (* The PPX protocol predates source-preserving strings. Existing PPXs
         require compiler-generated context fields to be ordinary semantic
         ast0 strings rather than quotation-delimited source strings. *)
      constant ~loc ~attrs
        (Pt.Pconst_string (String_literal.string_semantic payload, None))
    | Pexp_constant x -> constant ~loc ~attrs (map_constant x)
    | Pexp_let (r, vbs, e) ->
      let_ ~loc ~attrs r (List.map (sub.value_binding sub) vbs) (sub.expr sub e)
    | Pexp_fun {newtypes; params; body; async} -> (
      (* Re-curry the n-ary function into the v0 chain of unary funs, and
         wrap it in Function$ carrying the arity as a res.arity attribute.
         Without newtypes the head carries the function node's own
         attributes (and the res.async marker), matching what the old parser
         produced; with newtypes they travel on the newtype wrapper instead.

         v0 fun nodes have a single attribute slot for what the current
         parsetree splits into node attributes and parameter attributes.
         Keep the split recoverable: when parameter attributes are present
         (only the PPX bridge populates them), separate the two lists with an
         internal marker that [Ast_mapper_from0] strips again. Without
         parameter attributes (the common case) the encoding is unchanged. *)
      let arity = List.length params in
      let rec build (params : Parsetree.fun_param list) =
        match params with
        | [] -> sub.expr sub body
        | {p_attrs; p_lbl; p_default; p_pat} :: rest ->
          let lab = Asttypes.to_noloc p_lbl in
          let is_head = List.length rest = arity - 1 in
          let level_attrs =
            let param_attrs = sub.attributes sub p_attrs in
            let marked_param_attrs =
              if param_attrs = [] then []
              else
                ({txt = "_res.fun_node_attrs"; loc = Location.none}, Pt.PStr [])
                :: param_attrs
            in
            if is_head then
              let base =
                if newtypes = [] then attrs @ marked_param_attrs
                else marked_param_attrs
              in
              if async then
                ({txt = "res.async"; loc = Location.none}, Pt.PStr []) :: base
              else base
            else marked_param_attrs
          in
          let fun_loc =
            if is_head then loc
            else {loc with loc_start = p_pat.ppat_loc.loc_start}
          in
          fun_ ~loc:fun_loc ~attrs:level_attrs lab
            (map_opt (sub.expr sub) p_default)
            (sub.pat sub p_pat) (build rest)
      in
      let e = build params in
      let arity_attr =
        ( Location.mknoloc "res.arity",
          Parsetree0.PStr
            [
              Ast_helper0.Str.eval
                (Ast_helper0.Exp.constant
                   (Pconst_integer (string_of_int arity, None)));
            ] )
      in
      let fn =
        Ast_helper0.Exp.construct ~attrs:[arity_attr]
          (Location.mkloc (Longident.Lident "Function$") e.pexp_loc)
          (Some e)
      in
      (* Expand the newtypes back into the v0 wrapper chain around the
         Function$ node. Each wrapper carries its own newtype's attributes.
         The outermost wrapper is the whole expression in v0, so it also
         carries the function node's attributes: when the first newtype has
         attributes of its own, an internal [_res.newtype_attrs] marker
         separates node attributes (before) from the first newtype's
         attributes (after); without a marker every attribute on the
         outermost wrapper is a function-node attribute, which is also how
         wrapper attributes behaved before newtypes became a field. *)
      match newtypes with
      | [] -> fn
      | (first_name, first_attrs) :: rest_newtypes ->
        let inner =
          List.fold_right
            (fun (name, nt_attrs) acc ->
              Ast_helper0.Exp.newtype ~loc
                ~attrs:(sub.attributes sub nt_attrs)
                (map_loc sub name) acc)
            rest_newtypes fn
        in
        let first_attrs = sub.attributes sub first_attrs in
        let outer_attrs =
          if first_attrs = [] then attrs
          else
            attrs
            @ ({txt = "_res.newtype_attrs"; loc = Location.none}, Pt.PStr [])
              :: first_attrs
        in
        Ast_helper0.Exp.newtype ~loc ~attrs:outer_attrs (map_loc sub first_name)
          inner)
    | Pexp_apply {funct = e; args; partial} ->
      let e =
        match (e.pexp_desc, args) with
        | ( Pexp_ident ({txt = Longident.Lident "->"} as lid),
            [(Nolabel, _); (Nolabel, _)] ) ->
          {e with pexp_desc = Pexp_ident {lid with txt = Longident.Lident "|."}}
        | ( Pexp_ident ({txt = Longident.Lident "++"} as lid),
            [(Nolabel, _); (Nolabel, _)] ) ->
          {e with pexp_desc = Pexp_ident {lid with txt = Longident.Lident "^"}}
        | ( Pexp_ident ({txt = Longident.Lident "!="} as lid),
            [(Nolabel, _); (Nolabel, _)] ) ->
          {e with pexp_desc = Pexp_ident {lid with txt = Longident.Lident "<>"}}
        | ( Pexp_ident ({txt = Longident.Lident "!=="} as lid),
            [(Nolabel, _); (Nolabel, _)] ) ->
          {e with pexp_desc = Pexp_ident {lid with txt = Longident.Lident "!="}}
        | ( Pexp_ident ({txt = Longident.Lident "==="} as lid),
            [(Nolabel, _); (Nolabel, _)] ) ->
          {e with pexp_desc = Pexp_ident {lid with txt = Longident.Lident "=="}}
        | ( Pexp_ident ({txt = Longident.Lident "=="} as lid),
            [(Nolabel, _); (Nolabel, _)] ) ->
          {e with pexp_desc = Pexp_ident {lid with txt = Longident.Lident "="}}
        | _ -> e
      in
      let attrs =
        if partial then (Location.mknoloc "res.partial", Pt.PStr []) :: attrs
        else attrs
      in
      apply ~loc ~attrs (sub.expr sub e)
        (List.map
           (fun (lbl, e) -> (Asttypes.to_noloc lbl, sub.expr sub e))
           args)
    | Pexp_match (e, pel) ->
      match_ ~loc ~attrs (sub.expr sub e) (sub.cases sub pel)
    | Pexp_try (e, pel, finally) ->
      let attrs =
        match finally with
        | None -> attrs
        | Some finally ->
          sub.attribute sub
            ( Location.mkloc finally_attr_name finally.pexp_loc,
              PPat (Ast_helper.Pat.any (), Some finally) )
          :: attrs
      in
      try_ ~loc ~attrs (sub.expr sub e) (sub.cases sub pel)
    | Pexp_tuple el -> tuple ~loc ~attrs (List.map (sub.expr sub) el)
    | Pexp_construct (lid, {txt = args; loc = args_loc}) ->
      let lid = map_loc sub lid in
      let args_loc = sub.location sub args_loc in
      let arg, attrs =
        encode_args ~map:(sub.expr sub)
          ~tuple:(fun args -> Ast_helper0.Exp.tuple ~loc:args_loc args)
          ~attrs
          ~mark_args:(lid.txt <> Longident.Lident "::")
          args
      in
      construct ~loc ~attrs lid arg
    | Pexp_variant (lab, {txt = args; loc = args_loc}) ->
      let args_loc = sub.location sub args_loc in
      let arg, attrs =
        encode_args ~map:(sub.expr sub)
          ~tuple:(fun args -> Ast_helper0.Exp.tuple ~loc:args_loc args)
          ~attrs ~mark_args:true args
      in
      variant ~loc ~attrs (String_literal.string_source lab) arg
    | Pexp_record (l, eo) ->
      record ~loc ~attrs
        (List.map
           (fun {lid; x = e; opt = optional} ->
             let lid1 = map_loc sub lid in
             let e1 = sub.expr sub e in
             let attr =
               Parsetree0.add_optional_attr ~optional e1.pexp_attributes
             in
             (lid1, {e1 with pexp_attributes = attr}))
           l)
        (map_opt (sub.expr sub) eo)
    | Pexp_field (e, lid) ->
      field ~loc ~attrs (sub.expr sub e) (map_loc sub lid)
    | Pexp_setfield (e1, lid, e2) ->
      setfield ~loc ~attrs (sub.expr sub e1) (map_loc sub lid) (sub.expr sub e2)
    | Pexp_array el -> array ~loc ~attrs (List.map (sub.expr sub) el)
    | Pexp_dict entries ->
      (* v0 has no dict literals: they're the calls they used to be parsed
         into *)
      sub.expr sub
        (Ast_dict0.to_calls ~loc:e.pexp_loc ~attrs:e.pexp_attributes entries)
    | Pexp_spread (kind, elements) ->
      (* v0 has no spread literals: they're the calls they used to be parsed
         into *)
      sub.expr sub
        (spread_call ~loc:e.pexp_loc ~attrs:e.pexp_attributes kind elements)
    | Pexp_ifthenelse (e1, e2, e3) ->
      ifthenelse ~loc ~attrs (sub.expr sub e1) (sub.expr sub e2)
        (map_opt (sub.expr sub) e3)
    | Pexp_ternary (condition, consequent, alternate) ->
      let marker = (Location.mknoloc "res.ternary", Pt.PStr []) in
      ifthenelse ~loc ~attrs:(marker :: attrs) (sub.expr sub condition)
        (sub.expr sub consequent)
        (Some (sub.expr sub alternate))
    | Pexp_sequence (e1, e2) ->
      sequence ~loc ~attrs (sub.expr sub e1) (sub.expr sub e2)
    | Pexp_break ->
      extension ~loc ~attrs (Location.mkloc "res.break" loc, PStr [])
    | Pexp_continue ->
      extension ~loc ~attrs (Location.mkloc "res.continue" loc, PStr [])
    | Pexp_while (e1, e2) ->
      while_ ~loc ~attrs (sub.expr sub e1) (sub.expr sub e2)
    | Pexp_for (p, e1, e2, d, e3) ->
      for_ ~loc ~attrs (sub.pat sub p) (sub.expr sub e1) (sub.expr sub e2) d
        (sub.expr sub e3)
    | Pexp_for_of (pat, array_expr, body_expr) ->
      (* Encode for...of as a for loop with attributes *)
      let for_of_attr =
        sub.attribute sub
          ( Location.mkloc for_of_attr_name loc,
            PPat (Ast_helper.Pat.any (), Some array_expr) )
      in
      (* Use dummy bounds since the iterable is carried by the internal attribute. *)
      let start_expr = Exp.constant ~loc (Pconst_integer ("0", None)) in
      let end_expr = Exp.constant ~loc (Pconst_integer ("0", None)) in
      (* Use Upto direction flag (arbitrary choice) *)
      for_ ~loc ~attrs:(for_of_attr :: attrs) (sub.pat sub pat) start_expr
        end_expr Asttypes.Upto (sub.expr sub body_expr)
    | Pexp_for_await_of (pat, iterable_expr, body_expr) ->
      let for_await_of_attr =
        sub.attribute sub
          ( Location.mkloc for_await_of_attr_name loc,
            PPat (Ast_helper.Pat.any (), Some iterable_expr) )
      in
      let start_expr = Exp.constant ~loc (Pconst_integer ("0", None)) in
      let end_expr = Exp.constant ~loc (Pconst_integer ("0", None)) in
      for_ ~loc
        ~attrs:(for_await_of_attr :: attrs)
        (sub.pat sub pat) start_expr end_expr Asttypes.Upto
        (sub.expr sub body_expr)
    | Pexp_regexp {pattern; flags} ->
      (* %re is only a frozen PPX wire encoding, not source syntax. *)
      extension ~loc ~attrs
        ( Location.mkloc "re" loc,
          Pt.PStr
            [
              Ast_helper0.Str.eval ~loc
                (Ast_helper0.Exp.constant ~loc
                   (Pt.Pconst_string ("/" ^ pattern ^ "/" ^ flags, Some "js")));
            ] )
    | Pexp_template {source_segments; values} ->
      let segments =
        List.map
          (fun (source : string Location.loc) ->
            Ast_helper0.Exp.constant
              ~loc:(sub.location sub source.loc)
              ~attrs:[template_attr]
              (Pt.Pconst_string (source.txt, Some "js")))
          source_segments
      in
      let rec interleave acc segments values =
        match (segments, values) with
        | [segment], [] -> List.rev (segment :: acc)
        | segment :: segments, value :: values ->
          interleave (sub.expr sub value :: segment :: acc) segments values
        | _ -> assert false
      in
      let parts = interleave [] segments values in
      let concat lhs rhs =
        apply ~loc ~attrs:[template_attr]
          (Ast_helper0.Exp.ident ~loc (Location.mknoloc (Longident.Lident "^")))
          [(Asttypes.Noloc.Nolabel, lhs); (Asttypes.Noloc.Nolabel, rhs)]
      in
      let expression =
        match parts with
        | [only] ->
          (* The constant stands for the whole template, so it takes the
             template's location, which includes the closing backquote.
             [Ast_mapper_from0] derives the segment's location from it. *)
          {only with pexp_loc = loc}
        | first :: rest -> List.fold_left concat first rest
        | [] -> assert false
      in
      {expression with pexp_attributes = add_template_attr attrs}
    | Pexp_tagged_template {tag; raw_sources; values} ->
      let segments =
        List.map
          (fun (source : string Location.loc) ->
            Ast_helper0.Exp.constant
              ~loc:(sub.location sub source.loc)
              ~attrs:[template_attr]
              (Pt.Pconst_string (source.txt, Some "js")))
          raw_sources
      in
      let tagged_attr = (Location.mknoloc "res.taggedTemplate", Pt.PStr []) in
      apply ~loc ~attrs:(tagged_attr :: attrs) (sub.expr sub tag)
        [
          (Asttypes.Noloc.Nolabel, Ast_helper0.Exp.array ~loc segments);
          ( Asttypes.Noloc.Nolabel,
            Ast_helper0.Exp.array ~loc (List.map (sub.expr sub) values) );
        ]
    | Pexp_coerce (e, t2) ->
      coerce ~loc ~attrs (sub.expr sub e) (sub.typ sub t2)
    | Pexp_constraint (e, t) ->
      constraint_ ~loc ~attrs (sub.expr sub e) (sub.typ sub t)
    | Pexp_array_get _ | Pexp_array_set _ ->
      let marker = (Location.mknoloc array_access_marker, PStr []) in
      sub.expr sub (Ast_array_access.to_call ~function_attrs:[marker] e)
    | Pexp_placeholder_apply _ ->
      let marker = (Location.mknoloc placeholder_apply_marker, PStr []) in
      sub.expr sub
        (Ast_placeholder_apply.to_function ~function_attrs:[marker] e)
    | Pexp_object_get (e, s) ->
      send ~loc ~attrs (sub.expr sub e) (quoted_name_loc sub s)
    | Pexp_object_set (e, s, v) ->
      (* v0 encoding: application of the "#=" operator to a send. *)
      let s = quoted_name_loc sub s in
      apply ~loc ~attrs
        (Ast_helper0.Exp.ident ~loc {txt = Longident.Lident "#="; loc})
        [
          (Asttypes.Noloc.Nolabel, Ast_helper0.Exp.send ~loc (sub.expr sub e) s);
          (Asttypes.Noloc.Nolabel, sub.expr sub v);
        ]
    | Pexp_object_literal fields ->
      (* v0 encoding: the reserved %obj extension over a record expression. *)
      let rows =
        List.map
          (fun (s, e) ->
            let s = quoted_name_loc sub s in
            ({s with txt = Longident.Lident s.txt}, sub.expr sub e))
          fields
      in
      extension ~loc ~attrs
        ( {txt = "obj"; loc},
          PStr
            [Ast_helper0.Str.eval ~loc (Ast_helper0.Exp.record ~loc rows None)]
        )
    | Pexp_letmodule (s, me, e) ->
      letmodule ~loc ~attrs (map_loc sub s) (sub.module_expr sub me)
        (sub.expr sub e)
    | Pexp_letexception (cd, e) ->
      letexception ~loc ~attrs
        (sub.extension_constructor sub cd)
        (sub.expr sub e)
    | Pexp_assert e -> assert_ ~loc ~attrs (sub.expr sub e)
    | Pexp_pack me -> pack ~loc ~attrs (sub.module_expr sub me)
    | Pexp_open (ovf, lid, e) ->
      open_ ~loc ~attrs ovf (map_loc sub lid) (sub.expr sub e)
    | Pexp_extension x -> extension ~loc ~attrs (sub.extension sub x)
    | Pexp_raw {kind; name_loc; source} ->
      extension ~loc ~attrs
        (raw_extension sub ~name:(Ast_raw.extension_name kind) ~name_loc source)
    | Pexp_todo {name_loc; message} ->
      extension ~loc ~attrs
        (sub.extension sub (Ast_todo.to_extension ~name_loc message))
    | Pexp_await e ->
      (* Single v0 attribute slot for two nodes: the await node's own
         attributes go in front of the [res.await] marker, the inner
         expression's attributes after it, so [Ast_mapper_from0] can split
         them again. The marker carries the await node's location. *)
      let e = sub.expr sub e in
      {
        e with
        pexp_attributes =
          attrs
          @ ((Location.mkloc "res.await" loc, Pt.PStr []) :: e.pexp_attributes);
      }
    | Pexp_jsx_element
        (Jsx_fragment
           {
             jsx_fragment_opening = o;
             jsx_fragment_children = children;
             jsx_fragment_closing = c;
           }) ->
      (*
         The location of  Pexp_jsx_fragment is from the start of < till the end of />.
         This is not the case in the old AST. There it is from >...</
      *)
      let loc = {loc with loc_start = o; loc_end = c} in
      let mapped = map_jsx_children sub loc children in
      {mapped with pexp_attributes = jsx_attr sub :: attrs}
    | Pexp_jsx_element
        (Jsx_unary_element
           {
             jsx_unary_element_tag_name = tag_name;
             jsx_unary_element_props = props;
           }) ->
      let tag_ident : Longident.t Location.loc =
        tag_name |> Location.map_loc Ast_helper.Jsx.longident_of_jsx_tag_name
      in
      let props = map_jsx_props sub props in
      let children_expr =
        let loc =
          {
            loc_ghost = true;
            loc_start = offset_position loc.loc_end 2;
            loc_end = offset_position loc.loc_end 1;
          }
        in
        Ast_helper0.Exp.construct ~loc {txt = Lident "[]"; loc} None
      in
      let unit_expr =
        Ast_helper0.Exp.construct ~loc:Ast_helper0.default_loc
          {txt = Lident "()"; loc = Ast_helper0.default_loc}
          None
      in
      apply ~loc ~attrs:(jsx_attr sub :: attrs) (ident tag_ident)
        (props
        @ [
            (Asttypes.Noloc.Labelled "children", children_expr);
            (Asttypes.Noloc.Nolabel, unit_expr);
          ])
    | Pexp_jsx_element
        (Jsx_container_element
           {
             jsx_container_element_tag_name_start = tag_name;
             jsx_container_element_props = props;
             jsx_container_element_children = children;
           }) ->
      let tag_ident : Longident.t Location.loc =
        tag_name |> Location.map_loc Ast_helper.Jsx.longident_of_jsx_tag_name
      in
      let props = map_jsx_props sub props in
      let children_expr = map_jsx_children sub loc children in
      apply ~loc ~attrs:(jsx_attr sub :: attrs) (ident tag_ident)
        (props
        @ [
            (Asttypes.Noloc.Labelled "children", children_expr);
            (Asttypes.Noloc.Nolabel, jsx_unit_expr);
          ])
end

module P = struct
  (* Patterns *)

  let map sub ({ppat_desc = desc; ppat_loc = loc; ppat_attributes = attrs} as p)
      =
    let open Pat in
    let loc = sub.location sub loc in
    let attrs = sub.attributes sub attrs in
    match desc with
    | Ppat_any -> any ~loc ~attrs ()
    | Ppat_var s -> var ~loc ~attrs (map_loc sub s)
    | Ppat_alias (p, s) -> alias ~loc ~attrs (sub.pat sub p) (map_loc sub s)
    | Ppat_constant c -> constant ~loc ~attrs (map_constant c)
    | Ppat_interval (c1, c2) ->
      interval ~loc ~attrs (map_constant c1) (map_constant c2)
    | Ppat_tuple pl -> tuple ~loc ~attrs (List.map (sub.pat sub) pl)
    | Ppat_construct (l, {txt = args; loc = args_loc}) ->
      let l = map_loc sub l in
      let args_loc = sub.location sub args_loc in
      let arg, attrs =
        encode_args ~map:(sub.pat sub)
          ~tuple:(fun args -> Ast_helper0.Pat.tuple ~loc:args_loc args)
          ~attrs
          ~mark_args:(l.txt <> Longident.Lident "::")
          args
      in
      construct ~loc ~attrs l arg
    | Ppat_variant (l, {txt = args; loc = args_loc}) ->
      let args_loc = sub.location sub args_loc in
      let arg, attrs =
        encode_args ~map:(sub.pat sub)
          ~tuple:(fun args -> Ast_helper0.Pat.tuple ~loc:args_loc args)
          ~attrs ~mark_args:true args
      in
      variant ~loc ~attrs (String_literal.string_source l) arg
    | Ppat_dict entries ->
      (* v0 has no dict patterns: they're record patterns with a marker, whose
         labels are the source of the keys *)
      sub.pat sub
        (Ast_helper.Pat.record ~loc:p.ppat_loc
           ~attrs:
             ((Location.mknoloc "res.dictPattern", Parsetree.PStr [])
             :: p.ppat_attributes)
           (List.map
              (fun {pdp_key; pdp_pattern; pdp_optional} ->
                {
                  lid =
                    {
                      pdp_key with
                      txt =
                        Longident.Lident
                          (String_literal.string_source pdp_key.txt);
                    };
                  x = pdp_pattern;
                  opt = pdp_optional;
                })
              entries)
           Open)
    | Ppat_record (lpl, cf, rest) ->
      let attrs =
        match rest with
        | None -> attrs
        | Some rest_pat ->
          add_record_rest_attr ~rest:(record_rest_to_pattern sub rest_pat) attrs
      in
      record ~loc ~attrs
        (List.map
           (fun {lid; x = p; opt = optional} ->
             let lid1 = map_loc sub lid in
             let p1 = sub.pat sub p in
             let attr =
               Parsetree0.add_optional_attr ~optional p1.ppat_attributes
             in
             (lid1, {p1 with ppat_attributes = attr}))
           lpl)
        cf
    | Ppat_array pl -> array ~loc ~attrs (List.map (sub.pat sub) pl)
    | Ppat_or (p1, p2) -> or_ ~loc ~attrs (sub.pat sub p1) (sub.pat sub p2)
    | Ppat_constraint (p, t) ->
      constraint_ ~loc ~attrs (sub.pat sub p) (sub.typ sub t)
    | Ppat_type s -> type_ ~loc ~attrs (map_loc sub s)
    | Ppat_variant_spread s ->
      (* v0 has no variant spread pattern: it's [#...t] with a marker *)
      type_ ~loc
        ~attrs:((Location.mknoloc "res.patVariantSpread", Pt.PStr []) :: attrs)
        (map_loc sub s)
    | Ppat_unpack s -> unpack ~loc ~attrs (map_loc sub s)
    | Ppat_exception p -> exception_ ~loc ~attrs (sub.pat sub p)
    | Ppat_extension x -> extension ~loc ~attrs (sub.extension sub x)
end

(* Now, a generic AST mapper, to be extended to cover all kinds and
   cases of the OCaml grammar.  The default behavior of the mapper is
   the identity. *)

let default_mapper =
  {
    structure = (fun this l -> List.map (this.structure_item this) l);
    structure_item = M.map_structure_item;
    module_expr = M.map;
    signature = (fun this l -> List.map (this.signature_item this) l);
    signature_item = MT.map_signature_item;
    module_type = MT.map;
    with_constraint = MT.map_with_constraint;
    type_declaration = T.map_type_declaration;
    type_kind = T.map_type_kind;
    typ = T.map;
    type_extension = T.map_type_extension;
    extension_constructor = T.map_extension_constructor;
    value_description =
      (fun this ({pval_name; pval_type; pval_prim; pval_loc} as vd) ->
        let prim =
          match pval_prim with
          | None -> []
          | Some s -> [s]
        in
        (* v0 has no component node: PPXs see the [@react.component]
           attribute, and [Ast_helper.Val.mk] takes it out again on the way
           back. *)
        Val.mk (map_loc this pval_name) (this.typ this pval_type)
          ~attrs:
            (this.attributes this (Ast_helper.Val.description_attributes vd))
          ~loc:(this.location this pval_loc)
          ~prim);
    pat = P.map;
    expr = E.map;
    module_declaration =
      (fun this {pmd_name; pmd_type; pmd_attributes; pmd_loc} ->
        Md.mk (map_loc this pmd_name)
          (this.module_type this pmd_type)
          ~attrs:(this.attributes this pmd_attributes)
          ~loc:(this.location this pmd_loc));
    module_type_declaration =
      (fun this {pmtd_name; pmtd_type; pmtd_attributes; pmtd_loc} ->
        Mtd.mk (map_loc this pmtd_name)
          ?typ:(map_opt (this.module_type this) pmtd_type)
          ~attrs:(this.attributes this pmtd_attributes)
          ~loc:(this.location this pmtd_loc));
    module_binding =
      (fun this {pmb_name; pmb_expr; pmb_attributes; pmb_loc} ->
        Mb.mk (map_loc this pmb_name)
          (this.module_expr this pmb_expr)
          ~attrs:(this.attributes this pmb_attributes)
          ~loc:(this.location this pmb_loc));
    open_description =
      (fun this {popen_lid; popen_override; popen_attributes; popen_loc} ->
        Opn.mk (map_loc this popen_lid) ~override:popen_override
          ~loc:(this.location this popen_loc)
          ~attrs:(this.attributes this popen_attributes));
    include_description =
      (fun this {pincl_mod; pincl_attributes; pincl_loc} ->
        Incl.mk
          (this.module_type this pincl_mod)
          ~loc:(this.location this pincl_loc)
          ~attrs:(this.attributes this pincl_attributes));
    include_declaration =
      (fun this {pincl_mod; pincl_attributes; pincl_loc} ->
        Incl.mk
          (this.module_expr this pincl_mod)
          ~loc:(this.location this pincl_loc)
          ~attrs:(this.attributes this pincl_attributes));
    value_binding =
      (fun this ({pvb_pat; pvb_expr; pvb_constraint; pvb_loc} as vb) ->
        let loc = this.location this pvb_loc in
        let pvb_pat, pvb_expr =
          match pvb_constraint with
          | None -> (this.pat this pvb_pat, this.expr this pvb_expr)
          | Some {pvc_newtypes; pvc_type} ->
            let poly =
              Ast_helper.Typ.poly ~loc:pvb_loc pvc_newtypes
                (Ast_varify.varify_constructors pvc_newtypes pvc_type)
            in
            let pat =
              Ast_helper0.Pat.constraint_ ~loc (this.pat this pvb_pat)
                (this.typ this poly)
            in
            let expr =
              Ast_helper0.Exp.constraint_ ~loc (this.expr this pvb_expr)
                (this.typ this pvc_type)
            in
            let expr =
              List.fold_right
                (fun newtype expr ->
                  Ast_helper0.Exp.newtype ~loc (map_loc this newtype) expr)
                pvc_newtypes expr
            in
            (pat, expr)
        in
        Vb.mk pvb_pat pvb_expr ~loc
          ~attrs:(this.attributes this (Ast_helper.Vb.binding_attributes vb)));
    constructor_declaration =
      (fun this ({pcd_name; pcd_args; pcd_res; pcd_loc} as cd) ->
        Type.constructor (map_loc this pcd_name)
          ~args:(T.map_constructor_arguments this pcd_args)
          ?res:(map_opt (this.typ this) pcd_res)
          ~loc:(this.location this pcd_loc)
          ~attrs:
            (this.attributes this (Ast_helper.Type.constructor_attributes cd)));
    label_declaration =
      (fun this
        ({pld_name; pld_type; pld_loc; pld_mutable; pld_optional} as ld)
      ->
        Type.field (map_loc this pld_name) (this.typ this pld_type)
          ~mut:pld_mutable
          ~loc:(this.location this pld_loc)
          ~attrs:
            (Parsetree0.add_optional_attr ~optional:pld_optional
               (this.attributes this (Ast_helper.Type.field_attributes ld))));
    cases = (fun this l -> List.map (this.case this) l);
    case =
      (fun this {pc_lhs; pc_guard; pc_rhs} ->
        {
          pc_lhs = this.pat this pc_lhs;
          pc_guard = map_opt (this.expr this) pc_guard;
          pc_rhs = this.expr this pc_rhs;
        });
    location = (fun _this l -> l);
    extension = (fun this (s, e) -> (map_loc this s, this.payload this e));
    attribute = (fun this (s, e) -> (map_loc this s, this.payload this e));
    attributes = (fun this l -> List.map (this.attribute this) l);
    payload =
      (fun this -> function
        | PStr x -> PStr (this.structure this x)
        | PSig x -> PSig (this.signature this x)
        | PTyp x -> PTyp (this.typ this x)
        | PPat (x, g) -> PPat (this.pat this x, map_opt (this.expr this) g));
  }
