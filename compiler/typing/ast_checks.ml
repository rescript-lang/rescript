(* Copyright (C) 2015-2016 Bloomberg Finance L.P.
 * Copyright (C) 2017- Hongbo Zhang, Authors of ReScript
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

(** Warn about unused compiler attributes.
    Note if we warn `deriving` too,
    it may fail third party ppxes
*)
let is_checked_attribute txt =
  match txt with
  | "as" | "config" | "ignore" | "int" | "optional" | "res.hoistedFunction"
  | "string" | "unwrap" ->
    true
  | _ -> false

(* OCaml spellings of builtin attributes the compiler used to accept. *)
let removed_ocaml_attribute txt =
  match txt with
  | "ocaml.deprecated" -> Some "use `@deprecated` instead."
  | "ocaml.unboxed" -> Some "use `@unboxed` instead."
  | "ocaml.immediate" -> Some "use `@immediate` instead."
  | "ocaml.warnerror" -> Some "use `@warnerror` instead."
  | "ocaml.boxed" -> Some "remove it: types are boxed unless marked `@unboxed`."
  | "ocaml.deprecated_mutable" -> Some "remove it."
  | "ocaml.text" -> Some "use a doc comment instead."
  | "ocaml.warning" -> Some "use `@warning` instead."
  | "ocaml.ppwarning" -> Some "use `@ppwarning` instead."
  | _ -> None

let check_removed_ocaml_attribute (({txt; loc}, _) : Parsetree.attribute) =
  match removed_ocaml_attribute txt with
  | Some hint ->
    Loc_report.raise_errorf ~loc "`@%s` is no longer supported, %s" txt hint
  | None -> ()

let check_removed_ocaml_extension (({txt; loc}, _) : Parsetree.extension) =
  if txt = "ocaml.error" then
    Loc_report.raise_errorf ~loc
      "`%%ocaml.error` is no longer supported, use `%%error` instead."

let warn_unused_attribute
    ((({txt; loc} as sloc), _) as attr : Parsetree.attribute) =
  check_removed_ocaml_attribute attr;
  if
    is_checked_attribute txt && (not loc.loc_ghost)
    && not (Used_attributes.is_used_attribute sloc)
  then Loc_report.prerr_warning loc (Bs_unused_attribute txt)

let warn_discarded_unused_attributes (attrs : Parsetree.attributes) =
  if attrs <> [] then List.iter warn_unused_attribute attrs

let super = Ast_iterator.default_iterator

let check_constant loc (const : Parsetree.constant) =
  match const with
  | Pconst_integer (s, None) -> (
    (* range check using int32
       It is better to give a warning instead of error to avoid make people unhappy.
       It also has restrictions in which platform bsc is running on since it will
       affect int ranges
    *)
    try ignore @@ Int32.of_string s
    with _ -> Bs_warnings.warn_literal_overflow loc)
  | _ -> ()

(* Note we only used Bs_ast_iterator here, we can reuse compiler-libs instead of
   rolling our own*)
let checks : Ast_iterator.iterator =
  {
    super with
    type_declaration =
      (fun self ptyp ->
        let txt = ptyp.ptype_name.txt in
        if Ast_core_type.is_builtin_rank0_type txt then
          Loc_report.raise_errorf ~loc:ptyp.ptype_loc
            "built-in type `%s` can not be redefined " txt;
        super.type_declaration self ptyp);
    attribute = (fun _ attr -> warn_unused_attribute attr);
    structure_item =
      (fun self item ->
        (match item.pstr_desc with
        | Pstr_value (rec_flag, bindings) -> (
          (* Report an [@inline] constant's own errors, such as an int outside
             the int range, before [expr] warns about its literal. *)
          match Ast_external_mk.inline_const_literal rec_flag bindings with
          | Some literal ->
            ignore (Ast_external_mk.inline_const_of_expression literal)
          | None -> ())
        | _ -> ());
        super.structure_item self item);
    extension =
      (fun self ext ->
        check_removed_ocaml_extension ext;
        super.extension self ext);
    expr =
      (fun self ({pexp_loc = loc} as a) ->
        match a.pexp_desc with
        | Pexp_constant const ->
          check_constant loc const;
          self.attributes self a.pexp_attributes
        | _ -> super.expr self a);
    label_declaration =
      (fun self lbl ->
        (* A field's [@as] is taken out of its attributes when it names the
           field, so one still here is either a second one, which the type
           checker rejects, or a payload that is not a name. The first is
           reported already; the second is reported by nothing else, so let it
           warn as the unused attribute it is. *)
        List.iter
          (fun (({txt}, payload) as attr : Parsetree.attribute) ->
            if
              txt = "as"
              && Ast_payload.string_literal_of_payload payload <> None
            then Used_attributes.mark_used_attribute attr)
          lbl.pld_attributes;
        super.label_declaration self lbl);
    constructor_declaration =
      (fun self ({pcd_name = {txt; loc}} as ctr) ->
        ignore (Runtime_attributes.process_constructor_tag ctr);
        (match txt with
        | "false" | "true" | "()" ->
          Loc_report.raise_errorf ~loc "%s can not be redefined " txt
        | _ -> ());
        super.constructor_declaration self ctr);
    value_description =
      (fun self v ->
        match v with
        | {pval_prim = Some prim_name}
          when Ast_attributes.is_ffi_external v.pval_attributes prim_name ->
          (* The type checker checks it in its resolved form, through
             [Ast_external.resolve]. *)
          ()
        | {
         pval_loc;
         pval_prim = Some (("%identity" | "%component_identity") as byte_name);
         pval_type;
        }
          when not (Ast_core_type.is_arity_one pval_type) ->
          Loc_report.raise_errorf ~loc:pval_loc
            "%s expects a function type of the form 'a => 'b (arity 1)"
            byte_name
        | _ -> super.value_description self v);
    pat =
      (fun self (pat : Parsetree.pattern) ->
        match pat.ppat_desc with
        | Ppat_constant constant ->
          check_constant pat.ppat_loc constant;
          self.attributes self pat.ppat_attributes
        | _ -> super.pat self pat);
  }

(* [@warning] and [@warnerror] apply to the item they are on, and as floating
   attributes to the rest of the structure or signature. The type checker
   reports what is wrong with them. *)
let iterator : Ast_iterator.iterator =
  let scoped attributes visit self node =
    match attributes node with
    | [] -> visit self node
    | attrs ->
      Builtin_attributes.replay_warning_scope attrs (fun () -> visit self node)
  in
  (* The fields of an object type and the tags of a polymorphic variant *)
  let member (self : Ast_iterator.iterator) attributes types =
    scoped
      (fun attributes -> attributes)
      (fun self attributes ->
        self.Ast_iterator.attributes self attributes;
        List.iter (self.typ self) types)
      self attributes
  in
  let type_members self (ty : Parsetree.core_type) =
    match ty.ptyp_desc with
    | Ptyp_arrow {params; ret} ->
      self.Ast_iterator.attributes self ty.ptyp_attributes;
      List.iter
        (function
          | Parsetree.Parg_type {attrs; typ} ->
            (* The walk doesn't check the attributes of a parameter *)
            scoped (fun _ -> attrs) self.typ self typ
          | Parg_fixed _ -> ())
        params;
      self.typ self ret
    | Ptyp_object (fields, _) ->
      self.Ast_iterator.attributes self ty.ptyp_attributes;
      List.iter
        (function
          | Parsetree.Otag (_, attributes, typ) -> member self attributes [typ]
          | Oinherit typ -> self.typ self typ)
        fields
    | Ptyp_variant (tags, _, _) ->
      self.attributes self ty.ptyp_attributes;
      List.iter
        (function
          | Parsetree.Rtag (_, attributes, _, groups) ->
            member self attributes
              (List.concat_map (fun {Asttypes.txt} -> txt) groups)
          | Rinherit typ -> self.typ self typ)
        tags
    | _ -> checks.typ self ty
  in
  let sequence visit self items =
    Builtin_attributes.replay_warning_scope [] (fun () -> visit self items)
  in
  {
    checks with
    structure = sequence checks.structure;
    signature = sequence checks.signature;
    structure_item =
      (fun self item ->
        match item.pstr_desc with
        | Pstr_attribute attr ->
          Builtin_attributes.replay_warning_attribute attr;
          checks.structure_item self item
        | Pstr_eval (_, attrs) ->
          scoped (fun _ -> attrs) checks.structure_item self item
        | _ -> checks.structure_item self item);
    signature_item =
      (fun self item ->
        (match item.psig_desc with
        | Psig_attribute attr ->
          Builtin_attributes.replay_warning_attribute attr
        | _ -> ());
        checks.signature_item self item);
    value_binding =
      scoped (fun vb -> vb.Parsetree.pvb_attributes) checks.value_binding;
    value_description =
      scoped (fun v -> v.Parsetree.pval_attributes) checks.value_description;
    type_declaration =
      scoped (fun t -> t.Parsetree.ptype_attributes) checks.type_declaration;
    constructor_declaration =
      scoped
        (fun c -> c.Parsetree.pcd_attributes)
        checks.constructor_declaration;
    label_declaration =
      scoped (fun l -> l.Parsetree.pld_attributes) checks.label_declaration;
    type_extension =
      scoped (fun t -> t.Parsetree.ptyext_attributes) checks.type_extension;
    extension_constructor =
      scoped (fun c -> c.Parsetree.pext_attributes) checks.extension_constructor;
    module_binding =
      scoped (fun m -> m.Parsetree.pmb_attributes) checks.module_binding;
    module_declaration =
      scoped (fun m -> m.Parsetree.pmd_attributes) checks.module_declaration;
    module_type_declaration =
      scoped
        (fun m -> m.Parsetree.pmtd_attributes)
        checks.module_type_declaration;
    module_expr =
      scoped (fun m -> m.Parsetree.pmod_attributes) checks.module_expr;
    module_type =
      scoped (fun m -> m.Parsetree.pmty_attributes) checks.module_type;
    include_declaration =
      scoped (fun i -> i.Parsetree.pincl_attributes) checks.include_declaration;
    include_description =
      scoped (fun i -> i.Parsetree.pincl_attributes) checks.include_description;
    open_description =
      scoped (fun o -> o.Parsetree.popen_attributes) checks.open_description;
    expr = scoped (fun e -> e.Parsetree.pexp_attributes) checks.expr;
    pat = scoped (fun p -> p.Parsetree.ppat_attributes) checks.pat;
    typ = scoped (fun t -> t.Parsetree.ptyp_attributes) type_members;
  }

(* Can the walk report something for this part of a resolved external? Its
   [attribute] case doesn't look into payloads, so an attribute can only if
   the walk checks its name; a type can through its attributes and the forms
   this doesn't look into. Most resolved externals hold nothing to report, and
   skipping the walk saves its allocations. *)
let attribute_may_report (({txt}, _) : Parsetree.attribute) =
  is_checked_attribute txt || removed_ocaml_attribute txt <> None

let rec type_may_report (ty : Parsetree.core_type) =
  List.exists attribute_may_report ty.ptyp_attributes
  ||
  match ty.ptyp_desc with
  | Ptyp_any | Ptyp_var _ -> false
  | Ptyp_arrow {params; ret} ->
    List.exists
      (function
        | Parsetree.Parg_type {attrs; typ} ->
          List.exists attribute_may_report attrs || type_may_report typ
        | Parg_fixed _ -> true)
      params
    || type_may_report ret
  | Ptyp_tuple args | Ptyp_constr (_, args) -> List.exists type_may_report args
  | Ptyp_object _ | Ptyp_alias _ | Ptyp_variant _ | Ptyp_poly _ | Ptyp_package _
  | Ptyp_extension _ ->
    true

let check_resolved_external (value_desc : Parsetree.value_description)
    ~pval_type ~pval_attributes =
  if
    List.exists attribute_may_report pval_attributes
    || type_may_report pval_type
  then
    super.value_description iterator
      {value_desc with pval_type; pval_prim = None; pval_attributes}
