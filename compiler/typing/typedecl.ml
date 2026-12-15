(**************************************************************************)
(*                                                                        *)
(*                                 OCaml                                  *)
(*                                                                        *)
(*  Xavier Leroy and Jerome Vouillon, projet Cristal, INRIA Rocquencourt  *)
(*                                                                        *)
(*   Copyright 1996 Institut National de Recherche en Informatique et     *)
(*     en Automatique.                                                    *)
(*                                                                        *)
(*   All rights reserved.  This file is distributed under the terms of    *)
(*   the GNU Lesser General Public License version 2.1, with the          *)
(*   special exception on linking described in the file LICENSE.          *)
(*                                                                        *)
(**************************************************************************)

(**** Typing of type definitions ****)

open Misc
open Asttypes
open Parsetree
open Primitive
open Types
open Typetexp

type error =
  | Repeated_parameter
  | Duplicate_constructor of string
  | Duplicate_label of string * string option
  | Object_spread_with_record_field of string
  | Recursive_abbrev of string
  | Cycle_in_def of string * type_expr
  | Definition_mismatch of type_expr * Includecore.type_mismatch list
  | Constraint_failed of type_expr * type_expr
  | Inconsistent_constraint of Env.t * (type_expr * type_expr) list
  (* Appears dead; retained pending proof. See update_type for details. *)
  | Type_clash of Env.t * (type_expr * type_expr) list
  | Parameters_differ of Path.t * type_expr * type_expr
  | Null_arity_external
  | Unbound_type_var of type_expr * type_declaration
  | Cannot_extend_private_type of Path.t
  | Not_extensible_type of Path.t
  | Extension_mismatch of Path.t * Includecore.type_mismatch list
  | Rebind_wrong_type of Longident.t * Env.t * (type_expr * type_expr) list
  | Rebind_mismatch of Longident.t * Path.t * Path.t
  | Rebind_private of Longident.t
  | Bad_variance of int * (bool * bool * bool) * (bool * bool * bool)
  | Unavailable_type_constructor of Path.t
  | Bad_fixed_type of string
  | Unbound_type_var_ext of type_expr * extension_constructor
  | Varying_anonymous
  | Bad_immediate_attribute
  | Bad_unboxed_attribute of string
  | Nonrec_gadt
  | Variant_runtime_representation_mismatch of Variant_coercion.variant_error
  | Variant_spread_fail of Variant_type_spread.variant_type_spread_error

open Typedtree

exception Error of Location.t * error

let get_representation_from_attributes sdecl =
  if Builtin_attributes.has_unboxed sdecl.ptype_attributes then Unboxed
  else Boxed

(* Enter all declared types in the environment as abstract types *)

let enter_type rec_flag env sdecl id =
  let needed =
    match rec_flag with
    | Asttypes.Nonrecursive ->
      (match sdecl.ptype_kind with
      | Ptype_variant scds ->
        List.iter
          (fun cd ->
            if cd.pcd_res <> None then raise (Error (cd.pcd_loc, Nonrec_gadt)))
          scds
      | _ -> ());
      Btype.is_row_name (Ident.name id)
    | Asttypes.Recursive -> true
  in
  if not needed then env
  else
    let decl =
      {
        type_params = List.map (fun _ -> Btype.newgenvar ()) sdecl.ptype_params;
        type_arity = List.length sdecl.ptype_params;
        type_kind = Type_abstract;
        type_private = sdecl.ptype_private;
        type_manifest =
          (match sdecl.ptype_manifest with
          | None -> None
          | Some _ -> Some (Ctype.newvar ()));
        type_variance = List.map (fun _ -> Variance.full) sdecl.ptype_params;
        type_newtype_level = None;
        type_loc = sdecl.ptype_loc;
        type_attributes = sdecl.ptype_attributes;
        type_immediate = false;
        type_representation = Boxed;
        type_shape = Unstated;
        type_inlined_types = [];
      }
    in
    Env.add_type ~check:true id decl env

let update_type temp_env env id loc =
  let path = Path.Pident id in
  let decl = Env.find_type path temp_env in
  match decl.type_manifest with
  | None -> ()
  | Some ty -> (
    let params = List.map (fun _ -> Ctype.newvar ()) decl.type_params in
    (* The [Type_clash] handler appears to be dead: this unifies
       [t<fresh params>] against [t]'s own manifest [ty], i.e. a type against
       an alpha-renamed copy of itself, which cannot head-clash. Genuine
       inconsistencies are caught elsewhere (Cycle_in_def, Recursive_abbrev,
       Parameters_differ, ...). Retained pending an airtight proof rather than
       replaced with [assert false]. *)
    try Ctype.unify env (Ctype.newconstr path params) ty
    with Ctype.Unify trace -> raise (Error (loc, Type_clash (env, trace))))

(* Determine if a type definition defines a fixed type. (PW) *)
let is_fixed_type sd =
  let rec has_row_var sty =
    match sty.ptyp_desc with
    | Ptyp_alias (sty, _) -> has_row_var sty
    | Ptyp_object (_, Open)
    | Ptyp_variant (_, Open, _)
    | Ptyp_variant (_, Closed, Some _) ->
      true
    | _ -> false
  in
  match sd.ptype_manifest with
  | None -> false
  | Some sty ->
    sd.ptype_kind = Ptype_abstract
    && sd.ptype_private = Private && has_row_var sty

(* Set the row variable in a fixed type *)
let set_fixed_row env loc p decl =
  let tm =
    match decl.type_manifest with
    | None -> assert false
    | Some t -> Ctype.expand_head env t
  in
  let rv =
    match tm.desc with
    | Tvariant row ->
      let row = Btype.row_repr row in
      tm.desc <- Tvariant {row with row_fixed = true};
      if Btype.static_row row then Btype.newgenty Tnil else row.row_more
    | Tobject ty -> snd (Ctype.flatten_fields ty)
    | _ -> raise (Error (loc, Bad_fixed_type "is not an object or variant"))
  in
  if not (Btype.is_Tvar rv) then
    raise (Error (loc, Bad_fixed_type "has no row variable"));
  rv.desc <- Tconstr (p, decl.type_params, ref Mnil)

(* Translate one type declaration *)

module String_set = Set.Make (struct
  type t = string
  let compare (x : t) y = compare x y
end)

let make_params env params =
  let make_param (sty, v) =
    try (transl_type_param env sty, v)
    with Already_bound -> raise (Error (sty.ptyp_loc, Repeated_parameter))
  in
  List.map make_param params

let transl_labels ?record_name env closed lbls =
  (match Record_runtime.check_duplicated_labels lbls with
  | None -> ()
  | Some {loc; txt = name} ->
    raise (Error (loc, Duplicate_label (name, record_name))));
  let mk
      ({
         pld_name = name;
         pld_mutable = mut;
         pld_optional = optional;
         pld_type = arg;
         pld_loc = loc;
         pld_attributes = attrs;
         pld_runtime_name = runtime_name;
       } as lbl) =
    (match Record_runtime.extra_as_attribute lbl with
    | Some loc ->
      raise
        (Runtime_attributes.Error (loc, Runtime_attributes.Duplicated_bs_as))
    | None -> ());
    (match runtime_name with
    | Some {txt; loc} ->
      Runtime_attributes.check_runtime_field_name ~loc
        (String_literal.string_semantic txt)
    | None -> Runtime_attributes.check_runtime_field_name ~loc:name.loc name.txt);
    Builtin_attributes.warning_scope attrs (fun () ->
        let arg = Ast_helper.Typ.force_poly arg in
        let cty = transl_simple_type env closed arg in
        {
          ld_id = Ident.create name.txt;
          ld_name = name;
          ld_runtime_name =
            (match runtime_name with
            | None -> None
            | Some {txt} -> Some (String_literal.string_semantic txt));
          ld_mutable = mut;
          ld_optional = optional;
          ld_type = cty;
          ld_loc = loc;
          ld_attributes = attrs;
        })
  in
  let lbls = List.map mk lbls in
  let lbls' =
    List.map
      (fun ld ->
        let ty = ld.ld_type.ctyp_type in
        let ty =
          match ty.desc with
          | Tpoly (t, []) -> t
          | _ -> ty
        in
        {
          Types.ld_id = ld.ld_id;
          ld_runtime_name = ld.ld_runtime_name;
          ld_mutable = ld.ld_mutable;
          ld_optional = ld.ld_optional;
          ld_type = ty;
          ld_loc = ld.ld_loc;
          ld_attributes = ld.ld_attributes;
        })
      lbls
  in
  (lbls, lbls')

let first_non_spread_field (lbls_ : Parsetree.label_declaration list) =
  List.find_map
    (fun (ld : Parsetree.label_declaration) ->
      if ld.pld_name.txt <> "..." then Some ld else None)
    lbls_

let transl_constructor_arguments env closed = function
  | Pcstr_tuple l ->
    let l = List.map (transl_simple_type env closed) l in
    (Types.Cstr_tuple (List.map (fun t -> t.ctyp_type) l), Cstr_tuple l)
  | Pcstr_record l -> (
    let lbls, lbls' = transl_labels env closed l in
    let expanded =
      Record_type_spread.expand_labels_with_type_spreads env lbls lbls'
    in
    match expanded with
    | Some (lbls, lbls') -> (Types.Cstr_record lbls', Cstr_record lbls)
    | None -> (
      match l with
      | [{pld_name = {txt = "..."}; pld_type = spread_typ; _}] ->
        (* Ambiguous `{...t}`: if only spread present and it doesn't resolve to a
           record type, treat it as an object-typed tuple argument. *)
        let obj_ty =
          Ast_helper.Typ.object_ ~loc:spread_typ.ptyp_loc
            [Parsetree.Oinherit spread_typ]
            Asttypes.Closed
        in
        let cty = transl_simple_type env closed obj_ty in
        (Types.Cstr_tuple [cty.ctyp_type], Cstr_tuple [cty])
      | _ -> (
        (* Could not resolve spread to a record type, but additional record
           fields are present. Mirror declaration logic and reject mixing
           object-type spreads with record fields. *)
        match first_non_spread_field l with
        | Some ld ->
          raise
            (Error (ld.pld_loc, Object_spread_with_record_field ld.pld_name.txt))
        | None -> (
          (* Be defensive: treat as an object-typed tuple if somehow only spreads
             are present but not caught by the single-spread case. *)
          let fields =
            List.filter_map
              (fun ld ->
                match ld.pld_name.txt with
                | "..." -> Some (Parsetree.Oinherit ld.pld_type)
                | _ -> None)
              l
          in
          match fields with
          | [] -> (Types.Cstr_record lbls', Cstr_record lbls)
          | _ ->
            let obj_ty =
              Ast_helper.Typ.object_ ~loc:(List.hd l).pld_loc fields
                Asttypes.Closed
            in
            let cty = transl_simple_type env closed obj_ty in
            (Types.Cstr_tuple [cty.ctyp_type], Cstr_tuple [cty])))))

let rewrite_optional_inline_record_fields = function
  | Pcstr_tuple _ as args -> args
  | Pcstr_record lds ->
    Pcstr_record
      (List.map
         (fun ld ->
           if ld.pld_optional then
             let typ = ld.pld_type in
             let typ =
               {
                 typ with
                 ptyp_desc =
                   Ptyp_constr
                     ({txt = Lident "option"; loc = typ.ptyp_loc}, [typ]);
               }
             in
             {ld with pld_type = typ}
           else ld)
         lds)

let make_constructor env type_path type_params sargs sret_type =
  match sret_type with
  | None ->
    let args, targs = transl_constructor_arguments env true sargs in
    (targs, None, args, None, type_params)
  | Some sret_type ->
    (* if it's a generalized constructor we must first narrow and
       then widen so as to not introduce any new constraints *)
    let z = narrow () in
    reset_type_variables ();
    let args, targs = transl_constructor_arguments env false sargs in
    let tret_type = transl_simple_type env false sret_type in
    let ret_type = tret_type.ctyp_type in
    let params =
      match (Ctype.repr ret_type).desc with
      | Tconstr (p', params, _) when Path.same type_path p' -> params
      | _ ->
        raise
          (Error
             ( sret_type.ptyp_loc,
               Constraint_failed
                 (ret_type, Ctype.newconstr type_path type_params) ))
    in
    widen z;
    (targs, Some tret_type, args, Some ret_type, params)

(* Check that all the variables found in [ty] are in [univ].
   Because [ty] is the argument to an abstract type, the representation
   of that abstract type could be any subexpression of [ty], in particular
   any type variable present in [ty].
*)

(* An annotation on an abbreviation is a claim about the abbreviated type, so
   it must agree with what the compiler knows about that type. It can refine
   an abstract type, restate what the abbreviated type is known to be, or, on
   a private abbreviation, declare a subclass of the class annotated there.
   Anything else, such as [@typeOf("string") type t = option<string>], would
   let two spellings of one type be recognized differently, and would make
   [Some(None)] of a type that can be undefined indistinguishable from
   [None]. *)
let check_manifest_annotation ~loc ~env (decl : Types.type_declaration) =
  let open Runtime_attributes in
  let open Variant_runtime in
  match
    (process_runtime_annotation decl.type_attributes, decl.type_manifest)
  with
  | None, _ | Some _, None -> ()
  | Some outer, Some manifest -> (
    let error err = raise (Error (loc, err)) in
    let stands_for_another () =
      error (RuntimeAnnotationOnTypeParameter (runtime_attribute_name outer))
    in
    let unrelated () =
      error (RuntimeAnnotationOnUnrelatedType (runtime_attribute_name outer))
    in
    match (outer, Variant_layout.payload_kind ~env manifest) with
    | Not_undefined, _ -> (
      match Typeopt.undefinedness env manifest with
      | Cannot_be_undefined | Unseen -> ()
      | Stands_for_another -> stands_for_another ()
      | Can_be_undefined -> unrelated ())
    | (Instance_of _ | Type_of _), None -> (
      match Typeopt.abstractness env manifest with
      | Opaque -> (
        (* Two public abbreviations of one type would declare its values
           instances of two classes, and the type checker would not tell
           them apart *)
        match outer with
        | Instance_of {class_name = name} when decl.type_private = Public ->
          error (ClassOnPublicAbbreviation (Instance.class_name_to_string name))
        | Not_undefined | Instance_of _ | Type_of _ -> ())
      | Stands_for_another -> stands_for_another ()
      | Not_abstract -> unrelated ())
    | Type_of block_type, Some inner when block_type = inner -> ()
    | Instance_of _, Some inner when decl.type_shape = Recognized_as inner ->
      (* The annotation repeats the abbreviated type's class. If it lists
         superclasses, they are that type's superclasses too. *)
      ()
    | ( Instance_of {class_name = name; extends},
        Some ((InstanceType (Class _) | ObjectType) as inner) )
      when match inner with
           | InstanceType (Class {name = superclass; ancestors}) ->
             (* Over a class type, the chain already gives the
                superclasses. A record form may list them too, but only
                exactly: that type's class, then its superclasses. *)
             extends = []
             || List.map (declared_class ~loc) extends = superclass :: ancestors
           | _ ->
             (* A record or object type has no class, so the annotation may
                list any superclasses, as on an abstract type *)
             true ->
      (* The annotation declares a subclass of the abbreviated type *)
      let name = declared_class ~loc name in
      (* A public abbreviation would make every value of the superclass type
         a value of the subclass, without a coercion *)
      let superclass, ancestors =
        match inner with
        | InstanceType (Class {name = ancestor; ancestors}) ->
          (Instance.class_name_to_string ancestor, ancestor :: ancestors)
        (* Every class instance is an object *)
        | _ -> ("Object", [])
      in
      if decl.type_private = Public then
        error
          (SubclassOfPublicAbbreviation
             (Instance.class_name_to_string name, superclass))
      else if List.mem name ancestors then
        error (ClassTwiceInChain (Instance.class_name_to_string name))
    | Instance_of _, Some (InstanceType Array) ->
      error (SubclassOfArray (runtime_annotation_to_string outer))
    | (Instance_of _ | Type_of _), Some inner ->
      let recognized_by =
        match inner with
        | InstanceType (Class {name; ancestors}) ->
          (* Print the superclasses only when they are found where the class
             is, under the same @module and @scope. In the record form every
             name in extends is looked up there: @module("three")
             @instanceOf({name: "Mesh", extends: ["Object3D"]}) means three's
             Object3D. A global superclass of three's Mesh could not be
             written that way. *)
          let extends =
            if
              List.for_all
                (fun (ancestor : Instance.class_name) ->
                  ancestor.module_ = name.module_)
                ancestors
            then ancestors
            else []
          in
          runtime_annotation_to_string
            (Instance_of {class_name = name; extends})
        | InstanceType Array -> "Array.isArray"
        | block_type -> runtime_annotation_to_string (Type_of block_type)
      in
      error
        (RuntimeAnnotationContradictsManifest
           (runtime_annotation_to_string outer, recognized_by)))

let transl_declaration ~type_record_as_object env sdecl id =
  Runtime_attributes.check_runtime_annotation ~loc:sdecl.ptype_loc
    ~is_abstract_or_abbreviation:(sdecl.ptype_kind = Ptype_abstract)
    sdecl.ptype_attributes;

  (* Bind type parameters *)
  reset_type_variables ();
  Ctype.begin_def ();
  let tparams = make_params env sdecl.ptype_params in
  let params = List.map (fun (cty, _) -> cty.ctyp_type) tparams in
  let cstrs =
    List.map
      (fun (sty, sty', loc) ->
        ( transl_simple_type env false sty,
          transl_simple_type env false sty',
          loc ))
      sdecl.ptype_cstrs
  in
  let raw_status = get_representation_from_attributes sdecl in

  (* An untagged variant's constructors are checked when its layout is
     computed *)
  (if raw_status = Unboxed then
     match sdecl.ptype_kind with
     | Ptype_abstract ->
       raise (Error (sdecl.ptype_loc, Bad_unboxed_attribute "it is abstract"))
     | Ptype_variant _ -> ()
     | Ptype_record [{pld_mutable = Immutable; _}] -> ()
     | Ptype_record [{pld_mutable = Mutable; _}] ->
       raise (Error (sdecl.ptype_loc, Bad_unboxed_attribute "it is mutable"))
     | Ptype_record _ ->
       raise
         (Error
            (sdecl.ptype_loc, Bad_unboxed_attribute "it has more than one field"))
     | Ptype_open ->
       raise
         (Error
            ( sdecl.ptype_loc,
              Bad_unboxed_attribute "extensible variant types cannot be unboxed"
            )));
  let representation =
    match sdecl.ptype_kind with
    | Ptype_variant [{pcd_args = Pcstr_tuple []; _}] -> Boxed
    | Ptype_variant [{pcd_args = Pcstr_tuple _; _}]
    | Ptype_variant
        [{pcd_args = Pcstr_record [{pld_mutable = Immutable; _}]; _}]
    | Ptype_record [{pld_mutable = Immutable; _}] ->
      raw_status
    | _ ->
      (* The type is not unboxable, mark it as boxed *)
      Boxed
  in
  let unbox = representation = Unboxed in
  let tkind, kind, sdecl =
    match sdecl.ptype_kind with
    | Ptype_abstract -> (Ttype_abstract, Type_abstract, sdecl)
    | Ptype_variant scstrs ->
      assert (scstrs <> []);
      (if List.exists (fun cstr -> cstr.pcd_res <> None) scstrs then
         match cstrs with
         | [] -> ()
         | (_, _, loc) :: _ ->
           Loc_report.prerr_warning loc Warnings.Constraint_on_gadt);
      let scstrs =
        List.map
          (fun ({pcd_args} as cstr) ->
            {
              cstr with
              pcd_args = rewrite_optional_inline_record_fields pcd_args;
            })
          scstrs
      in
      let all_constrs = ref String_set.empty in
      List.iter
        (fun {pcd_name = {txt = name}} ->
          if String_set.mem name !all_constrs then
            raise (Error (sdecl.ptype_loc, Duplicate_constructor name));
          all_constrs := String_set.add name !all_constrs)
        scstrs;
      (* [@unboxed] applies to the whole variant, so a constructor cannot have
         its own *)
      List.iter
        (fun {pcd_name = {txt = constructor}; pcd_args; pcd_attributes} ->
          match
            List.find_opt
              (fun ({txt}, _) -> txt = Runtime_attributes.untagged)
              pcd_attributes
          with
          | Some ({loc}, _) ->
            raise
              (Runtime_attributes.Error
                 ( loc,
                   UnboxedOnConstructor
                     {
                       constructor;
                       single_field_record =
                         (match pcd_args with
                         | Pcstr_record [_] -> true
                         | Pcstr_record _ | Pcstr_tuple _ -> false);
                     } ))
          | None -> ())
        scstrs;
      let copy_tag_attr_from_decl attr =
        let tag_attrs =
          List.filter (fun ({txt}, _) -> txt = "tag") sdecl.ptype_attributes
        in
        if tag_attrs = [] then attr else tag_attrs @ attr
      in
      let constructors_from_variant_spreads = Hashtbl.create 10 in
      let make_cstr scstr =
        let name = Ident.create scstr.pcd_name.txt in
        let runtime_tag = Runtime_attributes.process_constructor_tag scstr in
        let targs, tret_type, args, ret_type, _cstr_params =
          make_constructor env (Path.Pident id) params scstr.pcd_args
            scstr.pcd_res
        in
        if String.starts_with scstr.pcd_name.txt ~prefix:"..." then (
          (* Any constructor starting with "..." represents a variant type spread, and
             will have the spread variant itself as a single argument.

             We pull that variant type out, and then track the type of each of its
             constructors, so that we can replace our dummy constructors added before
             type checking  with the realtypes for each constructor.
          *)
          (match args with
          | Cstr_tuple [spread_variant] -> (
            match Ctype.extract_concrete_typedecl env spread_variant with
            | _, _, {type_kind = Type_variant (constructors, _)} ->
              constructors
              |> List.iter (fun (c : Types.constructor_declaration) ->
                  Hashtbl.add constructors_from_variant_spreads c.cd_id.name c)
            | _ -> ())
          | _ -> ());
          None)
        else
          (* Check if this constructor is from a variant spread. If so, we need to replace
             its type with the right type we've pulled from the type checked spread variant
             itself. *)
          let tcstr, cstr =
            match
              Hashtbl.find_opt constructors_from_variant_spreads
                (Ident.name name)
            with
            | Some cstr ->
              let tcstr =
                {
                  cd_id = name;
                  cd_name = scstr.pcd_name;
                  cd_runtime_tag = runtime_tag;
                  cd_args =
                    (match cstr.cd_args with
                    | Cstr_tuple args ->
                      Cstr_tuple
                        (args
                        |> List.map (fun texpr : Typedtree.core_type ->
                            {
                              ctyp_attributes = cstr.cd_attributes;
                              ctyp_loc = cstr.cd_loc;
                              ctyp_env = env;
                              ctyp_type = texpr;
                              ctyp_desc = Ttyp_any;
                              (* This is fine because the type checker seems to only look at `ctyp_type` for type checking. *)
                            }))
                    | Cstr_record lbls ->
                      Cstr_record
                        (lbls
                        |> List.map
                             (fun
                               (l : Types.label_declaration)
                               :
                               Typedtree.label_declaration
                             ->
                               {
                                 ld_id = l.ld_id;
                                 ld_name =
                                   Location.mkloc (Ident.name l.ld_id) l.ld_loc;
                                 ld_runtime_name = l.ld_runtime_name;
                                 ld_mutable = l.ld_mutable;
                                 ld_optional = l.ld_optional;
                                 ld_type =
                                   {
                                     ctyp_desc = Ttyp_any;
                                     ctyp_type = l.ld_type;
                                     ctyp_env = env;
                                     ctyp_loc = l.ld_loc;
                                     ctyp_attributes = [];
                                   };
                                 ld_loc = l.ld_loc;
                                 ld_attributes = l.ld_attributes;
                               })));
                  cd_res = tret_type;
                  (* This is also strictly wrong, but is fine because the type checker does not look at this field. *)
                  cd_loc = scstr.pcd_loc;
                  cd_attributes =
                    scstr.pcd_attributes |> copy_tag_attr_from_decl;
                }
              in
              (tcstr, cstr)
            | None ->
              let tcstr =
                {
                  cd_id = name;
                  cd_name = scstr.pcd_name;
                  cd_runtime_tag = runtime_tag;
                  cd_args = targs;
                  cd_res = tret_type;
                  cd_loc = scstr.pcd_loc;
                  cd_attributes =
                    scstr.pcd_attributes |> copy_tag_attr_from_decl;
                }
              in
              let cstr =
                {
                  Types.cd_id = name;
                  cd_runtime_tag = runtime_tag;
                  cd_args = args;
                  cd_res = ret_type;
                  cd_loc = scstr.pcd_loc;
                  cd_attributes =
                    scstr.pcd_attributes |> copy_tag_attr_from_decl;
                }
              in
              (tcstr, cstr)
          in
          Some (tcstr, cstr)
      in
      let make_cstr scstr =
        Builtin_attributes.warning_scope scstr.pcd_attributes (fun () ->
            make_cstr scstr)
      in
      let tcstrs, cstrs = List.split (List.filter_map make_cstr scstrs) in
      (* the canonical layout is computed once the whole recursive group is
         in the environment *)
      ( Ttype_variant tcstrs,
        Type_variant (cstrs, Variant_runtime.pending_layout ()),
        sdecl )
    | Ptype_record lbls_ -> (
      let optional_labels =
        List.filter_map
          (fun lbl -> if lbl.pld_optional then Some lbl.pld_name.txt else None)
          lbls_
      in
      let lbls =
        if optional_labels = [] then lbls_
        else
          List.map
            (fun lbl ->
              let typ = lbl.pld_type in
              let typ =
                if lbl.pld_optional then
                  {
                    typ with
                    ptyp_desc =
                      Ptyp_constr
                        ({txt = Lident "option"; loc = typ.ptyp_loc}, [typ]);
                  }
                else typ
              in
              {lbl with pld_type = typ})
            lbls_
      in
      let lbls, lbls' =
        transl_labels ~record_name:sdecl.ptype_name.txt env true lbls
      in
      let lbls_opt =
        Record_type_spread.expand_labels_with_type_spreads env lbls lbls'
      in
      let rec check_duplicates loc (lbls : Typedtree.label_declaration list)
          seen =
        match lbls with
        | [] -> ()
        | lbl :: rest ->
          let name = lbl.ld_id.name in
          if String_set.mem name seen then
            raise
              (Error (loc, Duplicate_label (name, Some sdecl.ptype_name.txt)));
          check_duplicates loc rest (String_set.add name seen)
      in
      match lbls_opt with
      | Some (lbls, lbls') ->
        check_duplicates sdecl.ptype_loc lbls String_set.empty;
        ( Ttype_record lbls,
          Type_record
            ( lbls',
              if unbox then Record_unboxed false
              else if Record_runtime.is_array lbls' then Record_array
              else Record_regular ),
          sdecl )
      | None -> (
        (* Could not find record type decl for ...t. This happens when the spread
           target is not a record type (e.g. an object type). If additional
           fields are present in the record, this mixes a record field with an
           object-type spread and should be rejected. If only the spread exists,
           reinterpret as an object type for backwards compatibility. *)
        (* TODO: We really really need to make this "spread that needs to be resolved" 
        concept 1st class in the AST or similar. This is quite hacky and fragile as
        is.*)
        match first_non_spread_field lbls_ with
        | Some ld ->
          (* Error on the first record field mixed with an object spread. *)
          raise
            (Error (ld.pld_loc, Object_spread_with_record_field ld.pld_name.txt))
        | None ->
          (* Only a spread present: treat as object type (syntax ambiguity). *)
          type_record_as_object := true;
          let fields =
            List.map
              (fun ld ->
                match ld.pld_name.txt with
                | "..." -> Parsetree.Oinherit ld.pld_type
                | _ -> Otag (ld.pld_name, ld.pld_attributes, ld.pld_type))
              lbls_
          in
          let sdecl =
            {
              sdecl with
              ptype_kind = Ptype_abstract;
              ptype_manifest =
                Some (Ast_helper.Typ.object_ ~loc:sdecl.ptype_loc fields Closed);
            }
          in
          (Ttype_abstract, Type_abstract, sdecl)))
    | Ptype_open -> (Ttype_open, Type_open, sdecl)
  in
  let tman, man =
    match sdecl.ptype_manifest with
    | None -> (None, None)
    | Some sty ->
      let no_row = not (is_fixed_type sdecl) in
      let cty = transl_simple_type env no_row sty in
      (Some cty, Some cty.ctyp_type)
  in
  let decl =
    {
      type_params = params;
      type_arity = List.length params;
      type_kind = kind;
      type_private = sdecl.ptype_private;
      type_manifest = man;
      type_variance = List.map (fun _ -> Variance.full) params;
      type_newtype_level = None;
      type_loc = sdecl.ptype_loc;
      type_attributes = sdecl.ptype_attributes;
      type_immediate = false;
      type_representation = representation;
      type_shape = Unstated;
      type_inlined_types = [];
    }
  in

  (* Check constraints *)
  List.iter
    (fun (cty, cty', loc) ->
      let ty = cty.ctyp_type in
      let ty' = cty'.ctyp_type in
      try Ctype.unify env ty ty'
      with Ctype.Unify tr ->
        raise (Error (loc, Inconsistent_constraint (env, tr))))
    cstrs;
  Ctype.end_def ();
  (* Add abstract row *)
  (if is_fixed_type sdecl then
     let p =
       try Env.lookup_type (Longident.Lident (Ident.name id ^ "#row")) env
       with Not_found -> assert false
     in
     set_fixed_row env sdecl.ptype_loc p decl);
  (* Check for cyclic abbreviations *)
  (match decl.type_manifest with
  | None -> ()
  | Some ty ->
    if Ctype.cyclic_abbrev env id ty then
      raise (Error (sdecl.ptype_loc, Recursive_abbrev sdecl.ptype_name.txt)));
  {
    typ_id = id;
    typ_name = sdecl.ptype_name;
    typ_params = tparams;
    typ_type = decl;
    typ_cstrs = cstrs;
    typ_loc = sdecl.ptype_loc;
    typ_manifest = tman;
    typ_kind = tkind;
    typ_private = sdecl.ptype_private;
    typ_attributes = sdecl.ptype_attributes;
  }

(* Generalize a type declaration *)

let generalize_decl decl =
  List.iter Ctype.generalize decl.type_params;
  Btype.iter_type_expr_kind Ctype.generalize decl.type_kind;
  match decl.type_manifest with
  | None -> ()
  | Some ty -> Ctype.generalize ty

(* Check that all constraints are enforced *)

module Type_set = Btype.Type_set
module Type_map = Btype.Type_map

let rec check_constraints_rec env loc visited ty =
  let ty = Ctype.repr ty in
  if Type_set.mem ty !visited then ()
  else (
    visited := Type_set.add ty !visited;
    match ty.desc with
    | Tconstr (path, args, _) ->
      let args' = List.map (fun _ -> Ctype.newvar ()) args in
      let ty' = Ctype.newconstr path args' in
      (try Ctype.enforce_constraints env ty' with
      | Ctype.Unify _ -> assert false
      | Not_found -> raise (Error (loc, Unavailable_type_constructor path)));
      if not (Ctype.matches env ty ty') then
        raise (Error (loc, Constraint_failed (ty, ty')));
      List.iter (check_constraints_rec env loc visited) args
    | Tpoly (ty, tl) ->
      let _, ty = Ctype.instance_poly ~fixed:false tl ty in
      check_constraints_rec env loc visited ty
    | _ -> Btype.iter_type_expr (check_constraints_rec env loc visited) ty)

module S_map = Map.Make (String)

let check_constraints_labels env visited l pl =
  let rec get_loc name = function
    | [] -> Location.none
    | pld :: tl ->
      if name = pld.pld_name.txt then pld.pld_type.ptyp_loc else get_loc name tl
  in
  List.iter
    (fun {Types.ld_id = name; ld_type = ty} ->
      check_constraints_rec env (get_loc (Ident.name name) pl) visited ty)
    l

let check_constraints ~type_record_as_object env sdecl (_, decl) =
  let visited = ref Type_set.empty in
  (match decl.type_kind with
  | Type_abstract -> ()
  | Type_variant (l, _) ->
    let find_pl = function
      | Ptype_variant pl -> pl
      | Ptype_record _ | Ptype_abstract | Ptype_open -> assert false
    in
    let pl = find_pl sdecl.ptype_kind in
    let pl_index =
      let foldf acc x = S_map.add x.pcd_name.txt x acc in
      List.fold_left foldf S_map.empty pl
    in
    List.iter
      (fun {Types.cd_id = name; cd_args; cd_res} ->
        let {pcd_args; pcd_res; _} =
          try S_map.find (Ident.name name) pl_index
          with Not_found -> assert false
        in
        (match (cd_args, pcd_args) with
        | Cstr_tuple tyl, Pcstr_tuple styl ->
          List.iter2
            (fun sty ty -> check_constraints_rec env sty.ptyp_loc visited ty)
            styl tyl
        | Cstr_record tyl, Pcstr_record styl ->
          check_constraints_labels env visited tyl styl
        | ( Cstr_tuple [ty],
            Pcstr_record [{pld_name = {txt = "..."}; pld_type; _}] ) ->
          (* Ambiguous `{...t}` parsed as record with a single spread; typer may
             reinterpret as an object tuple argument. Accept this and check the
             single tuple arg against the source location of the spread type. *)
          check_constraints_rec env pld_type.ptyp_loc visited ty
        | _ -> assert false);
        match (pcd_res, cd_res) with
        | Some sr, Some r -> check_constraints_rec env sr.ptyp_loc visited r
        | _ -> ())
      l
  | Type_record (l, _) ->
    let find_pl = function
      | Ptype_record pl -> pl
      | Ptype_variant _ | Ptype_abstract | Ptype_open -> assert false
    in
    let pl = find_pl sdecl.ptype_kind in
    check_constraints_labels env visited l pl
  | Type_open -> ());
  match decl.type_manifest with
  | None -> ()
  | Some ty ->
    if not !type_record_as_object then
      let sty =
        match sdecl.ptype_manifest with
        | Some sty -> sty
        | _ -> assert false
      in
      check_constraints_rec env sty.ptyp_loc visited ty

(*
   If both a variant/record definition and a type equation are given,
   need to check that the equation refers to a type of the same kind
   with the same constructors and labels.
*)
let check_coherence env loc id decl =
  match decl with
  | {
   type_kind = Type_variant _ | Type_record _ | Type_open;
   type_manifest = Some ty;
  } -> (
    match (Ctype.repr ty).desc with
    | Tconstr (path, args, _) -> (
      try
        let decl' = Env.find_type path env in
        let err =
          if List.length args <> List.length decl.type_params then
            [Includecore.Arity]
          else if not (Ctype.equal env false args decl.type_params) then
            [Includecore.Constraint]
          else
            Includecore.type_declarations ~loc ~equality:true env
              (Path.last path) decl' id
              (Subst.type_declaration
                 (Subst.add_type id path Subst.identity)
                 decl)
        in
        if err <> [] then raise (Error (loc, Definition_mismatch (ty, err)))
      with Not_found -> raise (Error (loc, Unavailable_type_constructor path)))
    | _ -> raise (Error (loc, Definition_mismatch (ty, []))))
  | _ -> ()

let check_abbrev env sdecl (id, decl) =
  check_coherence env sdecl.ptype_loc id decl

(* Check that recursion is well-founded *)

let check_well_founded env loc path to_check ty =
  let visited = ref Type_map.empty in
  let rec check ty0 parents ty =
    let ty = Btype.repr ty in
    if Type_set.mem ty parents then
      if
        match ty0.desc with
        | Tconstr (p, _, _) -> Path.same p path
        | _ -> false
      then raise (Error (loc, Recursive_abbrev (Path.name path)))
      else raise (Error (loc, Cycle_in_def (Path.name path, ty0)));
    let fini, parents =
      try
        let prev = Type_map.find ty !visited in
        if Type_set.subset parents prev then (true, parents)
        else (false, Type_set.union parents prev)
      with Not_found -> (false, parents)
    in
    if fini then ()
    else
      let rec_ok =
        match ty.desc with
        | Tobject _ | Tvariant _ -> true
        | _ -> false
      in
      let visited' = Type_map.add ty parents !visited in
      let arg_exn =
        try
          visited := visited';
          let parents =
            if rec_ok then Type_set.empty else Type_set.add ty parents
          in
          Btype.iter_type_expr (check ty0 parents) ty;
          None
        with e ->
          visited := visited';
          Some e
      in
      match ty.desc with
      | Tconstr (p, _, _) when arg_exn <> None || to_check p -> (
        if to_check p then Option.iter raise arg_exn
        else Btype.iter_type_expr (check ty0 Type_set.empty) ty;
        try
          let ty' = Ctype.try_expand_once_opt env ty in
          let ty0 = if Type_set.is_empty parents then ty else ty0 in
          check ty0 (Type_set.add ty parents) ty'
        with Ctype.Cannot_expand -> Option.iter raise arg_exn)
      | _ -> Option.iter raise arg_exn
  in
  let snap = Btype.snapshot () in
  try Ctype.wrap_trace_gadt_instances env (check ty Type_set.empty) ty
  with Ctype.Unify _ ->
    (* Will be detected by check_recursion *)
    Btype.backtrack snap

let check_well_founded_manifest env loc path decl =
  if decl.type_manifest = None then ()
  else
    let args = List.map (fun _ -> Ctype.newvar ()) decl.type_params in
    check_well_founded env loc path (Path.same path) (Ctype.newconstr path args)

let check_well_founded_decl env loc path decl to_check =
  let open Btype in
  let it =
    {
      type_iterators with
      it_type_expr = (fun _ -> check_well_founded env loc path to_check);
    }
  in
  it.it_type_declaration it (Ctype.instance_declaration decl)

(* Check for ill-defined abbrevs *)

let check_recursion env loc path decl to_check =
  (* to_check is true for potentially mutually recursive paths.
     (path, decl) is the type declaration to be checked. *)
  if decl.type_params = [] then ()
  else
    let visited = ref [] in

    let rec check_regular cpath args prev_exp ty =
      let ty = Ctype.repr ty in
      if not (List.memq ty !visited) then (
        visited := ty :: !visited;
        match ty.desc with
        | Tconstr (path', args', _) ->
          (if Path.same path path' then (
             if not (Ctype.equal env false args args') then
               raise
                 (Error
                    ( loc,
                      Parameters_differ (cpath, ty, Ctype.newconstr path args)
                    )))
           else if
             (* Attempt to expand a type abbreviation if:
                 1- [to_check path'] holds
                    (otherwise the expansion cannot involve [path]);
                 2- we haven't expanded this type constructor before
                    (otherwise we could loop if [path'] is itself
                    a non-regular abbreviation). *)
             to_check path' && not (List.mem path' prev_exp)
           then
             try
               (* Attempt expansion *)
               let params0, body0, _ = Env.find_type_expansion path' env in
               let params, body =
                 Ctype.instance_parameterized_type params0 body0
               in
               (try List.iter2 (Ctype.unify env) params args'
                with Ctype.Unify _ ->
                  raise
                    (Error
                       ( loc,
                         Constraint_failed (ty, Ctype.newconstr path' params0)
                       )));
               check_regular path' args (path' :: prev_exp) body
             with Not_found -> ());
          List.iter (check_regular cpath args prev_exp) args'
        | Tpoly (ty, tl) ->
          let _, ty = Ctype.instance_poly ~keep_names:true ~fixed:false tl ty in
          check_regular cpath args prev_exp ty
        | _ -> Btype.iter_type_expr (check_regular cpath args prev_exp) ty)
    in

    Option.iter
      (fun body ->
        let args, body =
          Ctype.instance_parameterized_type ~keep_names:true decl.type_params
            body
        in
        check_regular path args [] body)
      decl.type_manifest

let check_abbrev_recursion env id_loc_list to_check tdecl =
  let decl = tdecl.typ_type in
  let id = tdecl.typ_id in
  check_recursion env (List.assoc id id_loc_list) (Path.Pident id) decl to_check

(* Compute variance *)

let get_variance ty visited =
  try Type_map.find ty !visited with Not_found -> Variance.null

let compute_variance env visited vari ty =
  let rec compute_variance_rec vari ty =
    (* Format.eprintf "%a: %x@." Printtyp.type_expr ty (Obj.magic vari); *)
    let ty = Ctype.repr ty in
    let vari' = get_variance ty visited in
    if Variance.subset vari vari' then ()
    else
      let vari = Variance.union vari vari' in
      visited := Type_map.add ty vari !visited;
      let compute_same = compute_variance_rec vari in
      match ty.desc with
      | Tarrow (params, ret) ->
        let open Variance in
        let v = conjugate vari in
        let v1 =
          if mem May_pos v || mem May_neg v then set May_weak true v else v
        in
        List.iter
          (fun ({typ} : Types.arg) -> compute_variance_rec v1 typ)
          params;
        compute_same ret
      | Ttuple tl -> List.iter compute_same tl
      | Tconstr (path, tl, _) -> (
        let open Variance in
        if tl = [] then ()
        else
          try
            let decl = Env.find_type path env in
            let cvari f = mem f vari in
            List.iter2
              (fun ty v ->
                let cv f = mem f v in
                let strict =
                  (cvari Inv && cv Inj) || ((cvari Pos || cvari Neg) && cv Inv)
                in
                if strict then compute_variance_rec full ty
                else
                  let p1 = inter v vari and n1 = inter v (conjugate vari) in
                  let v1 =
                    union
                      (inter covariant (union p1 (conjugate p1)))
                      (inter (conjugate covariant) (union n1 (conjugate n1)))
                  and weak =
                    (cvari May_weak && (cv May_pos || cv May_neg))
                    || ((cvari May_pos || cvari May_neg) && cv May_weak)
                  in
                  let v2 = set May_weak weak v1 in
                  compute_variance_rec v2 ty)
              tl decl.type_variance
          with Not_found -> List.iter (compute_variance_rec may_inv) tl)
      | Tobject ty -> compute_same ty
      | Tfield {mutability; typ = ty1; rest = ty2} ->
        (* A settable field can be both read and written, so its payload is
           an invariant occurrence, like a mutable record label. *)
        (match Btype.mutability_repr mutability with
        | Mutable -> compute_variance_rec Variance.full ty1
        | Immutable -> compute_same ty1);
        compute_same ty2
      | Tsubst ty -> compute_same ty
      | Tvariant row ->
        let row = Btype.row_repr row in
        List.iter
          (fun (_, f) ->
            match Btype.row_field_repr f with
            | Rpresent (Some ty) -> compute_same ty
            | Reither (_, tyl, _, _) ->
              let open Variance in
              let upper =
                List.fold_left
                  (fun s f -> set f true s)
                  null
                  [May_pos; May_neg; May_weak]
              in
              let v = inter vari upper in
              (* cf PR#7269:
                 if List.length tyl > 1 then upper else inter vari upper *)
              List.iter (compute_variance_rec v) tyl
            | _ -> ())
          row.row_fields;
        compute_same row.row_more
      | Tpoly (ty, _) -> compute_same ty
      | Tvar _ | Tnil | Tlink _ | Tunivar _ -> ()
      | Tpackage (_, _, tyl) ->
        let v =
          Variance.(if mem Pos vari || mem Neg vari then full else may_inv)
        in
        List.iter (compute_variance_rec v) tyl
  in
  compute_variance_rec vari ty

let make p n i =
  let open Variance in
  set May_pos p (set May_neg n (set May_weak n (set Inj i null)))

let compute_variance_type env check (required, loc) decl tyl =
  (* Requirements *)
  let required =
    List.map
      (fun (c, n, i) -> if c || n then (c, n, i) else (true, true, i))
      required
  in
  (* Prepare *)
  let params = List.map Btype.repr decl.type_params in
  let tvl = ref Type_map.empty in
  (* Compute occurrences in the body *)
  let open Variance in
  List.iter
    (fun (cn, ty) ->
      compute_variance env tvl (if cn then full else covariant) ty)
    tyl;
  if check then (
    (* Check variance of parameters *)
    let pos = ref 0 in
    List.iter2
      (fun ty (c, n, i) ->
        incr pos;
        let var = get_variance ty tvl in
        let co, cn = get_upper var and ij = mem Inj var in
        if
          Btype.is_Tvar ty && ((co && not c) || (cn && not n) || ((not ij) && i))
        then raise (Error (loc, Bad_variance (!pos, (co, cn, ij), (c, n, i)))))
      params required;
    (* Check propagation from constrained parameters *)
    let args = Btype.newgenty (Ttuple params) in
    let fvl = Ctype.free_variables args in
    let fvl = List.filter (fun v -> not (List.memq v params)) fvl in
    (* If there are no extra variables there is nothing to do *)
    if fvl = [] then ()
    else
      let tvl2 = ref Type_map.empty in
      List.iter2
        (fun ty (p, n, _) ->
          if Btype.is_Tvar ty then ()
          else
            let v =
              if p then if n then full else covariant else conjugate covariant
            in
            compute_variance env tvl2 v ty)
        params required;
      let visited = ref Type_set.empty in
      let rec check ty =
        let ty = Ctype.repr ty in
        if Type_set.mem ty !visited then ()
        else
          let visited' = Type_set.add ty !visited in
          visited := visited';
          let v1 = get_variance ty tvl in
          let snap = Btype.snapshot () in
          let v2 =
            Type_map.fold
              (fun t vt v ->
                if Ctype.equal env false [ty] [t] then union vt v else v)
              !tvl2 null
          in
          Btype.backtrack snap;
          let c1, n1 = get_upper v1 and c2, n2, _, i2 = get_lower v2 in
          if (c1 && not c2) || (n1 && not n2) then
            if List.memq ty fvl then
              let code = if not i2 then -2 else if c2 || n2 then -1 else -3 in
              raise
                (Error
                   (loc, Bad_variance (code, (c1, n1, false), (c2, n2, false))))
            else Btype.iter_type_expr check ty
      in
      List.iter (fun (_, ty) -> check ty) tyl);
  List.map2
    (fun ty (p, n, i) ->
      let v = get_variance ty tvl in
      let tr = decl.type_private in
      (* Use required variance where relevant *)
      let concr =
        decl.type_kind <> Type_abstract
        (*|| tr = Type_new*)
      in
      let p, n =
        if tr = Private || not (Btype.is_Tvar ty) then (p, n) (* set *)
        else (false, false)
      (* only check *)
      and i = concr || (i && tr = Private) in
      let v = union v (make p n i) in
      let v =
        if not concr then v
        else if mem Pos v && mem Neg v then full
        else if Btype.is_Tvar ty then v
        else
          union v
            (if p then if n then full else covariant else conjugate covariant)
      in
      if decl.type_kind = Type_abstract && tr = Public then v
      else set May_weak (mem May_neg v) v)
    params required

let add_false = List.map (fun ty -> (false, ty))

(* A parameter is constrained if it is either instantiated,
   or it is a variable appearing in another parameter *)
let constrained vars ty =
  match ty.desc with
  | Tvar _ -> List.exists (fun tl -> List.memq ty tl) vars
  | _ -> true

let for_constr = function
  | Types.Cstr_tuple l -> add_false l
  | Types.Cstr_record l ->
    List.map
      (fun {Types.ld_mutable; ld_type} -> (ld_mutable = Mutable, ld_type))
      l

let compute_variance_gadt env check ((required, loc) as rloc) decl
    (tl, ret_type_opt) =
  match ret_type_opt with
  | None ->
    compute_variance_type env check rloc
      {decl with type_private = Private}
      (for_constr tl)
  | Some ret_type -> (
    match Ctype.repr ret_type with
    | {desc = Tconstr (_, tyl, _)} ->
      (* let tyl = List.map (Ctype.expand_head env) tyl in *)
      let tyl = List.map Ctype.repr tyl in
      let fvl = List.map Ctype.free_variables tyl in
      let _ =
        List.fold_left2
          (fun (fv1, fv2) ty (c, n, _) ->
            match fv2 with
            | [] -> assert false
            | fv :: fv2 ->
              (* fv1 @ fv2 = free_variables of other parameters *)
              if (c || n) && constrained (fv1 @ fv2) ty then
                raise (Error (loc, Varying_anonymous));
              (fv :: fv1, fv2))
          ([], fvl) tyl required
      in
      compute_variance_type env check rloc
        {decl with type_params = tyl; type_private = Private}
        (for_constr tl)
    | _ -> assert false)

let compute_variance_extension env check decl ext rloc =
  compute_variance_gadt env check rloc
    {decl with type_params = ext.ext_type_params}
    (ext.ext_args, ext.ext_ret_type)

let compute_variance_decl env check decl ((required, _) as rloc) =
  if
    (decl.type_kind = Type_abstract || decl.type_kind = Type_open)
    && decl.type_manifest = None
  then
    List.map
      (fun (c, n, i) ->
        make (not n) (not c) (decl.type_kind <> Type_abstract || i))
      required
  else
    let mn =
      match decl.type_manifest with
      | None -> []
      | Some ty -> [(false, ty)]
    in
    match decl.type_kind with
    | Type_abstract | Type_open -> compute_variance_type env check rloc decl mn
    | Type_variant (tll, _) -> (
      if List.for_all (fun c -> c.Types.cd_res = None) tll then
        compute_variance_type env check rloc decl
          (mn
          @ List.flatten (List.map (fun c -> for_constr c.Types.cd_args) tll))
      else
        let mn = List.map (fun (_, ty) -> (Types.Cstr_tuple [ty], None)) mn in
        let tll =
          mn @ List.map (fun c -> (c.Types.cd_args, c.Types.cd_res)) tll
        in
        match List.map (compute_variance_gadt env check rloc decl) tll with
        | vari :: rem ->
          let varl = List.fold_left (List.map2 Variance.union) vari rem in
          List.map
            Variance.(fun v -> if mem Pos v && mem Neg v then full else v)
            varl
        | _ -> assert false)
    | Type_record (ftl, _) ->
      compute_variance_type env check rloc decl
        (mn
        @ List.map
            (fun {Types.ld_mutable; ld_type} -> (ld_mutable = Mutable, ld_type))
            ftl)

let is_hash id =
  let s = Ident.name id in
  String.length s > 0 && s.[0] = '#'

let marked_as_immediate decl = Builtin_attributes.immediate decl.type_attributes

let compute_immediacy env tdecl =
  match (tdecl.type_kind, tdecl.type_manifest) with
  | Type_variant ([{cd_args = Cstr_tuple [arg]; _}], _), _
  | Type_variant ([{cd_args = Cstr_record [{ld_type = arg; _}]; _}], _), _
  | Type_record ([{ld_type = arg; _}], _), _
    when tdecl.type_representation = Unboxed -> (
    match Ctype.get_unboxed_type_representation env arg with
    | Some argrepr -> not (Ctype.maybe_pointer_type env argrepr)
    | None -> false)
  | Type_variant ((_ :: _ as cstrs), _), _ ->
    not (List.exists (fun c -> c.Types.cd_args <> Types.Cstr_tuple []) cstrs)
  | Type_abstract, Some typ -> not (Ctype.maybe_pointer_type env typ)
  | Type_abstract, None -> marked_as_immediate tdecl
  | _ -> false

(* Computes the fixpoint for the variance and immediacy of type declarations *)

let rec compute_properties_fixpoint env decls required variances immediacies =
  let new_decls =
    List.map2
      (fun (id, decl) (variance, immediacy) ->
        (id, {decl with type_variance = variance; type_immediate = immediacy}))
      decls
      (List.combine variances immediacies)
  in
  let new_env =
    List.fold_right
      (fun (id, decl) env -> Env.add_type ~check:true id decl env)
      new_decls env
  in
  let new_variances =
    List.map2
      (fun (_id, decl) -> compute_variance_decl new_env false decl)
      new_decls required
  in
  let new_variances =
    List.map2 (List.map2 Variance.union) new_variances variances
  in
  let new_immediacies =
    List.map (fun (_id, decl) -> compute_immediacy new_env decl) new_decls
  in
  if new_variances <> variances || new_immediacies <> immediacies then
    compute_properties_fixpoint env decls required new_variances new_immediacies
  else (
    (* List.iter (fun (id, decl) ->
       Printf.eprintf "%s:" (Ident.name id);
       List.iter (fun (v : Variance.t) ->
         Printf.eprintf " %x" (Obj.magic v : int))
         decl.type_variance;
       prerr_endline "")
       new_decls; *)
    List.iter
      (fun (_, decl) ->
        if marked_as_immediate decl && not decl.type_immediate then
          raise (Error (decl.type_loc, Bad_immediate_attribute))
        else ())
      new_decls;
    List.iter2
      (fun (id, decl) req ->
        if not (is_hash id) then
          ignore (compute_variance_decl new_env true decl req))
      new_decls required;
    (new_decls, new_env))

let init_variance (_id, decl) =
  List.map (fun _ -> Variance.null) decl.type_params

let add_injectivity =
  List.map (function
    | Covariant -> (true, false, false)
    | Contravariant -> (false, true, false)
    | Invariant -> (false, false, false))

(* Check multiple declarations of labels/constructors *)

let check_duplicates sdecl_list =
  let labels = Hashtbl.create 7 and constrs = Hashtbl.create 7 in
  List.iter
    (fun sdecl ->
      match sdecl.ptype_kind with
      | Ptype_variant cl ->
        List.iter
          (fun pcd ->
            try
              let name' = Hashtbl.find constrs pcd.pcd_name.txt in
              Loc_report.prerr_warning pcd.pcd_loc
                (Warnings.Duplicate_definitions
                   ("constructor", pcd.pcd_name.txt, name', sdecl.ptype_name.txt))
            with Not_found ->
              Hashtbl.add constrs pcd.pcd_name.txt sdecl.ptype_name.txt)
          cl
      | Ptype_record fl ->
        List.iter
          (fun {pld_name = cname; pld_loc = loc} ->
            try
              let name' = Hashtbl.find labels cname.txt in
              if cname.txt <> "..." then
                Loc_report.prerr_warning loc
                  (Warnings.Duplicate_definitions
                     ("label", cname.txt, name', sdecl.ptype_name.txt))
            with Not_found ->
              Hashtbl.add labels cname.txt sdecl.ptype_name.txt)
          fl
      | Ptype_abstract -> ()
      | Ptype_open -> ())
    sdecl_list

(* Force recursion to go through id for private types*)
let name_recursion sdecl id decl =
  match decl with
  | {type_kind = Type_abstract; type_manifest = Some ty; type_private = Private}
    when is_fixed_type sdecl ->
    let ty = Ctype.repr ty in
    let ty' = Btype.newty2 ty.level ty.desc in
    if Ctype.deep_occur ty ty' then (
      let td = Tconstr (Path.Pident id, decl.type_params, ref Mnil) in
      Btype.link_type ty (Btype.newty2 ty.level td);
      {decl with type_manifest = Some ty'})
    else decl
  | _ -> decl

(* Translate a set of type declarations, mutually recursive or not *)
let transl_type_decl env rec_flag sdecl_list =
  (* Add dummy types for fixed rows *)
  let fixed_types = List.filter is_fixed_type sdecl_list in
  let sdecl_list =
    List.map
      (fun sdecl ->
        let ptype_name =
          mkloc (sdecl.ptype_name.txt ^ "#row") sdecl.ptype_name.loc
        in
        {
          sdecl with
          ptype_name;
          ptype_kind = Ptype_abstract;
          ptype_manifest = None;
        })
      fixed_types
    @
    try sdecl_list |> Variant_type_spread.expand_variant_spreads env with
    | Variant_coercion.VariantConfigurationError
        (VariantError {left_loc} as err) ->
      raise (Error (left_loc, Variant_runtime_representation_mismatch err))
    | Variant_type_spread.VariantTypeSpreadError (loc, err) ->
      raise (Error (loc, Variant_spread_fail err))
  in

  (* Create identifiers. *)
  let id_list =
    List.map (fun sdecl -> Ident.create sdecl.ptype_name.txt) sdecl_list
  in
  (*
     Since we've introduced fresh idents, make sure the definition
     level is at least the binding time of these events. Otherwise,
     passing one of the recursively-defined type constrs as argument
     to an abbreviation may fail.
  *)
  Ctype.init_def (Ident.current_time ());
  Ctype.begin_def ();
  (* Enter types. *)
  let temp_env = List.fold_left2 (enter_type rec_flag) env sdecl_list id_list in
  (* Translate each declaration. *)
  let current_slot = ref None in
  let warn_unused = Warnings.is_active (Warnings.Unused_type_declaration "") in
  let id_slots id =
    match rec_flag with
    | Asttypes.Recursive when warn_unused ->
      (* See typecore.ml for a description of the algorithm used
           to detect unused declarations in a set of recursive definitions. *)
      let slot = ref [] in
      let td = Env.find_type (Path.Pident id) temp_env in
      let name = Ident.name id in
      Env.set_type_used_callback name td (fun old_callback ->
          match !current_slot with
          | Some slot -> slot := (name, td) :: !slot
          | None ->
            List.iter
              (fun (name, d) -> Env.mark_type_used env name d)
              (get_ref slot);
            old_callback ());
      (id, Some slot)
    | Asttypes.Recursive | Asttypes.Nonrecursive -> (id, None)
  in
  let type_record_as_object = ref false in
  let transl_declaration name_sdecl (id, slot) =
    current_slot := slot;
    Builtin_attributes.warning_scope name_sdecl.ptype_attributes (fun () ->
        transl_declaration ~type_record_as_object temp_env name_sdecl id)
  in
  let tdecls =
    List.map2 transl_declaration sdecl_list (List.map id_slots id_list)
  in
  let inline_types =
    List.combine sdecl_list tdecls
    |> List.filter_map (fun (sdecl, tdecl) ->
        match (sdecl.ptype_origin, tdecl.typ_type.type_kind) with
        | Inline_record_definition, Type_record (labels, _) ->
          Some (Record {type_name = tdecl.typ_name.txt; labels})
        | _ -> None)
  in
  let decls =
    List.map
      (fun tdecl ->
        (tdecl.typ_id, {tdecl.typ_type with type_inlined_types = inline_types}))
      tdecls
  in
  let sdecl_list =
    Variant_type_spread.expand_dummy_constructor_args sdecl_list decls
  in
  current_slot := None;
  (* Check for duplicates *)
  check_duplicates sdecl_list;
  (* What each declaration states about its values at run time, resolved in
     the environment it is declared in *)
  let decls = Variant_layout.resolve_shapes ~env decls in
  (* Build the final env. *)
  let newenv =
    List.fold_right
      (fun (id, decl) env -> Env.add_type ~check:true id decl env)
      decls env
  in
  (* Update stubs *)
  (match rec_flag with
  | Asttypes.Nonrecursive -> ()
  | Asttypes.Recursive ->
    List.iter2
      (fun id sdecl -> update_type temp_env newenv id sdecl.ptype_loc)
      id_list sdecl_list);
  (* Generalize type declarations. *)
  Ctype.end_def ();
  List.iter (fun (_, decl) -> generalize_decl decl) decls;
  (* Check for ill-formed abbrevs *)
  let id_loc_list =
    List.map2 (fun id sdecl -> (id, sdecl.ptype_loc)) id_list sdecl_list
  in
  List.iter
    (fun (id, decl) ->
      check_well_founded_manifest newenv
        (List.assoc id id_loc_list)
        (Path.Pident id) decl)
    decls;
  let to_check = function
    | Path.Pident id -> List.mem_assoc id id_loc_list
    | _ -> false
  in
  List.iter
    (fun (id, decl) ->
      check_well_founded_decl newenv
        (List.assoc id id_loc_list)
        (Path.Pident id) decl to_check)
    decls;
  List.iter (check_abbrev_recursion newenv id_loc_list to_check) tdecls;
  (* Check that all type variables are closed *)
  List.iter2
    (fun sdecl tdecl ->
      let decl = tdecl.typ_type in
      match Ctype.closed_type_decl decl with
      | Some ty -> raise (Error (sdecl.ptype_loc, Unbound_type_var (ty, decl)))
      | None -> ())
    sdecl_list tdecls;
  (* Compute canonical runtime layouts. This also validates the untagged
     invariants, which need the whole recursive group in the environment. *)
  let decls =
    List.map
      (fun (id, decl) ->
        match decl.type_kind with
        | Type_variant (cstrs, pending_layout) ->
          Runtime_attributes.check_tag_field_conflicts cstrs;
          let configuration : Variant_runtime.configuration =
            {
              unboxed = Runtime_attributes.has_untagged decl.type_attributes;
              tag_name =
                Runtime_attributes.process_tag_name decl.type_attributes;
            }
          in
          let layout =
            Variant_layout.layout_from_type_variant ~configuration ~env:newenv
              cstrs
          in
          Variant_runtime.complete_layout pending_layout layout;
          (id, decl)
        | Type_abstract | Type_record _ | Type_open -> (id, decl))
      decls
  in
  List.iter2
    (fun sdecl (_, decl) ->
      check_manifest_annotation ~loc:sdecl.ptype_loc ~env:newenv decl)
    sdecl_list decls;
  List.iter2 (check_constraints ~type_record_as_object newenv) sdecl_list decls;
  (* Name recursion *)
  let decls =
    List.map2
      (fun sdecl (id, decl) -> (id, name_recursion sdecl id decl))
      sdecl_list decls
  in
  (* Add variances to the environment *)
  let required =
    List.map
      (fun sdecl ->
        (add_injectivity (List.map snd sdecl.ptype_params), sdecl.ptype_loc))
      sdecl_list
  in
  let final_decls, final_env =
    compute_properties_fixpoint env decls required
      (List.map init_variance decls)
      (List.map (fun _ -> false) decls)
  in
  (* Check re-exportation *)
  List.iter2 (check_abbrev final_env) sdecl_list final_decls;
  (* Keep original declaration *)
  let final_decls =
    List.map2
      (fun tdecl (_id2, decl) -> {tdecl with typ_type = decl})
      tdecls final_decls
  in
  (* Done *)
  (final_decls, final_env)

(* Translating type extensions *)

let transl_extension_constructor env type_path type_params typext_params priv
    sext =
  let id = Ident.create sext.pext_name.txt in
  let args, ret_type, kind, identity =
    match sext.pext_kind with
    | Pext_decl (sargs, sret_type) ->
      let sargs = rewrite_optional_inline_record_fields sargs in
      let targs, tret_type, args, ret_type, _ =
        make_constructor env type_path typext_params sargs sret_type
      in
      ( args,
        ret_type,
        Text_decl (targs, tret_type),
        Some (Throws_attribute.definition_identity sext.pext_name.txt) )
    | Pext_rebind lid ->
      let cdescr = Typetexp.find_constructor env lid.loc lid.txt in
      let usage =
        if cdescr.cstr_private = Private || priv = Public then Env.Positive
        else Env.Privatize
      in
      Env.mark_constructor usage env (Longident.last lid.txt) cdescr;
      let args, cstr_res = Ctype.instance_constructor cdescr in
      let res, ret_type =
        if cdescr.cstr_generalized then
          let params = Ctype.instance_list env type_params in
          let res = Ctype.newconstr type_path params in
          let ret_type = Some (Ctype.newconstr type_path params) in
          (res, ret_type)
        else (Ctype.newconstr type_path typext_params, None)
      in
      (try Ctype.unify env cstr_res res
       with Ctype.Unify trace ->
         raise (Error (lid.loc, Rebind_wrong_type (lid.txt, env, trace))));
      (* Remove "_" names from parameters used in the constructor *)
      (if not cdescr.cstr_generalized then
         let vars = Ctype.free_variables (Btype.newgenty (Ttuple args)) in
         List.iter
           (function
             | {desc = Tvar (Some "_")} as ty ->
               if List.memq ty vars then ty.desc <- Tvar None
             | _ -> ())
           typext_params);
      (* Ensure that constructor's type matches the type being extended *)
      let cstr_type_path, cstr_type_params =
        match cdescr.cstr_res.desc with
        | Tconstr (p, _, _) ->
          let decl = Env.find_type p env in
          (p, decl.type_params)
        | _ -> assert false
      in
      let cstr_types =
        Btype.newgenty (Tconstr (cstr_type_path, cstr_type_params, ref Mnil))
        :: cstr_type_params
      in
      let ext_types =
        Btype.newgenty (Tconstr (type_path, type_params, ref Mnil))
        :: type_params
      in
      if not (Ctype.equal env true cstr_types ext_types) then
        raise
          (Error (lid.loc, Rebind_mismatch (lid.txt, cstr_type_path, type_path)));
      (* Disallow rebinding private constructors to non-private *)
      (match (cdescr.cstr_private, priv) with
      | Private, Public -> raise (Error (lid.loc, Rebind_private lid.txt))
      | _ -> ());
      let path =
        match cdescr.cstr_kind with
        | Extension_constructor path -> path
        | _ -> assert false
      in
      let args =
        match cdescr.cstr_inlined with
        | None -> Types.Cstr_tuple args
        | Some decl ->
          let tl =
            match args with
            | [{desc = Tconstr (_, tl, _)}] -> tl
            | _ -> assert false
          in
          let decl = Ctype.instance_declaration decl in
          assert (List.length decl.type_params = List.length tl);
          List.iter2 (Ctype.unify env) decl.type_params tl;
          let lbls =
            match decl.type_kind with
            | Type_record (lbls, Record_extension) -> lbls
            | _ -> assert false
          in
          Types.Cstr_record lbls
      in
      (args, ret_type, Text_rebind (path, lid), Throws_attribute.identity cdescr)
  in
  let is_exception = Path.same type_path Predef.path_exn in
  let ext =
    {
      Types.ext_type_path = type_path;
      ext_type_params = typext_params;
      ext_args = args;
      ext_ret_type = ret_type;
      ext_private = priv;
      ext_loc = sext.pext_loc;
      ext_attributes = sext.pext_attributes;
      ext_is_exception = is_exception;
      (* For exception analysis; a rebound exception carries the identity of
         the exception it rebinds. *)
      ext_identity = (if is_exception then identity else None);
    }
  in
  {
    Typedtree.ext_id = id;
    ext_type = ext;
    ext_kind = kind;
    ext_loc = sext.pext_loc;
    ext_attributes = sext.pext_attributes;
  }

let transl_extension_constructor env type_path type_params typext_params priv
    sext =
  Builtin_attributes.warning_scope sext.pext_attributes (fun () ->
      transl_extension_constructor env type_path type_params typext_params priv
        sext)

let transl_type_extension extend env loc styext =
  reset_type_variables ();
  Ctype.begin_def ();
  let type_path, type_decl =
    let lid = styext.ptyext_path in
    Typetexp.find_type env lid.loc lid.txt
  in
  (match type_decl.type_kind with
  | Type_open -> (
    match type_decl.type_private with
    | Private when extend -> (
      match
        List.find
          (function
            | {pext_kind = Pext_decl _} -> true
            | {pext_kind = Pext_rebind _} -> false)
          styext.ptyext_constructors
      with
      | {pext_loc} ->
        raise (Error (pext_loc, Cannot_extend_private_type type_path))
      | exception Not_found -> ())
    | _ -> ())
  | _ -> raise (Error (loc, Not_extensible_type type_path)));
  let type_variance =
    List.map
      (fun v ->
        let co, cn = Variance.get_upper v in
        (not cn, not co, false))
      type_decl.type_variance
  in
  let err =
    if type_decl.type_arity <> List.length styext.ptyext_params then
      [Includecore.Arity]
    else if
      List.for_all2
        (fun (c1, n1, _) (c2, n2, _) -> ((not c2) || c1) && ((not n2) || n1))
        type_variance
        (add_injectivity (List.map snd styext.ptyext_params))
    then []
    else [Includecore.Variance]
  in
  if err <> [] then raise (Error (loc, Extension_mismatch (type_path, err)));
  let ttype_params = make_params env styext.ptyext_params in
  let type_params = List.map (fun (cty, _) -> cty.ctyp_type) ttype_params in
  List.iter2 (Ctype.unify_var env)
    (Ctype.instance_list env type_decl.type_params)
    type_params;
  let constructors =
    List.map
      (transl_extension_constructor env type_path type_decl.type_params
         type_params styext.ptyext_private)
      styext.ptyext_constructors
  in
  Ctype.end_def ();
  (* Generalize types *)
  List.iter Ctype.generalize type_params;
  List.iter
    (fun ext ->
      Btype.iter_type_expr_cstr_args Ctype.generalize ext.ext_type.ext_args;
      Option.iter Ctype.generalize ext.ext_type.ext_ret_type)
    constructors;
  (* Check that all type variables are closed *)
  List.iter
    (fun ext ->
      match Ctype.closed_extension_constructor ext.ext_type with
      | Some ty ->
        raise (Error (ext.ext_loc, Unbound_type_var_ext (ty, ext.ext_type)))
      | None -> ())
    constructors;
  (* Check variances are correct *)
  List.iter
    (fun ext ->
      ignore
        (compute_variance_extension env true type_decl ext.ext_type
           (type_variance, loc)))
    constructors;
  (* Add extension constructors to the environment *)
  let newenv =
    List.fold_left
      (fun env ext -> Env.add_extension ~check:true ext.ext_id ext.ext_type env)
      env constructors
  in
  let tyext =
    {
      tyext_path = type_path;
      tyext_params = ttype_params;
      tyext_constructors = constructors;
      tyext_private = styext.ptyext_private;
      tyext_attributes = styext.ptyext_attributes;
    }
  in
  (tyext, newenv)

let transl_type_extension extend env loc styext =
  Builtin_attributes.warning_scope styext.ptyext_attributes (fun () ->
      transl_type_extension extend env loc styext)

let transl_exception env sext =
  reset_type_variables ();
  Ctype.begin_def ();
  let ext =
    transl_extension_constructor env Predef.path_exn [] [] Asttypes.Public sext
  in
  Ctype.end_def ();
  (* Generalize types *)
  Btype.iter_type_expr_cstr_args Ctype.generalize ext.ext_type.ext_args;
  Option.iter Ctype.generalize ext.ext_type.ext_ret_type;
  (* Check that all type variables are closed *)
  (match Ctype.closed_extension_constructor ext.ext_type with
  | Some ty ->
    raise (Error (ext.ext_loc, Unbound_type_var_ext (ty, ext.ext_type)))
  | None -> ());
  let newenv = Env.add_extension ~check:true ext.ext_id ext.ext_type env in
  (ext, newenv)

let parse_arity env _core_type ty =
  match Ctype.get_arity env ty with
  | Some arity ->
    let from_constructor =
      match ty.desc with
      | Tconstr (_, _, _) -> true
      | _ -> false
    in
    (arity, from_constructor)
  | None -> (0, false)

(* An [@inline] constant is a primitive: each use is replaced with the
   constant. The [@inline] attribute is consumed; the declaration keeps its
   other attributes. *)
let inline_const_prim valdecl attr const =
  Used_attributes.mark_used_attribute attr;
  ( valdecl.pval_type,
    List.filter (fun a -> a != attr) valdecl.pval_attributes,
    Some ("", Primitive.Kind_inline_const const) )

let inline_const_path (const : External_ffi_types.inline_const) =
  match const with
  | Const_string _ -> Predef.path_string
  | Const_int _ -> Predef.path_int
  | Const_float _ -> Predef.path_float
  | Const_bool _ -> Predef.path_bool
  | Const_bigint _ -> Predef.path_bigint

(* A signature's [@inline(constant)] declaration may give the constant its own
   type, possibly through an alias, private or not, or an abstract type that the
   implementation defines. Another built-in type, a type variable or a
   concrete type cannot hold the constant. *)
let check_signature_inline_const env (pval_type : Parsetree.core_type) ty const
    =
  let literal_path = inline_const_path const in
  let is_builtin = function
    | Path.Pident id ->
      List.exists (fun (_, id') -> Ident.same id id') Predef.builtin_idents
    | _ -> false
  in
  let fits =
    match (Ctype.expand_head_opt env ty).desc with
    | Tconstr (path, _, _) when Path.same path literal_path -> true
    | Tconstr (path, _, _) when is_builtin path -> false
    | Tconstr (path, _, _) -> (
      match Env.find_type path env with
      | {type_kind = Type_abstract; type_manifest = None} -> true
      | _ -> false
      | exception Not_found -> false)
    | _ -> false
  in
  if not fits then
    Loc_report.raise_errorf ~loc:pval_type.ptyp_loc
      "This @inline constant has type %a, but it is declared with type %a."
      Printtyp.type_expr
      (Ctype.newconstr literal_path [])
      Printtyp.type_expr ty

(* Translate a value declaration. [inline] is the constant of an [@inline]
   [let] in a structure; a signature gives the constant as the attribute's
   payload. *)
let transl_value_decl ?inline env loc valdecl =
  let pval_type, pval_attributes, prim =
    match (inline, valdecl.pval_prim) with
    | Some (attr, const), _ -> inline_const_prim valdecl attr const
    | None, None -> (
      match
        Ast_external_mk.inline_const_of_attributes valdecl.pval_attributes
      with
      | Some (attr, const) -> inline_const_prim valdecl attr const
      | None ->
        (match Ast_attributes.has_inline_payload valdecl.pval_attributes with
        | Some ({loc}, _) ->
          (* In a signature, [@inline] only declares a constant. *)
          Loc_report.prerr_warning loc
            (Warnings.Attribute_payload
               ( "inline",
                 "In a signature, it must be a string, int, float, bool or \
                  bigint literal, such as @inline(3)" ))
        | None -> ());
        (valdecl.pval_type, valdecl.pval_attributes, None))
    | None, Some txt ->
      let {
        Primitive.resolved_type;
        resolved_attributes;
        resolved_name;
        resolved_kind;
      } =
        Ast_external.resolve valdecl txt
      in
      (resolved_type, resolved_attributes, Some (resolved_name, resolved_kind))
  in
  let cty =
    match inline with
    | None -> Typetexp.transl_type_scheme env pval_type
    | Some (_, const) ->
      (* An [@inline let] in a structure. Its type, written or not, is
         checked as for an ordinary [let]: [_] and type variables take the
         literal's type, and an alias is kept. The literal's type is a fresh
         node: unifying [Predef]'s shared one would change it for the rest of
         the unit. *)
      let literal_type = Ctype.newconstr (inline_const_path const) [] in
      Typetexp.reset_type_variables ();
      Ctype.begin_def ();
      let cty = Typetexp.transl_simple_type env false pval_type in
      let snapshot = Btype.snapshot () in
      (try Ctype.unify env cty.ctyp_type literal_type
       with Ctype.Unify _ ->
         Btype.backtrack snapshot;
         Loc_report.raise_errorf ~loc:pval_type.ptyp_loc
           "This @inline constant has type %a, but it is annotated with type \
            %a."
           Printtyp.type_expr literal_type Printtyp.type_expr cty.ctyp_type);
      Ctype.end_def ();
      Ctype.generalize cty.ctyp_type;
      cty
  in
  let ty = cty.ctyp_type in
  (match (inline, prim) with
  | None, Some (_, Primitive.Kind_inline_const const) ->
    check_signature_inline_const env pval_type ty const
  | _ -> ());
  (* The typed tree keeps the attributes as written: only the JSX transform
     reads the component annotation, and a declaration it leaves alone keeps
     the attribute, as it always has. *)
  let attributes =
    Ast_helper.Val.description_attributes {valdecl with pval_attributes}
  in
  let throws = Throws_attribute.resolve env attributes in
  let v =
    match prim with
    | None when Env.is_in_signature env ->
      {
        val_type = ty;
        val_kind = Val_reg;
        Types.val_loc = loc;
        val_attributes = attributes;
        val_throws = throws;
      }
    | None ->
      (* unreachable: `pval_prim = None` outside a signature can only arise
         from the parser's `external` recovery, which clears the primitive
         *after* emitting a syntax error, so the typer never sees the
         declaration. A bare `val x: int` in a .res is also rejected at
         parse time. *)
      assert false
    | Some (name, kind) ->
      let arity, from_constructor = parse_arity env pval_type ty in
      (* A [@new] external without declared argument specs is compiled as a
         zero-argument [new X()] value. That is valid for a non-function type
         (arity 0), but for a function type alias (arity > 0) direct calls
         would crash and partial application or first-class uses would call
         the constructed instance as a function. *)
      (match kind with
      | Primitive.Kind_external
          (External_ffi_types.Ffi_bs ([], _, {kind = Decl_new _}))
        when arity > 0 ->
        Loc_report.raise_errorf ~loc
          "%@new needs an explicit function type, not a type alias"
      | _ -> ());
      let prim = Primitive.make ~name ~kind ~arity ~from_constructor in
      if
        prim.prim_arity = 0
        && prim.prim_kind = Kind_intrinsic
        && (prim.prim_name = ""
           || (prim.prim_name.[0] <> '%' && prim.prim_name.[0] <> '#'))
      then raise (Error (pval_type.ptyp_loc, Null_arity_external));
      {
        val_type = ty;
        val_kind =
          (* Other modules call an external with a relative path through the
             value its module exports. A structure exports it with
             [Typemod]'s wrapper. *)
          (if Env.is_in_signature env && Primitive.no_cross_module_inline prim
           then Val_reg
           else Val_prim prim);
        Types.val_loc = loc;
        val_attributes = attributes;
        val_throws = throws;
      }
  in
  let id, newenv =
    Env.enter_value valdecl.pval_name.txt v env ~check:(fun s ->
        Warnings.Unused_value_declaration s)
  in
  let desc =
    {
      val_id = id;
      val_name = valdecl.pval_name;
      val_desc = cty;
      val_val = v;
      val_loc = valdecl.pval_loc;
      val_attributes = attributes;
    }
  in
  (desc, newenv)

let transl_value_decl ?inline env loc valdecl =
  Builtin_attributes.warning_scope valdecl.pval_attributes (fun () ->
      transl_value_decl ?inline env loc valdecl)

(* Translate a "with" constraint -- much simplified version of
    transl_type_decl. *)
let transl_with_constraint env id row_path orig_decl sdecl =
  Env.mark_type_used env (Ident.name id) orig_decl;
  reset_type_variables ();
  Ctype.begin_def ();
  let tparams = make_params env sdecl.ptype_params in
  let params = List.map (fun (cty, _) -> cty.ctyp_type) tparams in
  let orig_decl = Ctype.instance_declaration orig_decl in
  let arity_ok = List.length params = orig_decl.type_arity in
  if arity_ok then List.iter2 (Ctype.unify_var env) params orig_decl.type_params;
  let constraints =
    List.map
      (function
        | ty, ty', loc -> (
          try
            let cty = transl_simple_type env false ty in
            let cty' = transl_simple_type env false ty' in
            let ty = cty.ctyp_type in
            let ty' = cty'.ctyp_type in
            Ctype.unify env ty ty';
            (cty, cty', loc)
          with Ctype.Unify tr ->
            raise (Error (loc, Inconsistent_constraint (env, tr)))))
      sdecl.ptype_cstrs
  in
  let no_row = not (is_fixed_type sdecl) in
  let tman, man =
    match sdecl.ptype_manifest with
    | None -> (None, None)
    | Some sty ->
      let cty = transl_simple_type env no_row sty in
      (Some cty, Some cty.ctyp_type)
  in
  let priv =
    if sdecl.ptype_private = Private then Private
    else if arity_ok && orig_decl.type_kind <> Type_abstract then
      orig_decl.type_private
    else sdecl.ptype_private
  in
  if
    arity_ok
    && orig_decl.type_kind <> Type_abstract
    && sdecl.ptype_private = Private
  then Loc_report.deprecated sdecl.ptype_loc "spurious use of private";
  let type_kind, type_representation =
    if arity_ok && man <> None then
      (orig_decl.type_kind, orig_decl.type_representation)
    else (Type_abstract, Boxed)
  in
  let decl =
    {
      type_params = params;
      type_arity = List.length params;
      type_kind;
      type_private = priv;
      type_manifest = man;
      type_variance = [];
      type_newtype_level = None;
      type_loc = sdecl.ptype_loc;
      type_attributes = sdecl.ptype_attributes;
      type_immediate = false;
      type_representation;
      type_shape = Unstated;
      type_inlined_types = [];
    }
  in
  (match row_path with
  | None -> ()
  | Some p -> set_fixed_row env sdecl.ptype_loc p decl);
  (match Ctype.closed_type_decl decl with
  | None -> ()
  | Some ty -> raise (Error (sdecl.ptype_loc, Unbound_type_var (ty, decl))));
  let decl =
    {decl with type_shape = Variant_layout.declaration_shape ~env decl}
  in
  check_manifest_annotation ~loc:sdecl.ptype_loc ~env decl;
  let decl = name_recursion sdecl id decl in
  let type_variance =
    compute_variance_decl env true decl
      (add_injectivity (List.map snd sdecl.ptype_params), sdecl.ptype_loc)
  in
  let type_immediate = compute_immediacy env decl in
  let decl = {decl with type_variance; type_immediate} in
  Ctype.end_def ();
  generalize_decl decl;
  {
    typ_id = id;
    typ_name = sdecl.ptype_name;
    typ_params = tparams;
    typ_type = decl;
    typ_cstrs = constraints;
    typ_loc = sdecl.ptype_loc;
    typ_manifest = tman;
    typ_kind = Ttype_abstract;
    typ_private = sdecl.ptype_private;
    typ_attributes = sdecl.ptype_attributes;
  }

(* Approximate a type declaration: just make all types abstract *)

let abstract_type_decl arity =
  let rec make_params n =
    if n <= 0 then [] else Ctype.newvar () :: make_params (n - 1)
  in
  Ctype.begin_def ();
  let decl =
    {
      type_params = make_params arity;
      type_arity = arity;
      type_kind = Type_abstract;
      type_private = Public;
      type_manifest = None;
      type_variance = List.init arity (Fun.const Variance.full);
      type_newtype_level = None;
      type_loc = Location.none;
      type_attributes = [];
      type_immediate = false;
      type_representation = Boxed;
      type_shape = Unstated;
      type_inlined_types = [];
    }
  in
  Ctype.end_def ();
  generalize_decl decl;
  decl

let approx_type_decl sdecl_list =
  List.map
    (fun sdecl ->
      ( Ident.create sdecl.ptype_name.txt,
        abstract_type_decl (List.length sdecl.ptype_params) ))
    sdecl_list

(* Variant of check_abbrev_recursion to check the well-formedness
   conditions on type abbreviations defined within recursive modules. *)

let check_recmod_typedecl env loc recmod_ids path decl =
  (* recmod_ids is the list of recursively-defined module idents.
     (path, decl) is the type declaration to be checked. *)
  let to_check path = List.exists (fun id -> Path.isfree id path) recmod_ids in
  check_well_founded_decl env loc path decl to_check;
  check_recursion env loc path decl to_check

(**** Error report ****)

open Format

let explain_unbound_gen ppf tv tl typ kwd pr =
  try
    let ti = List.find (fun ti -> Ctype.deep_occur tv (typ ti)) tl in
    let ty0 =
      (* Hack to force aliasing when needed *)
      Btype.newgenty (Tobject tv)
    in
    Printtyp.reset_and_mark_loops_list [typ ti; ty0];
    fprintf ppf ".@.@[<hov2>In %s@ %a@;<1 -2>the variable %a is unbound@]" kwd
      pr ti Printtyp.type_expr tv
  with Not_found -> ()

let explain_unbound ppf tv tl typ kwd lab =
  explain_unbound_gen ppf tv tl typ kwd (fun ppf ti ->
      fprintf ppf "%s%a" (lab ti) Printtyp.type_expr (typ ti))

let explain_unbound_single ppf tv ty =
  let trivial ty =
    explain_unbound ppf tv [ty] (fun t -> t) "type" (fun _ -> "")
  in
  match (Ctype.repr ty).desc with
  | Tobject fi ->
    let tl, rv = Ctype.flatten_fields fi in
    if rv == tv then trivial ty
    else
      explain_unbound ppf tv tl
        (fun (f : Ctype.field_info) -> f.f_typ)
        "field"
        (fun (f : Ctype.field_info) -> f.f_name ^ ": ")
  | Tvariant row ->
    let row = Btype.row_repr row in
    if row.row_more == tv then trivial ty
    else
      explain_unbound ppf tv row.row_fields
        (fun (_l, f) ->
          match Btype.row_field_repr f with
          | Rpresent (Some t) -> t
          | Reither (_, [t], _, _) -> t
          | Reither (_, tl, _, _) -> Btype.newgenty (Ttuple tl)
          | _ -> Btype.newgenty (Ttuple []))
        "case"
        (fun (lab, _) -> "`" ^ lab ^ " of ")
  | _ -> trivial ty

let tys_of_constr_args = function
  | Types.Cstr_tuple tl -> tl
  | Types.Cstr_record lbls -> List.map (fun l -> l.Types.ld_type) lbls

let report_error ppf = function
  | Repeated_parameter -> fprintf ppf "A type parameter occurs several times"
  | Duplicate_constructor s -> fprintf ppf "Two constructors are named %s" s
  | Duplicate_label (s, None) ->
    fprintf ppf
      "The field @{<info>%s@} is defined several times in this record. Fields \
       can only be added once to a record."
      s
  | Object_spread_with_record_field field_name ->
    fprintf ppf
      "@[You cannot mix a record field with an object type spread.@\n\
       Remove the record field or change it to an object field (e.g. \"%s\": \
       ...).@]"
      field_name
  | Duplicate_label (s, Some record_name) ->
    fprintf ppf
      "The field @{<info>%s@} is defined several times in the record \
       @{<info>%s@}. Fields can only be added once to a record."
      s record_name
  | Recursive_abbrev s -> fprintf ppf "The type abbreviation %s is cyclic" s
  | Cycle_in_def (s, ty) ->
    Printtyp.reset_and_mark_loops ty;
    fprintf ppf "@[<v>The definition of %s contains a cycle:@ %a@]" s
      Printtyp.type_expr ty
  | Definition_mismatch (ty, errs) ->
    Printtyp.reset_and_mark_loops ty;
    fprintf ppf "@[<v>@[<hov>%s@ %s@;<1 2>%a@]%a@]"
      "This variant or record definition" "does not match that of type"
      Printtyp.type_expr ty
      (Includecore.report_type_mismatch "the original" "this" "definition")
      errs
  | Constraint_failed (ty, ty') ->
    Printtyp.reset_and_mark_loops ty;
    Printtyp.mark_loops ty';
    fprintf ppf "@[%s@ @[<hv>Type@ %a@ should be an instance of@ %a@]@]"
      "Constraints are not satisfied in this type." Printtyp.type_expr ty
      Printtyp.type_expr ty'
  | Parameters_differ (path, ty, ty') ->
    Printtyp.reset_and_mark_loops ty;
    Printtyp.mark_loops ty';
    fprintf ppf "@[<hv>In the definition of %s, type@ %a@ should be@ %a@]"
      (Path.name path) Printtyp.type_expr ty Printtyp.type_expr ty'
  | Inconsistent_constraint (env, trace) ->
    fprintf ppf "The type constraints are not consistent.@.";
    Printtyp.report_unification_error ppf env trace
      (fun ppf -> fprintf ppf "Type")
      (fun ppf -> fprintf ppf "is not compatible with type")
  | Type_clash (env, trace) ->
    Printtyp.report_unification_error ppf env trace
      (function
        | ppf -> fprintf ppf "This type constructor expands to type")
      (function ppf -> fprintf ppf "but is used here with type")
  | Null_arity_external -> fprintf ppf "External identifiers must be functions"
  | Unbound_type_var (ty, decl) -> (
    fprintf ppf "A type variable is unbound in this type declaration";
    let ty = Ctype.repr ty in
    match (decl.type_kind, decl.type_manifest) with
    | Type_variant (tl, _), _ ->
      explain_unbound_gen ppf ty tl
        (fun c ->
          let tl = tys_of_constr_args c.Types.cd_args in
          Btype.newgenty (Ttuple tl))
        "case"
        (fun ppf c ->
          fprintf ppf "%s of %a" (Ident.name c.Types.cd_id)
            Printtyp.constructor_arguments c.Types.cd_args)
    | Type_record (tl, _), _ ->
      explain_unbound ppf ty tl
        (fun l -> l.Types.ld_type)
        "field"
        (fun l -> Ident.name l.Types.ld_id ^ ": ")
    | Type_abstract, Some ty' -> explain_unbound_single ppf ty ty'
    | _ -> ())
  | Unbound_type_var_ext (ty, ext) ->
    fprintf ppf "A type variable is unbound in this extension constructor";
    let args = tys_of_constr_args ext.ext_args in
    explain_unbound ppf ty args (fun c -> c) "type" (fun _ -> "")
  | Cannot_extend_private_type path ->
    fprintf ppf "@[%s@ %a@]" "Cannot extend private type definition"
      Printtyp.path path
  | Not_extensible_type path ->
    fprintf ppf "@[%s@ %a@ %s@]" "Type definition" Printtyp.path path
      "is not extensible"
  | Extension_mismatch (path, errs) ->
    fprintf ppf "@[<v>@[<hov>%s@ %s@;<1 2>%s@]%a@]" "This extension"
      "does not match the definition of type" (Path.name path)
      (Includecore.report_type_mismatch "the type" "this extension" "definition")
      errs
  | Rebind_wrong_type (lid, env, trace) ->
    Printtyp.report_unification_error ppf env trace
      (function
        | ppf ->
          fprintf ppf "The constructor %a@ has type" Printtyp.longident lid)
      (function ppf -> fprintf ppf "but was expected to be of type")
  | Rebind_mismatch (lid, p, p') ->
    fprintf ppf "@[%s@ %a@ %s@ %s@ %s@ %s@ %s@]" "The constructor"
      Printtyp.longident lid "extends type" (Path.name p)
      "whose declaration does not match" "the declaration of type"
      (Path.name p')
  | Rebind_private lid ->
    fprintf ppf "@[%s@ %a@ %s@]" "The constructor" Printtyp.longident lid
      "is private"
  | Bad_variance (n, v1, v2) ->
    let variance (p, n, i) =
      let inj = if i then "injective " else "" in
      match (p, n) with
      | true, true -> inj ^ "invariant"
      | true, false -> inj ^ "covariant"
      | false, true -> inj ^ "contravariant"
      | false, false -> if inj = "" then "unrestricted" else inj
    in
    let suffix n =
      let teen = n mod 100 / 10 = 1 in
      match n mod 10 with
      | 1 when not teen -> "st"
      | 2 when not teen -> "nd"
      | 3 when not teen -> "rd"
      | _ -> "th"
    in
    if n = -1 then
      fprintf ppf "@[%s@ %s@ It"
        "In this definition, a type variable has a variance that"
        "is not reflected by its occurrence in type parameters."
    else if n = -2 then
      fprintf ppf "@[%s@ %s@]"
        "In this definition, a type variable cannot be deduced"
        "from the type parameters."
    else if n = -3 then
      fprintf ppf "@[%s@ %s@ It"
        "In this definition, a type variable has a variance that"
        "cannot be deduced from the type parameters."
    else
      fprintf ppf "@[%s@ %s@ The %d%s type parameter"
        "In this definition, expected parameter" "variances are not satisfied."
        n (suffix n);
    if n <> -2 then
      fprintf ppf " was expected to be %s,@ but it is %s.@]" (variance v2)
        (variance v1)
  | Unavailable_type_constructor p ->
    fprintf ppf "The definition of type %a@ is unavailable" Printtyp.path p
  | Bad_fixed_type r -> fprintf ppf "This fixed type %s" r
  | Varying_anonymous ->
    fprintf ppf "@[%s@ %s@ %s@]" "In this GADT definition,"
      "the variance of some parameter" "cannot be checked"
  | Bad_immediate_attribute ->
    fprintf ppf "@[%s@ %s@]" "Types marked with the immediate attribute must be"
      "non-pointer types like int or bool"
  | Bad_unboxed_attribute msg ->
    fprintf ppf "@[This type cannot be unboxed because@ %s.@]" msg
  | Nonrec_gadt ->
    fprintf ppf
      "@[GADTs require recursive type syntax.@ Define your type using `type \
       rec` instead of `type`.@]"
  | Variant_runtime_representation_mismatch
      (Variant_coercion.VariantError
         {
           is_spread_context;
           error = Variant_coercion.Untagged {left_is_unboxed};
         }) ->
    let other_variant_text =
      if is_spread_context then "the variant where this is spread"
      else "the other variant"
    in
    fprintf ppf "@[%s.@]"
      ("This variant is "
      ^ (if left_is_unboxed then "unboxed" else "not unboxed")
      ^ ", but " ^ other_variant_text
      ^ " is not. Both variants unboxed configuration must match")
  | Variant_runtime_representation_mismatch
      (Variant_coercion.VariantError
         {is_spread_context; error = Variant_coercion.TagName _}) ->
    let other_variant_text =
      if is_spread_context then "the variant where this is spread"
      else "the other variant"
    in
    fprintf ppf "@[%s.@]"
      ("The @tag attribute does not match for this variant and "
     ^ other_variant_text
     ^ ". Both variants must have the same @tag attribute configuration, or no \
        @tag attribute at all")
  | Variant_spread_fail Variant_type_spread.InvalidType ->
    fprintf ppf
      "@[This type is not a valid type to spread. It's only possible to spread \
       other variants.@]"
  | Variant_spread_fail Variant_type_spread.CouldNotFindType ->
    fprintf ppf
      "@[This type could not be found. It's only possible to spread variants \
       that are known as the spread happens. This means for example that you \
       can't spread variants in recursive definitions.@]"
  | Variant_spread_fail Variant_type_spread.HasTypeParams ->
    fprintf ppf "@[Type parameters are not supported in variant type spreads.@]"
  | Variant_spread_fail
      (Variant_type_spread.DuplicateConstructor
         {variant_with_overlapping_constructor; overlapping_constructor_name})
    ->
    fprintf ppf
      "@[Variant %s has a constructor named %s, but a constructor named %s \
       already exists in the variant it's spread into.@ You cannot spread \
       variants with overlapping constructors.@]"
      variant_with_overlapping_constructor overlapping_constructor_name
      overlapping_constructor_name

let () =
  Loc_report.register_error_of_exn (function
    | Error (loc, err) ->
      Some (Loc_report.error_of_printer loc report_error err)
    | _ -> None)
