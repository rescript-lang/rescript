open Types
open Format

type error =
  | Invalid_type
  | Requires_type_annotation of string
  | Not_record of Longident.t
  | Field_not_optional of string list * Longident.t
  | Field_missing of string list * Longident.t
  | Extra_field of string * Longident.t
  | Field_runtime_name_mismatch of {
      field: string;
      rest_type: Longident.t;
      source_runtime_name: string;
      rest_runtime_name: string;
    }
  | Unboxed_record
  | Array_record
  | Mutable_source_record

exception Error of Location.t * Env.t * error

type source_field = {
  source_name: string;
  source_runtime_name: string;
  source_type: type_expr;
}

let raise_error loc env err = raise (Error (loc, env, err))

let runtime_label_declaration_name = Record_runtime.declaration_name

let extract_instantiated_concrete_typedecl ~unify_pat_types env loc ty =
  let _, _, decl = Ctype.extract_concrete_typedecl env ty in
  let decl = Ctype.instance_declaration decl in
  let args =
    match Ctype.expand_head env ty with
    | {desc = Tconstr (_, args, _)} -> args
    | _ -> assert false
  in
  List.iter2
    (fun param arg -> unify_pat_types loc env param arg)
    decl.type_params args;
  decl

let type_args_from_annotation ~env ~pattern_force
    ~(rest_type_lid : Longident.t Location.loc) rest_decl rest_type_args_syntax
    =
  match rest_type_args_syntax with
  | [] -> List.map (fun _ -> Ctype.newvar ()) rest_decl.type_params
  | args ->
    let n_args = List.length args in
    let n_params = List.length rest_decl.type_params in
    if n_args <> n_params then
      raise
        (Typetexp.Error
           ( rest_type_lid.loc,
             env,
             Typetexp.Type_arity_mismatch (rest_type_lid.txt, n_params, n_args)
           ));
    List.map
      (fun sty ->
        let cty, force = Typetexp.transl_simple_type_delayed env sty in
        pattern_force := force :: !pattern_force;
        cty.ctyp_type)
      args

let source_fields_of_decl (fields : label_declaration list) =
  List.map
    (fun (field : label_declaration) ->
      {
        source_name = Ident.name field.ld_id;
        source_runtime_name = runtime_label_declaration_name field;
        source_type = field.ld_type;
      })
    fields

let source_fields_and_repr ~env ~loc decl =
  match decl.type_kind with
  | Type_record (_, Record_unboxed _) -> raise_error loc env Unboxed_record
  | Type_record (fields, repr) ->
    if
      List.exists
        (fun (field : label_declaration) -> field.ld_mutable = Mutable)
        fields
    then raise_error loc env Mutable_source_record;
    (source_fields_of_decl fields, repr)
  | _ -> assert false

let resolve_source_record ~env ~unify_pat_types ~loc ~record_ty
    ~(rest_type_lid : Longident.t Location.loc) ~rest_type_expr ~rest_decl =
  match
    try
      Some
        (extract_instantiated_concrete_typedecl ~unify_pat_types env loc
           record_ty)
    with Not_found -> None
  with
  | Some source_decl -> source_fields_and_repr ~env ~loc source_decl
  | None ->
    unify_pat_types rest_type_lid.loc env record_ty rest_type_expr;
    source_fields_and_repr ~env ~loc:rest_type_lid.loc rest_decl

let runtime_excluded_labels ~explicit_runtime_labels source_repr =
  match source_repr with
  | Record_inlined {representation; _} -> (
    match Variant_runtime.representation representation with
    | Block (Tagged {tag_name}) ->
      let tag_name =
        Option.value tag_name ~default:Variant_runtime.default_tag_name
      in
      if List.mem tag_name explicit_runtime_labels then explicit_runtime_labels
      else tag_name :: explicit_runtime_labels
    | Constant _ | Block _ -> explicit_runtime_labels)
  | _ -> explicit_runtime_labels

(* Type a record-rest pattern by resolving its annotation, checking that the
   rest record can be formed from the source record, and returning the typed
   rest binding plus the runtime labels to remove from the generated object. *)
let type_record_pat_rest ~env ~pattern_force ~loc ~record_ty ~lbl_pat_list ~rest
    ~enter_variable ~unify_pat_types ~check_not_private =
  let rest_type_lid, rest_type_args_syntax =
    match rest.Parsetree.rest_type with
    | None ->
      raise_error rest.rest_loc env
        (Requires_type_annotation rest.rest_name.txt)
    | Some {ptyp_desc = Ptyp_constr (lid, type_args); _} -> (lid, type_args)
    | Some _ -> raise_error rest.rest_loc env Invalid_type
  in
  let rest_path, rest_annotation_decl =
    Typetexp.find_type env rest_type_lid.loc rest_type_lid.txt
  in
  let rest_annotation_decl = Ctype.instance_declaration rest_annotation_decl in
  let rest_type_args =
    type_args_from_annotation ~env ~pattern_force ~rest_type_lid
      rest_annotation_decl rest_type_args_syntax
  in
  let rest_type_expr =
    Btype.newgenty (Tconstr (rest_path, rest_type_args, ref Mnil))
  in
  check_not_private rest_type_lid.loc rest_type_expr rest_annotation_decl;
  List.iter2
    (fun param arg -> unify_pat_types rest_type_lid.loc env param arg)
    rest_annotation_decl.type_params rest_type_args;
  let rest_decl, rest_labels =
    match
      try
        Some
          (extract_instantiated_concrete_typedecl ~unify_pat_types env
             rest_type_lid.loc rest_type_expr)
      with Not_found -> None
    with
    | Some rest_decl -> (
      check_not_private rest_type_lid.loc rest_type_expr rest_decl;
      match rest_decl.type_kind with
      | Type_record (_, Record_unboxed _) ->
        raise_error rest_type_lid.loc env Unboxed_record
      (* the rest is an object spread, which can't produce an array *)
      | Type_record (_, Record_array) ->
        raise_error rest_type_lid.loc env Array_record
      | Type_record (labels, _) -> (rest_decl, labels)
      | _ -> raise_error rest_type_lid.loc env (Not_record rest_type_lid.txt))
    | None -> raise_error rest_type_lid.loc env (Not_record rest_type_lid.txt)
  in
  let explicit_fields =
    List.map (fun (_, label, _, _) -> label.lbl_name) lbl_pat_list
  in
  let explicit_runtime_labels =
    List.map
      (fun (_, (label : Types.label_description), _, _) ->
        label.lbl_runtime_name)
      lbl_pat_list
  in
  let explicit_optional_fields =
    List.filter_map
      (fun (_, label, _, optional) ->
        if optional then Some label.lbl_name else None)
      lbl_pat_list
  in
  let rest_field_names =
    List.map (fun label -> Ident.name label.ld_id) rest_labels
  in
  let source_fields, source_repr =
    resolve_source_record ~env ~unify_pat_types ~loc ~record_ty ~rest_type_lid
      ~rest_type_expr ~rest_decl
  in
  let overlapping_fields =
    List.filter
      (fun rest_field -> List.mem rest_field explicit_fields)
      rest_field_names
  in
  let non_optional_overlapping_fields =
    List.filter
      (fun rest_field -> not (List.mem rest_field explicit_optional_fields))
      overlapping_fields
  in
  if non_optional_overlapping_fields <> [] then
    raise_error rest.rest_loc env
      (Field_not_optional (non_optional_overlapping_fields, rest_type_lid.txt))
  else if overlapping_fields <> [] then
    Loc_report.prerr_warning rest.rest_loc
      (Warnings.Bs_record_rest_optional_overlap overlapping_fields);
  let missing =
    List.filter_map
      (fun field ->
        if
          (not (List.mem field.source_name explicit_fields))
          && not (List.mem field.source_name rest_field_names)
        then Some field.source_name
        else None)
      source_fields
  in
  if missing <> [] then
    raise_error rest.rest_loc env (Field_missing (missing, rest_type_lid.txt));
  List.iter
    (fun (rest_label : label_declaration) ->
      let rest_field = Ident.name rest_label.ld_id in
      let rest_runtime_name = runtime_label_declaration_name rest_label in
      match
        List.find_opt
          (fun field -> field.source_name = rest_field)
          source_fields
      with
      | None ->
        raise_error rest_type_lid.loc env
          (Extra_field (rest_field, rest_type_lid.txt))
      | Some source_field ->
        if source_field.source_runtime_name <> rest_runtime_name then
          raise_error rest_type_lid.loc env
            (Field_runtime_name_mismatch
               {
                 field = rest_field;
                 rest_type = rest_type_lid.txt;
                 source_runtime_name = source_field.source_runtime_name;
                 rest_runtime_name;
               });
        unify_pat_types rest_type_lid.loc env rest_label.ld_type
          source_field.source_type)
    rest_labels;
  let rest_ident = enter_variable rest.rest_loc rest.rest_name rest_type_expr in
  {
    Typedtree.rest_ident;
    rest_name = rest.rest_name;
    rest_type = rest_type_expr;
    excluded_runtime_labels =
      runtime_excluded_labels ~explicit_runtime_labels source_repr;
  }

let report_error ppf = function
  | Invalid_type ->
    fprintf ppf "Record rest pattern must have the form: ...Type.t as name"
  | Requires_type_annotation name ->
    fprintf ppf
      "Record rest pattern `...%s` requires a type annotation. Use `...Type.t \
       as %s`."
      name name
  | Not_record lid ->
    fprintf ppf
      "Type %a is not a record type and cannot be used as a record rest \
       pattern."
      Printtyp.longident lid
  | Field_not_optional (fields, lid) -> (
    let field_list =
      fields |> List.map (fun field -> "\n- " ^ field) |> String.concat ""
    in
    match fields with
    | [_] ->
      fprintf ppf
        "The following field appears in both the explicit pattern and the rest \
         type `%a`:%s\n\n\
         This is not type-safe because the field would always be absent from \
         the rest value. Remove it from the rest type, or match it as optional \
         if absence is intended."
        Printtyp.longident lid field_list
    | _ ->
      fprintf ppf
        "The following fields appear in both the explicit pattern and the rest \
         type `%a`:%s\n\n\
         This is not type-safe because these fields would always be absent \
         from the rest value. Remove them from the rest type, or match them as \
         optional if absence is intended."
        Printtyp.longident lid field_list)
  | Field_missing (fields, lid) -> (
    let field_list =
      fields |> List.map (fun field -> "\n- " ^ field) |> String.concat ""
    in
    match fields with
    | [_] ->
      fprintf ppf
        "The following field is not part of the rest type `%a`:%s\n\n\
         List this field in the record pattern before the spread so it's not \
         present in the rest record."
        Printtyp.longident lid field_list
    | _ ->
      fprintf ppf
        "The following fields are not part of the rest type `%a`:%s\n\n\
         List these fields in the record pattern before the spread so they're \
         not present in the rest record."
        Printtyp.longident lid field_list)
  | Extra_field (field, lid) ->
    fprintf ppf
      "Field `%s` in the rest type `%a` does not exist in the source record \
       type."
      field Printtyp.longident lid
  | Field_runtime_name_mismatch
      {field; rest_type; source_runtime_name; rest_runtime_name} ->
    fprintf ppf
      "Field `%s` in the rest type `%a` has runtime representation `%s`, but \
       in the source record type it is `%s`. Runtime representations must \
       match."
      field Printtyp.longident rest_type rest_runtime_name source_runtime_name
  | Unboxed_record ->
    fprintf ppf "Record rest patterns cannot be used with unboxed record types."
  | Array_record ->
    fprintf ppf
      "The rest of a record pattern cannot have a record type represented as \
       an array (fields with the runtime names \"0\", \"1\", ...)."
  | Mutable_source_record ->
    fprintf ppf
      "Record rest patterns cannot be used on records with mutable fields."
