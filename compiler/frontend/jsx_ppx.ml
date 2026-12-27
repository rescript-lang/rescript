open Ast_mapper
open Asttypes
open Parsetree
open Longident

let get_int ~key fields =
  let value =
    List.find_map
      (fun ({lid; x = expr} : expression record_element) ->
        match lid with
        | {txt = Lident k} when k = key -> (
          match (Ast_payload.unwrap_braces expr).pexp_desc with
          | Pexp_constant (Pconst_integer (value, None)) -> Some value
          | _ -> None)
        | _ -> None)
      fields
  in
  Option.bind value int_of_string_opt

let get_version_expr fields =
  List.find_map
    (fun ({lid; x = expr} : expression record_element) ->
      match lid with
      | {txt = Lident "version"} -> Some expr
      | _ -> None)
    fields

(* The value of a field of [@@jsxConfig] that names a module. The build system
   checks the settings in rescript.json in the same way. *)
let module_path field ({txt; loc} : string loc) =
  if not (Js_config.is_module_path txt) then
    Jsx_common.raise_error ~loc "In @@@@jsxConfig, `%s` %s" field
      (Js_config.invalid_module_path txt);
  txt

let update_config config payload =
  let fields = Ast_payload.record_fields_of_payload payload in
  let module_raw =
    Ast_payload.jsx_config_module payload |> Option.map (module_path "module_")
  in
  let is_generic =
    match module_raw |> Option.map (fun m -> String.lowercase_ascii m) with
    | Some "react" | None -> false
    | Some _ -> true
  in
  (* Only JSX v4 exists. Any other version used to turn the transform off
     silently, so reject it at the version value. *)
  (match get_version_expr fields with
  | Some expr -> (
    match get_int ~key:"version" fields with
    | Some 4 -> config.Jsx_common.version <- 4
    | _ ->
      Jsx_common.raise_error ~loc:expr.pexp_loc
        "Unsupported JSX version. Only `version: 4` is supported.")
  | None -> ());
  if is_generic then config.Jsx_common.version <- 4;
  (match module_raw with
  | None -> ()
  | Some s ->
    config.module_ <- s;
    (* The host elements configured so far belong to the previous module. *)
    config.elements <- None);
  match Ast_payload.jsx_config_elements payload with
  | None -> ()
  | Some elements -> config.elements <- Some (module_path "elements" elements)

let is_jsx_config_attr ((loc, _) : attribute) = loc.txt = "jsxConfig"

let process_config_attribute attribute config =
  if is_jsx_config_attr attribute then update_config config (snd attribute)

let get_mapper ~config =
  let ( expr4,
        module_binding4,
        transform_signature_item4,
        transform_structure_item4 ) =
    Jsx_v4.jsx_mapper ~config
  in

  let expr mapper e =
    match config.version with
    | 4 -> expr4 mapper e
    | _ -> default_mapper.expr mapper e
  in
  let module_binding mapper mb =
    match config.version with
    | 4 -> module_binding4 mapper mb
    | _ -> default_mapper.module_binding mapper mb
  in
  let save_config () =
    {
      config with
      version = config.version;
      module_ = config.module_;
      elements = config.elements;
      has_component = config.has_component;
    }
  in
  let restore_config old_config =
    config.version <- old_config.Jsx_common.version;
    config.module_ <- old_config.module_;
    config.elements <- old_config.elements;
    config.has_component <- old_config.has_component
  in
  let signature mapper items =
    let old_config = save_config () in
    config.has_component <- false;
    let result =
      List.map
        (fun item ->
          (match item.psig_desc with
          | Psig_attribute attr -> process_config_attribute attr config
          | _ -> ());
          let item = default_mapper.signature_item mapper item in
          if config.version = 4 then transform_signature_item4 item else [item])
        items
      |> List.flatten
    in
    restore_config old_config;
    result
  in
  let structure mapper items =
    let old_config = save_config () in
    config.has_component <- false;
    let result =
      List.map
        (fun item ->
          (match item.pstr_desc with
          | Pstr_attribute attr -> process_config_attribute attr config
          | _ -> ());
          let item = default_mapper.structure_item mapper item in
          if config.version = 4 then transform_structure_item4 item else [item])
        items
      |> List.flatten
    in
    restore_config old_config;
    result
  in

  {default_mapper with expr; module_binding; signature; structure}

let rewrite_implementation ~jsx_version ~jsx_module ~jsx_elements
    (code : Parsetree.structure) : Parsetree.structure =
  let config =
    {
      Jsx_common.version = jsx_version;
      module_ = jsx_module;
      elements = jsx_elements;
      nested_modules = [];
      has_component = false;
    }
  in
  let mapper = get_mapper ~config in
  mapper.structure mapper code

let rewrite_signature ~jsx_version ~jsx_module ~jsx_elements
    (code : Parsetree.signature) : Parsetree.signature =
  let config =
    {
      Jsx_common.version = jsx_version;
      module_ = jsx_module;
      elements = jsx_elements;
      nested_modules = [];
      has_component = false;
    }
  in
  let mapper = get_mapper ~config in
  mapper.signature mapper code
