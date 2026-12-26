let source_triggered_ppxes =
  [
    (["graphql-ppx"; "graphql_ppx"], "%graphql");
    (["spice"], "@spice");
    (["rescript-relay"], "%relay");
    (["re-formality"], "%form");
    (["rescript-schema-ppx"; "sury-ppx"], "@schema");
  ]

let ppx_is_enabled ~bisect_enabled flag contents =
  if String_util.contains flag "bisect" then bisect_enabled
  else
    List.for_all
      (fun (names, marker) ->
        (not (List.exists (fun name -> String_util.contains flag name) names))
        || String_util.contains contents marker)
      source_triggered_ppxes

let filter_ppx_flags ?bisect_enabled flags contents =
  let bisect_enabled =
    Option.value bisect_enabled
      ~default:(Option.is_some (Sys.getenv_opt "BISECT_ENABLE"))
  in
  List.filter
    (function
      | [] -> false
      | flag :: _ -> ppx_is_enabled ~bisect_enabled flag contents)
    flags

let source_map_args (config : Config.t) ~watch =
  if config.source_map_dev && not watch then ["-bs-source-map"; "false"]
  else config.source_map_args

let parser_flags ?(ppx_flags = []) (config : Config.t) =
  let ppx_args =
    ppx_flags
    |> List.concat_map (function
      | [] -> []
      | flag :: arguments ->
        let executable =
          (* A path starting with a dot names a file in the package itself;
             bsc runs the PPX from lib/rescript. *)
          if String.starts_with ~prefix:"." flag then
            Filename.concat config.root flag
          else
            match Project_context.dependency_path config.root flag with
            | Some path -> path
            | None -> flag
        in
        ["-ppx"; String.concat " " (executable :: arguments)])
  in
  ppx_args @ config.jsx_args @ config.experimental_args @ config.warning_flags
  @ config.compiler_flags

let compiler_flags ~watch (config : Config.t) =
  config.jsx_args
  @ source_map_args config ~watch
  @ config.compiler_flags @ config.warning_flags @ config.gentype_args
  @ config.experimental_args

let with_local_warning_policy ~is_local (config : Config.t) =
  if is_local then config else {config with warning_flags = []}

type target =
  | Ordinary
  | Contract
  | Variant of {logical_source: string; label: string option}

let target_for_source (module_ : Source.module_) ~source_kind path =
  match (module_.kind, source_kind) with
  | Source.Ordinary _, _ -> Ordinary
  | Variant_family _, Source.Interface -> Contract
  | Variant_family _, Source.Implementation ->
    let member =
      List.find
        (fun (member : Source.variant_implementation) -> member.path = path)
        (Source.implementations module_)
    in
    Variant
      {
        logical_source = Source.logical_source_path module_;
        label = member.label;
      }

let asset_prefix config target path =
  match target with
  | Ordinary | Contract -> Source.compiler_asset_basename config path
  | Variant {logical_source; label} ->
    Filename.concat
      (Source.variant_artifact_dir label)
      (Source.compiler_asset_basename config logical_source)

let package_output ?label (config : Config.t) path (spec : Config.package_spec)
    =
  let output_dir = Build_artifacts.relative_output_directory path spec in
  Printf.sprintf "%s:%s:%s"
    (Config.module_format_name spec.module_format)
    output_dir
    (Option.fold ~none:"" ~some:(fun label -> "." ^ label) label
    ^ Config.package_spec_suffix config spec)

let gentype_dependency_args_from_paths (config : Config.t) dependencies =
  if config.gentype_args = [] then []
  else
    let paths = Hashtbl.create (List.length dependencies) in
    List.iter
      (fun ((dependency : Config.dependency), path) ->
        Hashtbl.replace paths dependency.name path)
      dependencies;
    config.dependencies
    |> List.concat_map (fun (dependency : Config.dependency) ->
        match Hashtbl.find_opt paths dependency.name with
        | None -> []
        | Some path -> ["-bs-gentype-dep-path"; dependency.name ^ "=" ^ path])

let namespace_args (config : Config.t) module_name =
  match config.namespace with
  | Config.No_namespace -> []
  | Config.Namespace namespace -> ["-bs-ns"; namespace]
  | Config.Namespace_with_entry {name; entry} ->
    if entry = module_name then ["-open"; "@" ^ name]
    else ["-bs-ns"; "@" ^ name]

let parser_arguments ~(config : Config.t) ~contents ~path =
  parser_flags ~ppx_flags:(filter_ppx_flags config.ppx_flags contents) config
  @ [
      "-absname";
      "-bs-ast";
      "-o";
      Source.ast_path path;
      Filename.concat
        (Filename.concat Filename.parent_dir_name Filename.parent_dir_name)
        path;
    ]

let compiler_common_arguments ~project_root ~(config : Config.t) ~runtime
    ~dependency_dirs ~watch ~gentype_dependency_args =
  ["-I"; Filename.current_dir_name]
  @ ["-runtime-path"; runtime]
  @ List.concat_map (fun directory -> ["-I"; directory]) dependency_dirs
  @ compiler_flags ~watch config
  @ gentype_dependency_args
  @ ["-bs-package-name"; config.name; "-bs-project-root"; project_root]

let compiler_arguments_for_target ~(config : Config.t) ~common_args ~target
    ~module_name ~source_kind ~has_interface ~path =
  let interface_args =
    match source_kind with
    | Source.Implementation when has_interface -> ["-bs-read-cmi"]
    | Source.Implementation | Source.Interface -> []
  in
  let output_args =
    match (target, source_kind) with
    | Ordinary, Source.Interface -> []
    | (Ordinary | Contract), _ ->
      List.concat_map
        (fun spec -> ["-bs-package-output"; package_output config path spec])
        config.package_specs
    | Variant {label; logical_source = _}, _ ->
      List.concat_map
        (fun spec ->
          ["-bs-package-output"; package_output ?label config path spec])
        config.package_specs
  in
  (* The artifact directory is flat, so the compiler does not see where in
     the package the source is. A relative @module path of an @instanceOf
     type is read from there, in an interface as in an implementation. *)
  let common_args =
    match target with
    | Variant _ -> List.filter (( <> ) "-bs-gentype") common_args
    | Ordinary | Contract -> common_args
  in
  let target_args =
    match target with
    | Ordinary -> []
    | Contract -> ["-bs-variant-interface"]
    | Variant _ -> ["-o"; asset_prefix config target path ^ ".cmj"]
  in
  namespace_args config module_name
  @ interface_args @ common_args @ target_args
  @ ["-bs-source-dir"; Filename.dirname path]
  @ output_args
  @ [Source.ast_path path]

let compiler_arguments_with_common ~config ~common_args ~module_name
    ~source_kind ~has_interface ~path =
  compiler_arguments_for_target ~config ~common_args ~target:Ordinary
    ~module_name ~source_kind ~has_interface ~path

let compiler_arguments ~project_root ~(config : Config.t) ~runtime
    ~dependency_dirs ~module_name ~source_kind ~has_interface ~watch
    ~gentype_dependency_args ~path =
  compiler_arguments_with_common ~config
    ~common_args:
      (compiler_common_arguments ~project_root ~config ~runtime ~dependency_dirs
         ~watch ~gentype_dependency_args)
    ~module_name ~source_kind ~has_interface ~path
