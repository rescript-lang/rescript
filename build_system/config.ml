include Config_types

open Config_decode

let namespace_name = function
  | No_namespace -> None
  | Namespace name | Namespace_with_entry {name; entry = _} -> Some name

let namespace_entry = function
  | Namespace_with_entry {name = _; entry} -> Some entry
  | No_namespace | Namespace _ -> None

let namespace_compiler_name = function
  | No_namespace -> None
  | Namespace name -> Some name
  | Namespace_with_entry {name; entry = _} -> Some ("@" ^ name)

let namespaced_module_name namespace module_name =
  match namespace with
  | No_namespace -> module_name
  | Namespace name -> module_name ^ "-" ^ name
  | Namespace_with_entry {name; entry} ->
    if entry = module_name then module_name else module_name ^ "-@" ^ name

let path_in_root root =
  let current = Filename.concat root "rescript.json" in
  if File_util.exists current then current
  else Filename.concat root "bsconfig.json"

let exists_in_root root =
  File_util.exists (Filename.concat root "rescript.json")
  || File_util.exists (Filename.concat root "bsconfig.json")

let canonical_directory path =
  try Some (Platform.canonicalize_path path)
  with Unix.Unix_error ((Unix.ENOENT | Unix.ENOTDIR), _, _) -> None

(* The configured source whose directory holds [directory], an absolute path
   with symlinks resolved, and the path of [directory] below that source's
   directory: "" for the directory itself *)
let source_holding (config : t) directory =
  let comparable = Platform.normalize_path_for_comparison in
  List.find_map
    (fun (source : source) ->
      match canonical_directory (Filename.concat config.root source.dir) with
      | None -> None
      | Some source_directory ->
        let prefix = Filename.concat source_directory "" in
        if comparable directory = comparable source_directory then
          Some (source, "")
        else if
          source.recurse
          && String.starts_with ~prefix:(comparable prefix)
               (comparable directory)
        then
          Some
            ( source,
              String.sub directory (String.length prefix)
                (String.length directory - String.length prefix) )
        else None)
    config.sources

let source_is_dev (config : t) relative_path =
  match
    Filename.concat config.root relative_path
    |> Filename.dirname |> canonical_directory
  with
  | None -> false
  | Some source_parent -> (
    match source_holding config source_parent with
    | Some (source, _) -> source.is_dev
    | None -> false)

(* The path from the package root of the source file [file], an absolute
   path with symlinks resolved, as the build names it: under the directory of
   its configured source as written, which can be a symlink *)
let configured_source_path (config : t) file =
  match source_holding config (Filename.dirname file) with
  | Some (source, below) ->
    let directory =
      if below = "" then source.dir else Filename.concat source.dir below
    in
    Some (Filename.concat directory (Filename.basename file))
  | None -> None

(* Every package in one invocation must use the root project's effective
   compiler options so dependencies expose outputs their consumers can use.
   The compiler relies on the shared package specs to import a JavaScript
   file of another package from beside that package's output
   ([Js_packages_info.file_path]). *)
let with_root_options (config : t) (root_config : t) =
  {
    config with
    package_specs = root_config.package_specs;
    suffix = root_config.suffix;
    jsx_args = root_config.jsx_args;
    source_map_args = root_config.source_map_args;
    source_map_dev = root_config.source_map_dev;
    experimental_args = root_config.experimental_args;
    (* Filename recognition is a package-local setting, not an output option. *)
    module_variants = config.module_variants;
    gentype_args =
      (if config.gentype_args = [] then []
       else
         config.gentype_args
         @ ["-bs-gentype-bsb-project-root"; root_config.root]);
  }

let with_read_errors path f =
  try f () with
  | Sys_error message -> fail_read path (String_util.strip_path path message)
  | Unix.Unix_error (error, _, _) -> fail_read path (Unix.error_message error)

let decode_package_specs path ~suffix fields =
  let package_specs =
    match optional_member "package-specs" fields with
    | None ->
      (* No suffix of its own, so the top-level "suffix" applies. *)
      [{module_format = Esmodule; in_source = true; suffix = None}]
    | Some (`List values) -> List.map (parse_package_spec path) values
    | Some value -> [parse_package_spec path value]
  in
  let seen_package_outputs = Hashtbl.create (List.length package_specs) in
  List.iter
    (fun (spec : package_spec) ->
      let effective_suffix = Option.value spec.suffix ~default:suffix in
      let key = (effective_suffix, spec.in_source) in
      if Hashtbl.mem seen_package_outputs key then
        fail path
          (Printf.sprintf "Duplicate package-spec suffix %S is not allowed."
             effective_suffix);
      Hashtbl.add seen_package_outputs key ())
    package_specs;
  package_specs

let decode_namespace path ~name fields =
  let namespace_entry =
    optional_member "namespace-entry" fields
    |> Option.map (string path "namespace-entry")
  in
  (* The namespace becomes a module, so a name the scanner cannot read as one
     is rejected here instead of producing unusable compiler arguments. *)
  let module_name ~source ~fix namespace =
    if is_module_name namespace then namespace
    else
      fail path
        (Printf.sprintf
           "namespace \"%s\" derived from %s is not a valid module name; set \
            \"namespace\" to a valid module name%s"
           namespace source fix)
  in
  let from_package_name () =
    Ext_namespace.namespace_of_package_name name
    |> module_name
         ~source:(Printf.sprintf "package name \"%s\"" name)
         ~fix:" or rename the package"
  in
  let from_value value namespace =
    module_name
      ~source:(Printf.sprintf "\"namespace\" value \"%s\"" value)
      ~fix:"" namespace
  in
  let namespace_name =
    match optional_member "namespace" fields with
    | None | Some (`Bool false) -> None
    | Some (`Bool true) -> Some (from_package_name ())
    | Some (`String "true") -> Some (from_package_name ())
    | Some (`String value) when is_upper_flat_case value ->
      Some (from_value value value)
    | Some (`String value) when Option.is_some namespace_entry ->
      Some (from_value value (pascal_case value))
    | Some (`String value) ->
      Some (from_value value (Ext_namespace.namespace_of_package_name value))
    | Some _ -> fail path "field \"namespace\" must be a boolean or string"
  in
  match (namespace_entry, namespace_name) with
  | None, None -> No_namespace
  | None, Some name -> Namespace name
  | Some _, None -> fail path "field \"namespace-entry\" requires a namespace"
  | Some entry, Some name -> Namespace_with_entry {name; entry}

let decode_warnings path fields =
  match optional_member "warnings" fields with
  | None -> []
  | Some (`Assoc warning_fields) ->
    reject_duplicate_fields path "warnings" Config_decode.warning_fields
      warning_fields;
    let number =
      match optional_member "number" warning_fields with
      | None -> []
      | Some value -> ["-w"; string path "number" value]
    in
    let error =
      match optional_member "error" warning_fields with
      | Some (`Bool true) -> ["-warn-error"; "A"]
      | Some (`String value) -> ["-warn-error"; value]
      | None | Some (`Bool false) -> []
      | Some _ ->
        fail path "field \"warnings.error\" must be a boolean or string"
    in
    number @ error
  | Some _ -> fail path "field \"warnings\" must be an object"

let decode_jsx path fields =
  match optional_member "jsx" fields with
  | None -> []
  | Some (`Assoc jsx) ->
    reject_duplicate_fields path "jsx" jsx_fields jsx;
    let version =
      match optional_member "version" jsx with
      | None -> []
      | Some (`Int 4) -> ["-bs-jsx"; "4"]
      | Some _ -> fail path "field \"jsx.version\" must be 4"
    in
    let module_ =
      match optional_member "module" jsx with
      | None -> []
      | Some value -> ["-bs-jsx-module"; module_path path "jsx.module" value]
    in
    let elements =
      match optional_member "elements" jsx with
      | None -> []
      | Some value ->
        ["-bs-jsx-elements"; module_path path "jsx.elements" value]
    in
    let preserve =
      match optional_member "preserve" jsx with
      | None | Some (`Bool false) -> []
      | Some (`Bool true) -> ["-bs-jsx-preserve"]
      | Some _ -> fail path "field \"jsx.preserve\" must be a boolean"
    in
    version @ module_ @ elements @ preserve
  | Some _ -> fail path "field \"jsx\" must be an object"

(* Returns the compiler arguments and whether source maps are emitted only for
   development builds. *)
let decode_source_map path fields =
  match optional_member "sourceMap" fields with
  | None -> ([], false)
  | Some (`Bool false) -> (["-bs-source-map"; "false"], false)
  | Some (`Bool true) ->
    fail path
      "sourceMap true is unsupported; use an object with enabled and mode \
       fields or false"
  | Some (`Assoc options) ->
    reject_duplicates path "sourceMap" options;
    let mode =
      match member "mode" options with
      | Some (`String (("linked" | "inline" | "hidden") as value)) -> value
      | None -> fail path "sourceMap is missing field \"mode\""
      | Some _ ->
        fail path "sourceMap.mode must be one of linked, inline, hidden"
    in
    let dev_only =
      match member "enabled" options with
      | Some (`String "always") -> false
      | Some (`String "dev") -> true
      | None -> fail path "sourceMap is missing field \"enabled\""
      | Some _ -> fail path "sourceMap.enabled must be \"always\" or \"dev\""
    in
    let content =
      match optional_member "sourcesContent" options with
      | None -> []
      | Some (`Bool value) ->
        ["-bs-source-map-sources-content"; string_of_bool value]
      | Some _ ->
        fail path "field \"sourceMap.sourcesContent\" must be a boolean"
    in
    let root =
      match optional_member "sourceRoot" options with
      | None -> []
      | Some value ->
        ["-bs-source-map-root"; string path "sourceMap.sourceRoot" value]
    in
    (["-bs-source-map"; mode] @ content @ root, dev_only)
  | Some _ -> fail path "field \"sourceMap\" must be false or an object"

let decode_experimental_features path fields =
  match optional_member "experimental-features" fields with
  | None -> []
  | Some (`Assoc features) ->
    reject_duplicates path "experimental-features" features;
    features
    |> List.concat_map (fun (name, value) ->
        if name <> "LetUnwrap" then
          fail path
            (Printf.sprintf
               "Unknown experimental feature '%s'. Available features: \
                LetUnwrap"
               name);
        match value with
        | `Bool true -> ["-enable-experimental"; name]
        | `Bool false -> []
        | _ ->
          fail path
            "experimental-features: invalid type: feature values must be \
             booleans")
  | Some _ ->
    fail path
      "Could not read rescript.json: experimental-features: invalid type: \
       expected an object"

let decode_js_post_build path fields =
  match optional_member "js-post-build" fields with
  | None -> None
  | Some (`Assoc fields) -> (
    reject_duplicate_fields path "js-post-build" js_post_build_fields fields;
    match member "cmd" fields with
    | Some value -> Some (string path "js-post-build.cmd" value)
    | None -> fail path "field \"js-post-build\" is missing \"cmd\"")
  | Some _ -> fail path "field \"js-post-build\" must be an object"

let decode_features path fields =
  match optional_member "features" fields with
  | None -> []
  | Some (`Assoc values) ->
    reject_duplicates path "features" values;
    List.map (fun (name, value) -> (name, strings path "features" value)) values
  | Some _ -> fail path "field \"features\" must be an object"

let deprecation_diagnostics path ~name fields =
  let deprecated =
    (if Filename.basename path = "bsconfig.json" then
       ["  - filename 'bsconfig.json' — rename to 'rescript.json'"]
     else [])
    @ (deprecated_field_aliases
      |> List.filter_map (fun (field, replacement) ->
          if Option.is_some (member field fields) then
            Some
              (Printf.sprintf "  - field '%s' — use '%s' instead" field
                 replacement)
          else None))
    @
    match member "package-specs" fields with
    | Some value ->
      [
        ("cjs", "  - module 'cjs' in package-specs — use 'commonjs' instead");
        ("es6", "  - module 'es6' in package-specs — use 'esmodule' instead");
      ]
      |> List.filter_map (fun (alias, message) ->
          if package_specs_use_alias alias value then Some message else None)
    | None -> []
  in
  if deprecated = [] then []
  else
    [
      Printf.sprintf
        "\n\
         warning: package '%s' uses deprecated config (support will be removed \
         in a future version):\n\
         %s"
        name
        (String.concat "\n" deprecated);
    ]

let load path =
  let root =
    with_read_errors path (fun () ->
        Platform.canonicalize_path (Filename.dirname path))
  in
  let path = Filename.concat root (Filename.basename path) in
  let contents =
    with_read_errors path (fun () ->
        if (Unix.stat path).Unix.st_kind = Unix.S_DIR then
          fail_read path (Unix.error_message Unix.EISDIR);
        File_util.read_file path)
  in
  (match Strict_json.check contents with
  | Ok () -> ()
  | Error {line; column; message} ->
    raise
      (Error
         (Printf.sprintf "%s:%d:%d: invalid JSON: %s" path line column message)));
  let json =
    try Yojson.Safe.from_string contents
    with Yojson.Json_error message -> fail path ("invalid JSON: " ^ message)
  in
  let fields =
    match json with
    | `Assoc fields -> fields
    | _ -> fail path "rescript.json must contain a JSON object"
  in
  reject_duplicate_fields path "configuration" configuration_fields fields;
  let name =
    match member "name" fields with
    | Some value -> string path "name" value
    | None -> fail path "missing required field \"name\""
  in
  let configured_suffix =
    optional_member "suffix" fields |> Option.map (string path "suffix")
  in
  let suffix = Option.value configured_suffix ~default:".js" in
  let package_specs = decode_package_specs path ~suffix fields in
  let namespace = decode_namespace path ~name fields in
  let compiler_flags =
    match (member "compiler-flags" fields, member "bsc-flags" fields) with
    | Some _, Some _ ->
      fail path "fields \"compiler-flags\" and \"bsc-flags\" cannot both be set"
    | Some `Null, None | None, Some `Null -> []
    | Some value, None -> compiler_flags path "compiler-flags" value
    | None, Some value -> compiler_flags path "bsc-flags" value
    | None, None -> []
  in
  let warning_flags = decode_warnings path fields in
  let ppx_flags =
    match optional_member "ppx-flags" fields with
    | None -> []
    | Some (`List values) ->
      List.map
        (function
          | `String value -> [value]
          | `List values -> List.map (string path "ppx-flags") values
          | _ ->
            fail path "field \"ppx-flags\" entries must be strings or arrays")
        values
    | Some _ -> fail path "field \"ppx-flags\" must be an array"
  in
  let jsx_args = decode_jsx path fields in
  let source_map_args, source_map_dev = decode_source_map path fields in
  let experimental_args = decode_experimental_features path fields in
  let sources_defined = Option.is_some (optional_member "sources" fields) in
  let sources = parse_sources path fields in
  let dependencies =
    dependency_alias path "dependencies" "bs-dependencies" fields
  in
  let dev_dependencies =
    dependency_alias path "dev-dependencies" "bs-dev-dependencies" fields
  in
  let gentype_args =
    match optional_member "gentypeconfig" fields with
    | None -> []
    | Some value ->
      gentype_args path configured_suffix
        (member "package-specs" fields)
        dependencies value
  in
  let js_post_build = decode_js_post_build path fields in
  let allowed_dependents =
    optional_member "allowed-dependents" fields
    |> Option.map (strings path "allowed-dependents")
  in
  let features = decode_features path fields in
  let module_variants = decode_module_variants path fields in
  let deprecation_diagnostics = deprecation_diagnostics path ~name fields in
  let diagnostics =
    deprecation_diagnostics
    @ (Config_decode.unsupported_fields fields
      |> List.map (fun field ->
          Printf.sprintf
            "warning: the field '%s' found in the package config of '%s' is \
             not supported by the ReScript build system."
            field name))
    @ (unknown_fields fields
      |> List.map (fun field ->
          Printf.sprintf
            "warning: unknown field '%s' found in the package config of '%s'. \
             This option will be ignored."
            field name))
  in
  {
    path;
    root;
    file_hash = Digest.string contents |> Digest.to_hex;
    name;
    sources;
    sources_defined;
    dependencies;
    dev_dependencies;
    compiler_flags;
    package_specs;
    suffix;
    namespace;
    features;
    module_variants;
    warning_flags;
    ppx_flags;
    jsx_args;
    source_map_args;
    source_map_dev;
    experimental_args;
    gentype_args;
    js_post_build;
    allowed_dependents;
    deprecation_diagnostics;
    diagnostics;
  }

let load_root root = load (path_in_root root)

let package_spec_suffix (config : t) (spec : package_spec) =
  Option.value spec.suffix ~default:config.suffix
let module_format_name = function
  | Esmodule -> "esmodule"
  | Commonjs -> "commonjs"

(* The endings JavaScript tools know. [.jsx] is for [jsx.preserve]. *)
let suffix_endings = [".js"; ".mjs"; ".cjs"; ".jsx"]

(* It is appended to the name of the module, so it starts with a separator. *)
let is_valid_suffix suffix =
  suffix <> ""
  && String.contains ".-_" suffix.[0]
  && String.for_all
       (function
         | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '-' | '_' | '.' -> true
         | _ -> false)
       suffix
  && List.exists
       (fun ending -> String.ends_with ~suffix:ending suffix)
       suffix_endings

let check_outputs (config : t) =
  if config.package_specs = [] then
    fail config.path
      "field \"package-specs\" must not be empty: no JavaScript would be \
       written";
  List.iter
    (fun spec ->
      let suffix = package_spec_suffix config spec in
      if not (is_valid_suffix suffix) then
        fail config.path
          (Printf.sprintf
             "field \"suffix\" must start with \".\", \"-\" or \"_\" and end \
              in .js, .mjs, .cjs or .jsx, but it is %S"
             suffix))
    config.package_specs
