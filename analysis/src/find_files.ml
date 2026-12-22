let if_debug debug name fn v = if debug then Log.log (name ^ ": " ^ fn v)
let ( /+ ) = Filename.concat
let bind f x = Option.bind x f

(* Returns a list of paths, relative to the provided `base` *)
let get_source_directories ~include_dev ~base_dir config =
  let rec handle_item current item =
    match item with
    | `List contents -> List.map (handle_item current) contents |> List.concat
    | `String text -> [current /+ text]
    | `Assoc _ -> (
      let dir =
        item |> Yojson_helpers.get "dir"
        |> bind Yojson_helpers.string_opt
        |> Option.value ~default:"Must specify directory"
      in
      let typ =
        if include_dev then "lib"
        else
          item |> Yojson_helpers.get "type"
          |> bind Yojson_helpers.string_opt
          |> Option.value ~default:"lib"
      in

      if typ = "dev" then []
      else
        match item |> Yojson_helpers.get "subdirs" with
        | None | Some (`Bool false) -> [current /+ dir]
        | Some (`Bool true) ->
          Files.collect_dirs (base_dir /+ current /+ dir)
          |> List.filter (fun name -> name <> Filename.current_dir_name)
          |> List.map (Files.relpath base_dir)
        | Some item -> (current /+ dir) :: handle_item (current /+ dir) item)
    | _ -> failwith "Invalid subdirs entry"
  in
  match config |> Yojson_helpers.get "sources" with
  | None -> []
  | Some item -> handle_item "" item

let is_compiled_implementation = String.ends_with ~suffix:".cmt"
let is_compiled_interface = String.ends_with ~suffix:".cmti"
let is_compiled_file name =
  is_compiled_implementation name || is_compiled_interface name

let is_implementation = String.ends_with ~suffix:Literals.suffix_res
let is_interface = String.ends_with ~suffix:Literals.suffix_resi

let is_source_file name = is_implementation name || is_interface name

let compiled_name_space name =
  String.split_on_char '-' name
  |> List.map String.capitalize_ascii
  |> String.concat ""
  (* Remove underscores??? Whyyy bucklescript, whyyyy *)
  |> String.split_on_char '_'
  |> String.concat ""

let compiled_base_name ~namespace name =
  Filename.chop_extension name
  ^
  match namespace with
  | None -> ""
  | Some n -> "-" ^ compiled_name_space n

let get_name x =
  Filename.basename x |> Filename.chop_extension |> String.capitalize_ascii

let filter_duplicates paths =
  (* Remove .cmt's that have .cmti's *)
  let intfs = Hashtbl.create 100 in
  paths
  |> List.iter (fun path ->
      if is_compiled_interface path then Hashtbl.add intfs (get_name path) true);
  paths
  |> List.filter (fun path ->
      not (is_compiled_implementation path && Hashtbl.mem intfs (get_name path)))

let name_space_to_name n =
  n
  |> Str.split (Str.regexp "[-/@]")
  |> List.map String.capitalize_ascii
  |> String.concat ""

type namespace_config =
  | NamespaceDisabled
  | NamespaceFromPackageName
  | NamespaceExplicit of string

let get_namespace_config config =
  match config |> Yojson_helpers.get "namespace" with
  | None | Some (`Bool false) -> NamespaceDisabled
  | Some (`Bool true) -> NamespaceFromPackageName
  | Some (`String namespace) -> NamespaceExplicit namespace
  | Some _ -> NamespaceDisabled

let get_namespace config =
  match get_namespace_config config with
  | NamespaceDisabled -> None
  | NamespaceExplicit namespace -> Some (name_space_to_name namespace)
  | NamespaceFromPackageName ->
    let from_name =
      config |> Yojson_helpers.get "name" |> bind Yojson_helpers.string_opt
    in
    from_name |> Option.map name_space_to_name

module String_set = Set.Make (String)

let get_public config =
  let public = config |> Yojson_helpers.get "public" in
  match public with
  | None -> None
  | Some public -> (
    match public |> Yojson_helpers.to_list_opt with
    | None -> None
    | Some public ->
      Some
        (public
        |> List.filter_map Yojson_helpers.string_opt
        |> String_set.of_list))

(* Pairs the compiled files in [compiled_directory] with the sources of the same
   name in [source_directory], as the runtime ships them. *)
(* A .cmti pairs with the .resi of the same name, a .cmt with the .res *)
let collect_files ~compiled_directory ~source_directory =
  Files.read_directory compiled_directory
  |> List.filter is_compiled_file
  |> filter_duplicates
  |> List.filter_map (fun path ->
      let suffix =
        if is_compiled_interface path then Literals.suffix_resi
        else Literals.suffix_res
      in
      let res = source_directory /+ (Filename.chop_extension path ^ suffix) in
      if Files.exists res then
        Some
          ( get_name path,
            Shared_types.Impl {cmt = compiled_directory /+ path; res} )
      else None)

(* The build publishes one manifest at the project root, even for nested
   packages. Keep its owner because relative paths are relative to that root. *)
let rec read_sourcedirs_manifest base =
  match Files.read_file (base /+ "lib" /+ "rescript" /+ ".sourcedirs.json") with
  | Some text ->
    Yojson_helpers.from_string_opt text |> Option.map (fun json -> (base, json))
  | None ->
    let parent = Filename.dirname base in
    if parent = base then None else read_sourcedirs_manifest parent

let variant_entries json =
  json
  |> Yojson_helpers.get "module_variants"
  |> bind Yojson_helpers.to_list_opt
  |> Option.value ~default:[]

let manifest_has_variant_families base =
  match read_sourcedirs_manifest base with
  | Some (_, json) -> variant_entries json <> []
  | None -> false

(* Dependency resolution uses the recorded package graph when available and
   otherwise falls back to walking up node_modules. *)
let read_sourcedirs_package_roots base =
  let source_dirs_file = base /+ "lib" /+ "rescript" /+ ".sourcedirs.json" in
  let read_package_entry = function
    | `List [`String name; `String path] ->
      let path = if Filename.is_relative path then base /+ path else path in
      Some (name, path)
    | _ -> None
  in
  match Files.read_file source_dirs_file with
  | None -> []
  | Some text -> (
    match Yojson_helpers.from_string_opt text with
    | None -> []
    | Some json -> (
      match
        json |> Yojson_helpers.get "pkgs" |> bind Yojson_helpers.to_list_opt
      with
      | None -> []
      | Some packages -> packages |> List.filter_map read_package_entry))

let find_package_root ~base ~sourcedirs_package_roots name =
  match List.assoc_opt name sourcedirs_package_roots with
  | Some path when Files.exists path -> Some path
  | _ -> Module_resolution.resolve_node_module_path ~start_path:base name

(* The build publishes authoritative family mappings at the build root, which
   may be an ancestor of a workspace package. Resolve each entry relative to
   the metadata owner, and select only this package's families. *)
let read_variant_families ~metadata_root ~path =
  let read_entry base json =
    let string key =
      Yojson_helpers.get key json |> bind Yojson_helpers.string_opt
    in
    let absolute p = if Filename.is_relative p then base /+ p else p in
    match
      ( string "name",
        string "package_root",
        string "interface",
        string "cmti",
        Yojson_helpers.get "implementations" json
        |> bind Yojson_helpers.to_list_opt )
    with
    | Some name, Some package_root, Some resi, Some cmti, Some members
      when Shared_types.same_source_path path (absolute package_root) ->
      let implementations =
        members
        |> List.filter_map (fun member ->
            match
              ( Yojson_helpers.get "source" member
                |> bind Yojson_helpers.string_opt,
                Yojson_helpers.get "cmt" member
                |> bind Yojson_helpers.string_opt )
            with
            | Some res, Some cmt -> Some (absolute res, absolute cmt)
            | _ -> None)
      in
      if
        implementations = []
        || List.length implementations <> List.length members
      then None
      else
        Some
          ( name,
            Shared_types.VariantFamily
              {resi = absolute resi; cmti = absolute cmti; implementations} )
    | _ -> None
  in
  let read root =
    match read_sourcedirs_manifest root with
    | None -> []
    | Some (owner, json) ->
      variant_entries json |> List.filter_map (read_entry owner)
  in
  (* The consumer manifest is authoritative for built dependencies, including
     symlink targets outside its directory ancestry. An independently built
     package may instead have its own manifest. *)
  match read metadata_root with
  | [] when not (Shared_types.same_source_path metadata_root path) -> read path
  | families -> families

(* returns a list of (absolute path to cmt(i), relative path from base to source file) *)
let find_project_files ~metadata_root ~include_private_variants ~public
    ~namespace ~path ~source_directories ~artifact_dir =
  let dirs =
    source_directories |> List.map (Filename.concat path) |> String_set.of_list
  in
  let files =
    (* Use max_depth to prevent infinite recursion where `rescript` depends on `@rescript/runtime`,
       but `@rescript/runtime` also has `rescript` as a dev dependency *)
    dirs |> String_set.elements
    |> List.map (fun name -> Files.collect ~max_depth:2 name is_source_file)
    |> List.concat |> String_set.of_list
  in
  dirs
  |> if_debug true "Source directories" (fun s ->
      s |> String_set.elements |> List.map Utils.dump_path |> String.concat " ");
  files
  |> if_debug true "Source files" (fun s ->
      s |> String_set.elements |> List.map Utils.dump_path |> String.concat " ");

  let families, files =
    match read_variant_families ~metadata_root ~path with
    | [] -> ([], files)
    | all_families ->
      let source_paths =
        files |> String_set.elements
        |> List.map Shared_types.canonical_source_path
        |> String_set.of_list
      in
      let families =
        all_families
        |> List.filter (fun (_, paths) ->
            Shared_types.get_src paths
            |> List.exists (fun source ->
                String_set.mem
                  (Shared_types.canonical_source_path source)
                  source_paths))
      in
      let variant_sources =
        families
        |> List.concat_map (fun (_, paths) -> Shared_types.get_src paths)
        |> List.map Shared_types.canonical_source_path
        |> String_set.of_list
      in
      let ordinary =
        String_set.filter
          (fun file ->
            not
              (String_set.mem
                 (Shared_types.canonical_source_path file)
                 variant_sources))
          files
      in
      (families, ordinary)
  in
  let interfaces = Hashtbl.create 100 in
  files
  |> String_set.iter (fun path ->
      if is_interface path then Hashtbl.replace interfaces (get_name path) path);

  let normals =
    files |> String_set.elements
    |> List.filter_map (fun file ->
        if is_implementation file then (
          let module_name = get_name file in
          let resi = Hashtbl.find_opt interfaces module_name in
          Hashtbl.remove interfaces module_name;
          (* Compiled files are flat in the artifact directory. *)
          let base = compiled_base_name ~namespace (Filename.basename file) in
          match resi with
          | Some resi ->
            let cmti = (artifact_dir /+ base) ^ ".cmti" in
            let cmt = (artifact_dir /+ base) ^ ".cmt" in
            if Files.exists cmti then
              if Files.exists cmt then
                (* Log.log("Intf and impl " ++ cmti ++ " " ++ cmt) *)
                Some
                  ( module_name,
                    Shared_types.IntfAndImpl {cmti; resi; cmt; res = file} )
              else None
            else (
              (* Log.log("Just intf " ++ cmti) *)
              Log.log
                ("Bad source file (no cmt/cmti/cmi) " ^ (artifact_dir /+ base));
              None)
          | None ->
            let cmt = (artifact_dir /+ base) ^ ".cmt" in
            if Files.exists cmt then Some (module_name, Impl {cmt; res = file})
            else (
              Log.log ("Bad source file (no cmt/cmi) " ^ (artifact_dir /+ base));
              None))
        else None)
  in
  let result =
    families @ normals
    |> List.filter_map (fun (name, paths) ->
        let original_name = name in
        let name =
          match paths with
          | Shared_types.VariantFamily {cmti} -> get_name cmti
          | _ -> (
            match namespace with
            | None -> name
            | Some namespace -> name ^ "-" ^ namespace)
        in
        match (public, paths) with
        | _, Shared_types.VariantFamily _ when include_private_variants ->
          Some (name, paths)
        | Some public, _ ->
          if public |> String_set.mem original_name then Some (name, paths)
          else None
        | None, _ -> Some (name, paths))
  in
  match namespace with
  | None -> result
  | Some namespace ->
    let module_name = name_space_to_name namespace in
    let cmt = (artifact_dir /+ namespace) ^ ".cmt" in
    Log.log ("adding namespace " ^ namespace ^ " : " ^ module_name ^ " : " ^ cmt);
    (module_name, Namespace {cmt}) :: result

let find_dependency_files base config =
  let deps =
    match
      ( config
        |> Yojson_helpers.get "dependencies"
        |> bind Yojson_helpers.to_list_opt,
        config
        |> Yojson_helpers.get "bs-dependencies"
        |> bind Yojson_helpers.to_list_opt )
    with
    | None, None -> []
    | Some deps, None | _, Some deps ->
      deps |> List.filter_map Yojson_helpers.string_opt
  in
  let dev_deps =
    match
      ( config
        |> Yojson_helpers.get "dev-dependencies"
        |> bind Yojson_helpers.to_list_opt,
        config
        |> Yojson_helpers.get "bs-dev-dependencies"
        |> bind Yojson_helpers.to_list_opt )
    with
    | None, None -> []
    | Some dev_deps, None | _, Some dev_deps ->
      dev_deps |> List.filter_map Yojson_helpers.string_opt
  in
  let deps = deps @ dev_deps in
  Log.log ("Dependencies: " ^ String.concat " " deps);
  let sourcedirs_package_roots = read_sourcedirs_package_roots base in
  let dep_files =
    deps
    |> List.map (fun name ->
        let result =
          bind
            (fun path ->
              let rescript_json_path = path /+ "rescript.json" in

              let parse_text text =
                match Yojson_helpers.from_string_opt text with
                | Some inner -> (
                  let namespace = get_namespace inner in
                  let source_directories =
                    get_source_directories ~include_dev:false ~base_dir:path
                      inner
                  in
                  match Build_system.get_artifact_dir path with
                  | None -> None
                  | Some artifact_dir ->
                    let compiled_directories = [artifact_dir] in
                    let project_files =
                      find_project_files ~metadata_root:base
                        ~include_private_variants:false
                        ~public:(get_public inner) ~namespace ~path
                        ~source_directories ~artifact_dir
                    in
                    Some (compiled_directories, project_files))
                | None -> None
              in

              match Files.read_file rescript_json_path with
              | Some text -> parse_text text
              | None -> None)
            (find_package_root ~base ~sourcedirs_package_roots name)
        in

        match result with
        | Some (files, directories) -> (files, directories)
        | None ->
          Log.log ("Skipping nonexistent dependency: " ^ name);
          ([], []))
  in
  match (Build_system.get_stdlib base, Build_system.get_runtime_dir base) with
  | None, _ | _, None -> None
  | Some stdlib_directory, Some runtime_dir ->
    let compiled_directories, project_files =
      let files, directories = List.split dep_files in
      (List.concat files, List.concat directories)
    in
    let all_files =
      project_files
      @ collect_files ~compiled_directory:stdlib_directory
          ~source_directory:runtime_dir
    in
    Some (compiled_directories, all_files)
