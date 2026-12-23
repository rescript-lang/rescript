(* Ordinary artifacts are at the build root; variant bodies use known
   private subdirectories. Keep the existing v2 relative-path convention. *)
let scan_json (build_root, scan_dirs) =
  `Assoc
    [
      ("also_scan_build_root", `Bool true);
      ("build_root", `String build_root);
      ("scan_dirs", `List (List.map (fun path -> `String path) scan_dirs));
    ]

let write ~root ~dirs ~packages ~build_roots ~families =
  let path =
    Filename.concat (Build_artifacts.artifact_dir root) ".sourcedirs.json"
  in
  File_util.ensure_dir (Filename.dirname path);
  let json =
    `Assoc
      ([
         ("cmt_scan", `List (List.map scan_json build_roots));
         ("dirs", `List (List.map (fun path -> `String path) dirs));
         ("generated", `List []);
         ( "pkgs",
           `List
             (List.map
                (fun (name, path) -> `List [`String name; `String path])
                packages) );
         ("version", `Int 2);
       ]
      @ if families = [] then [] else [("module_variants", `List families)])
  in
  File_util.write_file_atomic ~ensure_parent:false path
    (Yojson.Safe.to_string json)

let write_build ~(root_config : Config.t) session =
  let packages =
    Build_session.package_plan_values session
    |> List.of_seq
    |> List.sort (fun (left : Package_plan.t) right ->
        String.compare left.root right.root)
  in
  packages
  |> List.iter (fun package ->
      if package.Package_plan.root <> root_config.root then
        File_util.remove_file
          (Filename.concat
             (Build_artifacts.artifact_dir package.root)
             ".sourcedirs.json"));
  let local_packages =
    List.filter (fun package -> package.Package_plan.is_local) packages
  in
  let source_directories package =
    package.Package_plan.modules
    |> List.map (fun module_ ->
        Filename.dirname (Source.logical_source_path module_))
    |> List.sort_uniq String.compare
  in
  let relative_package_root package =
    if package.Package_plan.root = root_config.root then ""
    else Project_context.relative_to root_config.root package.root
  in
  let dirs =
    local_packages
    |> List.concat_map (fun package ->
        let relative_root = relative_package_root package in
        source_directories package
        |> List.map (fun directory ->
            if relative_root = "" then directory
            else Filename.concat relative_root directory))
    |> List.sort_uniq String.compare
  in
  let package_roots = Hashtbl.create 16 in
  local_packages
  |> List.iter (fun package ->
      package.Package_plan.dependencies
      |> List.iter (fun dependency ->
          Hashtbl.replace package_roots dependency.Package_plan.declaration.name
            dependency.directory));
  let package_roots =
    Hashtbl.to_seq package_roots
    |> List.of_seq
    |> List.sort (fun (left, _) (right, _) -> String.compare left right)
  in
  let build_roots =
    local_packages
    |> List.map (fun package ->
        let scan_dirs =
          if package.Package_plan.compile_config.module_variants = [] then []
          else
            package.modules
            |> List.filter Source.is_variant_family
            |> List.concat_map Source.implementations
            |> List.map (fun (member : Source.variant_implementation) ->
                Source.variant_artifact_dir member.label)
            |> List.sort_uniq String.compare
        in
        (Build_artifacts.artifact_dir (relative_package_root package), scan_dirs))
    |> List.sort (fun (left, _) (right, _) -> String.compare left right)
  in
  (* Paths are relative to the project root, like the source directories and
     build roots above. Explicit labels (including a genuine null fallback)
     are not a preference order. *)
  let families =
    packages
    |> List.filter (fun package ->
        package.Package_plan.compile_config.module_variants <> [])
    |> List.concat_map (fun package ->
        let relative_root =
          if package.Package_plan.root = root_config.root then ""
          else
            Project_context.relative_or_absolute ~root:root_config.root
              package.root
        in
        let relative path =
          if relative_root = "" then path
          else Filename.concat relative_root path
        in
        let artifact_root = Build_artifacts.artifact_dir relative_root in
        package.Package_plan.modules
        |> List.filter_map (fun module_ ->
            match module_.Source.kind with
            | Source.Ordinary _ -> None
            | Source.Variant_family {interface; implementations} ->
              let base =
                Source.compiler_asset_basename package.compile_config interface
              in
              let shared = Filename.concat artifact_root base in
              Some
                (`Assoc
                   [
                     ("name", `String module_.name);
                     ( "package_root",
                       `String
                         (if relative_root = "" then "." else relative_root) );
                     ("interface", `String (relative interface));
                     ("cmi", `String (shared ^ ".cmi"));
                     ("cmti", `String (shared ^ ".cmti"));
                     ("cmj", `String (shared ^ ".cmj"));
                     ( "implementations",
                       `List
                         (List.map
                            (fun (member : Source.variant_implementation) ->
                              let private_base =
                                Filename.concat
                                  (Filename.concat artifact_root
                                     (Source.variant_artifact_dir member.label))
                                  base
                              in
                              `Assoc
                                [
                                  ("source", `String (relative member.path));
                                  ( "label",
                                    match member.label with
                                    | None -> `Null
                                    | Some label -> `String label );
                                  ("cmt", `String (private_base ^ ".cmt"));
                                  ("cmj", `String (private_base ^ ".cmj"));
                                ])
                            implementations) );
                   ])))
  in
  write ~root:root_config.root ~dirs ~packages:package_roots ~build_roots
    ~families
