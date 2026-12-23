let lib_path root directory = File_util.path_of_parts root ["lib"; directory]

(* Every artifact of a package, flat and keyed by the compiler's file name of
   its module: ASTs, compiler outputs, logs, build state and locks. *)
let artifact_dir root = lib_path root "rescript"

(* Where ReScript 12 and earlier kept the artifacts: nested by source
   directory in lib/bs, and copied flat into lib/ocaml. *)
let legacy_artifact_dirs root = [lib_path root "bs"; lib_path root "ocaml"]

(* Locks live in the artifact directory of the project that takes them, next
   to the candidates they are published from (see Build_lock). *)
let lock_names = ["build.lock"; "watch.lock"]
let lock_candidate_prefixes = [".build-lock-"; ".watch-lock-"]

let is_lock_file name =
  List.exists (fun lock -> name = lock || name = lock ^ ".takeover") lock_names
  || List.exists
       (fun prefix -> String.starts_with ~prefix name)
       lock_candidate_prefixes

(* Removes every artifact of a package, and the directories of earlier
   versions. A clean runs while it holds the lock, so locks stay. *)
let transition_file = ".variant-transitions.json"

let clear_variant_transitions ~root =
  File_util.remove_file (Filename.concat (artifact_dir root) transition_file)

let clean ?(preserve_transitions = false) root =
  let directory = artifact_dir root in
  (try File_util.directory_entries directory
   with Unix.Unix_error ((Unix.ENOENT | Unix.ENOTDIR), _, _) -> [])
  |> List.iter (fun name ->
      if
        (not (is_lock_file name))
        && not (preserve_transitions && name = transition_file)
      then File_util.remove_tree (Filename.concat directory name));
  List.iter File_util.remove_tree (legacy_artifact_dirs root)

let relative_output_directory path (spec : Config.package_spec) =
  let directory = Filename.dirname path in
  if spec.in_source then directory
  else
    Filename.concat
      (match spec.module_format with
      | Config.Esmodule -> lib_path "" "es6"
      | Config.Commonjs -> lib_path "" "js")
      directory

let generated_js_path (config : Config.t) path (spec : Config.package_spec) =
  let output_dir = relative_output_directory path spec in
  (* The output of a module of the package root is "A.js" or "lib/es6/A.js",
     as the output inventory spells it, not "./A.js" or "lib/es6/./A.js". *)
  Filename.concat config.root
    (Source.without_current_dir_segments
       (Filename.concat output_dir
          (Filename.remove_extension (Filename.basename path)
          ^ Config.package_spec_suffix config spec)))

let ast_path ~artifact_dir source =
  Filename.concat artifact_dir (Source.ast_path source)

(* The next build parses the source of an AST older than it, so dating the AST
   back makes the next build parse it again while keeping it: it is the only
   copy, and a later compile of this build or of the watch session may still
   read it. (A time of 0 would mean now to Unix.utimes.) *)
let invalidate_ast path =
  try Unix.utimes path 1. 1.
  with Unix.Unix_error ((Unix.ENOENT | Unix.ENOTDIR), _, _) -> ()

let remove_public_outputs (config : Config.t) implementation_paths =
  List.iter
    (fun implementation ->
      List.iter
        (fun spec ->
          let output = generated_js_path config implementation spec in
          File_util.remove_file output;
          File_util.remove_file (output ^ ".map"))
        config.package_specs)
    implementation_paths

let generated_output_suffixes =
  [
    ".bs.mjs";
    ".bs.cjs";
    ".bs.js";
    ".res.mjs";
    ".res.cjs";
    ".res.js";
    ".mjs";
    ".cjs";
    ".js";
  ]

let generated_output_details_for_suffixes suffixes path =
  let output_path =
    if Filename.check_suffix path ".map" then Filename.chop_suffix path ".map"
    else path
  in
  suffixes
  |> List.find_map (fun suffix ->
      if Filename.check_suffix output_path suffix then
        Some
          ( ( Filename.basename output_path |> fun basename ->
              Filename.chop_suffix basename suffix ),
            suffix,
            output_path )
      else None)

type cleanup_result = {
  removed_modules: string list;
  transitioned_modules: string list;
  present_public_outputs: (string, unit) Hashtbl.t;
}

(* Only packages with active variants or durable transition history need a
   logical/private artifact inventory. The ordinary cleanup path never
   allocates these tables. *)
type variant_cleanup = {
  current_families: (string, unit) Hashtbl.t;
  stale_logical_names: (string, string) Hashtbl.t;
  old_private_bases: (string, unit) Hashtbl.t;
  old_root_files: (string, unit) Hashtbl.t;
  mutable transitioned: string list;
}

let variant_cleanup ~artifact_key ~artifact_files ~receipt ~has_receipt =
  let transitioned =
    if has_receipt then
      match Yojson.Safe.from_string (File_util.read_file receipt) with
      | `List names ->
        List.map
          (function
            | `String name -> name
            | _ ->
              raise (Project_context.Error "Invalid variant transition receipt"))
          names
      | _ -> raise (Project_context.Error "Invalid variant transition receipt")
    else []
  in
  let state =
    {
      current_families = Hashtbl.create 8;
      stale_logical_names = Hashtbl.create 8;
      old_private_bases = Hashtbl.create 8;
      old_root_files = Hashtbl.create 32;
      transitioned;
    }
  in
  List.iter
    (fun path ->
      let relative = artifact_key path in
      if Filename.dirname relative = "." then
        Hashtbl.replace state.old_root_files relative ()
      else
        Hashtbl.replace state.old_private_bases
          (Filename.remove_extension (Filename.basename relative))
          ())
    artifact_files;
  state

let mark_transition state name =
  state.transitioned <- name :: state.transitioned

let cleanup_stale ~artifact_files ~ast_sources ~present_source_files
    ~on_removed_module ~root (config : Config.t) modules =
  (* The caller passes one inventory of the artifact directory to avoid
     repeating directory and metadata work during every cleanup phase. Paths
     removed below can safely remain in the inventory: later phases only
     classify their names or call the idempotent File_util.remove_file. *)
  let directory = artifact_dir root in
  let receipt = Filename.concat directory transition_file in
  let has_receipt = File_util.exists receipt in
  (* A transition receipt can outlive the private directory, for example
     when an interrupted configuration clean removed all other artifacts. *)
  let track_variants =
    config.module_variants <> [] || has_receipt
    || File_util.is_directory (Filename.concat directory "__variants")
  in
  let relative_key =
    if track_variants && Sys.win32 then
      String.map
        (function
          | '/' -> '\\'
          | character -> character)
    else Fun.id
  in
  let artifact_key =
    if track_variants then
      fun path -> Project_context.relative_to directory path |> relative_key
    else Filename.basename
  in
  let variant_cleanup =
    if track_variants then
      Some (variant_cleanup ~artifact_key ~artifact_files ~receipt ~has_receipt)
    else None
  in
  let output_files =
    [lib_path "" "es6"; lib_path "" "js"]
    |> List.concat_map (fun directory ->
        File_util.files_under (Filename.concat root directory))
  in
  let configured_suffixes =
    List.map (Config.package_spec_suffix config) config.package_specs
  in
  let output_suffixes =
    configured_suffixes @ generated_output_suffixes
    |> List.sort_uniq (fun left right ->
        let length_order =
          Int.compare (String.length right) (String.length left)
        in
        if length_order = 0 then String.compare left right else length_order)
  in
  let output_details = generated_output_details_for_suffixes output_suffixes in
  let present_public_outputs = Hashtbl.create 64 in
  present_source_files @ output_files
  |> List.iter (fun path ->
      if Option.is_some (output_details path) && File_util.is_regular_file path
      then Hashtbl.replace present_public_outputs path ());
  (* Expected outputs may use arbitrary configured suffixes, including suffixes
     that do not resemble JavaScript. Probe those paths directly rather than
     treating a filename heuristic as the source of truth. *)
  let expected_outputs =
    Hashtbl.create (List.length modules * List.length config.package_specs)
  in
  let expect_output implementation =
    List.iter
      (fun spec ->
        let output = generated_js_path config implementation spec in
        Hashtbl.replace expected_outputs output ();
        if
          (not (Hashtbl.mem present_public_outputs output))
          && File_util.is_regular_file output
        then Hashtbl.replace present_public_outputs output ())
      config.package_specs
  in
  List.iter
    (fun module_ ->
      match module_.Source.kind with
      | Ordinary {implementation; interface = _} -> expect_output implementation
      | Variant_family {implementations; interface = _} ->
        List.iter
          (fun (member : Source.variant_implementation) ->
            expect_output member.path)
          implementations)
    modules;
  let current_sources = Hashtbl.create (List.length modules * 2) in
  List.iter
    (fun module_ ->
      Source.source_paths module_
      |> List.iter (fun source ->
          Filename.concat root source |> Platform.normalize_path_for_comparison
          |> fun source -> Hashtbl.replace current_sources source ()))
    modules;
  (* An AST records its source, so the AST of a source that is gone proves
     which public outputs the build generated for it. *)
  let stale_ast_basenames = Hashtbl.create 8 in
  let removed_output_paths = Hashtbl.create 8 in
  List.iter
    (fun (ast_source : Compile_assets.ast_source) ->
      let source =
        Platform.normalize_path_for_comparison ast_source.source_path
      in
      if not (Hashtbl.mem current_sources source) then (
        let key = artifact_key ast_source.ast_path in
        Hashtbl.replace stale_ast_basenames key ();
        (match variant_cleanup with
        | None -> ()
        | Some state ->
          let name =
            try Source.logical_module_name config ast_source.source_path
            with Source.Error _ -> Source.module_name ast_source.source_path
          in
          Hashtbl.replace state.stale_logical_names key name);
        if Filename.check_suffix ast_source.ast_path ".ast" then
          Project_context.relative_to_opt root ast_source.source_path
          |> Option.iter (fun relative_source ->
              List.iter
                (fun spec ->
                  Hashtbl.replace removed_output_paths
                    (generated_js_path config relative_source spec)
                    ())
                config.package_specs)))
    ast_sources;
  let expected_artifacts = Hashtbl.create (List.length modules * 8) in
  let add_expected base extensions =
    List.iter
      (fun extension ->
        Hashtbl.replace expected_artifacts (relative_key (base ^ extension)) ())
      extensions
  in
  let conservative_contract compiler_base =
    try
      let metadata =
        Js_cmj_format.from_file
          (Filename.concat directory (compiler_base ^ ".cmj"))
      in
      Array.length metadata.values = 0
      && (not metadata.pure)
      && List.for_all (( = ) "")
           (Js_packages_info.map metadata.package_spec (fun p -> p.suffix))
    with End_of_file | Sys_error _ | Failure _ | Invalid_argument _ -> false
  in
  let removed_modules = ref [] in
  let mark_removed name =
    on_removed_module name;
    removed_modules := name :: !removed_modules
  in
  List.iter
    (fun module_ ->
      let logical_path = Source.logical_source_path module_ in
      let compiler_base = Source.compiler_asset_basename config logical_path in
      match module_.Source.kind with
      | Source.Ordinary {implementation; interface} ->
        let base =
          Filename.basename implementation |> Filename.remove_extension
        in
        add_expected base [".ast"];
        if Option.is_some interface then (
          add_expected base [".iast"];
          add_expected compiler_base [".cmti"]);
        add_expected compiler_base [".cmi"; ".cmj"; ".cmt"];
        (match variant_cleanup with
        | None -> ()
        | Some state ->
          if
            Hashtbl.mem state.old_private_bases compiler_base
            || Hashtbl.mem state.old_root_files (compiler_base ^ ".cmj")
               && (not (Hashtbl.mem state.old_root_files (compiler_base ^ ".cmt")))
               && conservative_contract compiler_base
          then mark_transition state module_.name)
      | Source.Variant_family {interface = _; implementations} ->
        Source.source_paths module_
        |> List.iter (fun path ->
            Hashtbl.replace expected_artifacts (Source.ast_path path) ());
        let state = Option.get variant_cleanup in
        Hashtbl.replace state.current_families module_.name ();
        add_expected compiler_base [".cmi"; ".cmj"; ".cmti"];
        List.iter
          (fun (member : Source.variant_implementation) ->
            let base =
              Filename.concat
                (Source.variant_artifact_dir member.label)
                compiler_base
            in
            add_expected base [".cmj"; ".cmt"])
          implementations;
        (* A former ordinary module's shared CMI/CMJ is not a family
           contract. Force a new contract before consumers may reuse it. *)
        if
          Hashtbl.mem state.old_root_files (compiler_base ^ ".cmt")
          || Hashtbl.mem state.old_root_files (compiler_base ^ ".cmj")
             && not (conservative_contract compiler_base)
        then mark_transition state module_.name)
    modules;
  let transitioned_modules =
    match variant_cleanup with
    | None -> []
    | Some state -> List.sort_uniq String.compare state.transitioned
  in
  (* Persist before removing the old ownership markers or public outputs. *)
  if transitioned_modules <> [] then (
    File_util.ensure_dir directory;
    let contents =
      Yojson.Safe.to_string
        (`List (List.map (fun name -> `String name) transitioned_modules))
    in
    File_util.write_file_atomic ~ensure_parent:false receipt contents);
  Config.namespace_compiler_name config.namespace
  |> Option.iter (fun namespace ->
      add_expected namespace [".cmi"; ".cmj"; ".cmt"; ".mlmap"]);
  artifact_files
  |> List.iter (fun path ->
      let basename = Filename.basename path in
      let relative = if track_variants then artifact_key path else basename in
      let is_ast =
        Filename.check_suffix basename ".ast"
        || Filename.check_suffix basename ".iast"
      in
      if
        Compile_assets.is_managed_basename basename
        && ((not (Hashtbl.mem expected_artifacts relative))
           || Hashtbl.mem stale_ast_basenames relative)
      then (
        (if is_ast then
           match variant_cleanup with
           | None -> mark_removed (Source.module_name basename)
           | Some state ->
             let module_name =
               match Hashtbl.find_opt state.stale_logical_names relative with
               | Some name -> name
               | None -> Source.module_name basename
             in
             if
               (not (List.mem module_name transitioned_modules))
               && (Filename.check_suffix basename ".iast"
                  || not (Hashtbl.mem state.current_families module_name))
             then mark_removed module_name);
        (* A removed module's interface goes at once: dependents that still
           name the module must not compile against it. *)
        File_util.remove_file path));
  removed_output_paths |> Hashtbl.to_seq_keys |> List.of_seq
  |> List.filter (fun path -> not (Hashtbl.mem expected_outputs path))
  |> List.sort String.compare
  |> List.iter (fun path ->
      Hashtbl.remove present_public_outputs path;
      Hashtbl.remove present_public_outputs (path ^ ".map");
      File_util.remove_file path;
      File_util.remove_file (path ^ ".map"));
  {
    removed_modules = !removed_modules;
    transitioned_modules;
    present_public_outputs;
  }
