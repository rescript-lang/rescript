type variant_implementation = {path: string; label: string option}

type module_kind =
  | Ordinary of {implementation: string; interface: string option}
  | Variant_family of {
      interface: string;
      implementations: variant_implementation list;
    }

type module_ = {name: string; kind: module_kind; is_dev: bool}

let interface module_ =
  match module_.kind with
  | Ordinary {interface; implementation = _} -> interface
  | Variant_family {interface; implementations = _} -> Some interface

let implementations module_ =
  match module_.kind with
  | Ordinary {implementation; interface = _} ->
    [{path = implementation; label = None}]
  | Variant_family {implementations; interface = _} -> implementations

let implementation_paths module_ =
  match module_.kind with
  | Ordinary {implementation; interface = _} -> [implementation]
  | Variant_family {implementations; interface = _} ->
    List.map (fun member -> member.path) implementations

let source_paths module_ =
  match module_.kind with
  | Ordinary {implementation; interface} ->
    implementation :: Option.to_list interface
  | Variant_family {interface; implementations} ->
    List.map (fun member -> member.path) implementations @ [interface]

let logical_source_path module_ =
  match module_.kind with
  | Ordinary {implementation; interface = _} -> implementation
  | Variant_family {interface; implementations = _} -> interface

let is_variant_family module_ =
  match module_.kind with
  | Ordinary _ -> false
  | Variant_family _ -> true

let variant_artifact_dir label =
  Filename.concat "__variants"
    (match label with
    | None -> "default"
    | Some label -> "v-" ^ label)

type discovery = {
  modules: module_ list;
  source_mtimes: (string * float) list;
  inventory_files: string list;
  present_files: string list;
  gentype_dirs: string list;
}

type discovered_file = {path: string; modified: float}
type source_kind = Implementation | Interface

type scanned_file = {file: discovered_file; kind: source_kind; is_dev: bool}

type scanned_sources = {
  files: scanned_file list;
  inventory_files: string list;
  present_files: string list;
  gentype_dirs: string list;
}

exception Error of string

let source_kind path =
  match Filename.extension path with
  | ".res" -> Some Implementation
  | ".resi" -> Some Interface
  | _ -> None

let module_name path =
  path |> Filename.basename |> Filename.remove_extension
  |> String.capitalize_ascii

(* A configured label opts the matching infix into variant semantics. Other
   dotted filenames keep their historical standalone module names. *)
let variant_path (config : Config.t) path =
  if config.module_variants = [] then None
  else
    let stem = Filename.remove_extension path in
    let parts = String.split_on_char '.' (Filename.basename stem) in
    match parts with
    | base :: labels
      when List.exists
             (fun label -> List.mem label config.module_variants)
             labels -> (
      match labels with
      | [label] when base <> "" ->
        if not (Config_decode.is_module_name (String.capitalize_ascii base))
        then
          raise
            (Error
               (Printf.sprintf
                  "Could not initialize build: Module variant `%s` must have \
                   an ordinary module name."
                  path));
        if source_kind path = Some Interface then
          raise
            (Error
               (Printf.sprintf
                  "Could not initialize build: Variant-specific interface `%s` \
                   is not allowed. Use the ordinary shared interface."
                  path));
        Some (Filename.remove_extension stem, label)
      | _ ->
        raise
          (Error
             (Printf.sprintf
                "Could not initialize build: Compound module variant stem in \
                 `%s` is not allowed."
                path)))
    | _ -> None

let logical_module_name config path =
  match variant_path config path with
  | None -> module_name path
  | Some (stem, _) -> Filename.basename stem |> String.capitalize_ascii

let is_non_exotic_module_name name =
  let is_ascii_uppercase = function
    | 'A' .. 'Z' -> true
    | _ -> false
  in
  let is_ascii_alphanumeric = function
    | 'A' .. 'Z' | 'a' .. 'z' | '0' .. '9' -> true
    | _ -> false
  in
  let rec valid_tail index =
    if index = String.length name then true
    else
      let character = name.[index] in
      (is_ascii_alphanumeric character || character = '_')
      && valid_tail (index + 1)
  in
  String.length name > 0 && is_ascii_uppercase name.[0] && valid_tail 1

let display_path ~display_root root path =
  let absolute =
    if Filename.is_relative path then Filename.concat root path else path
  in
  let display_root = Platform.canonicalize_path display_root in
  Project_context.relative_or_absolute ~root:display_root absolute

let duplicate_error ~display_root root name first second =
  let first, second =
    let first = display_path ~display_root root first in
    let second = display_path ~display_root root second in
    if String.compare first second <= 0 then (first, second) else (second, first)
  in
  Error
    (Printf.sprintf
       "Could not initialize build: Duplicate module name: %s. Found in %s and \
        %s. Rename one of these files."
       name first second)

let interface_mismatch_error implementation interface =
  Error
    (Printf.sprintf
       "Could not initialize build: Implementation and interface have \
        different path names or different cases: `%s` vs `%s`"
       implementation interface)

(* [path] without its "." segments, so a file found below source dir "." or
   "./src" has the path bsc records for it, "A.res" or "src/A.res". Cleanup and
   freshness match modules to their ASTs and outputs by these paths: a
   "./A.res" matched no AST, and a "./ui/U.js" in the inventory of "." matched
   no module's output, so each build removed them and rebuilt the module. *)
let rec without_current_dir_segments path =
  let directory = Filename.dirname path in
  let base = Filename.basename path in
  if directory = path || path = Filename.current_dir_name then path
  else if base = Filename.current_dir_name then
    without_current_dir_segments directory
  else
    match without_current_dir_segments directory with
    | directory when directory = Filename.current_dir_name -> base
    | directory -> Filename.concat directory base

(* A package source tree has three consumers with deliberately different
   recursion rules. Compilation follows directory links and honors source
   activation/subdirs; cleanup inventories every real descendant but treats
   links as leaves; GenType records every configured directory that its
   subdirs setting reaches. Keeping the views in one walk gives every consumer
   the same filesystem snapshot without weakening stale-output cleanup. *)
let scan_source ~root (source : Config.source) ~discover_modules ~on_missing
    ~visited_dirs ~visited_inventory_dirs ~collect_inventory ~collect_gentype
    ~visited_gentype_dirs candidates inventory_files present_files gentype_dirs
    =
  let rec scan_directory ~relative ~collect_inventory ~discover_requested
      ~collect_gentype ~identity =
    let absolute = Filename.concat root relative in
    let coverage table requested =
      if requested then
        Traversal_coverage.admit table identity ~recursive:source.recurse
      else Traversal_coverage.Skip
    in
    let discovery = coverage visited_dirs discover_requested in
    let gentype = coverage visited_gentype_dirs collect_gentype in
    let inventory =
      if collect_inventory then
        Traversal_coverage.admit visited_inventory_dirs identity ~recursive:true
      else Traversal_coverage.Skip
    in
    let discover_here = Traversal_coverage.visits_current discovery in
    let discover_children = Traversal_coverage.visits_descendants discovery in
    let inventory_here = Traversal_coverage.visits_current inventory in
    let inventory_children = Traversal_coverage.visits_descendants inventory in
    let gentype_here = Traversal_coverage.visits_current gentype in
    let gentype_children = Traversal_coverage.visits_descendants gentype in
    if gentype_here then gentype_dirs := relative :: !gentype_dirs;
    if
      inventory <> Traversal_coverage.Skip
      || discovery <> Traversal_coverage.Skip
      || gentype <> Traversal_coverage.Skip
    then
      let entries =
        try File_util.directory_entries absolute |> List.sort String.compare
        with Unix.Unix_error ((Unix.ENOENT | Unix.ENOTDIR), _, _) ->
          if discover_here || discover_children then on_missing absolute;
          []
      in
      let record_candidate relative_path absolute_path metadata =
        present_files := absolute_path :: !present_files;
        if inventory_here then
          inventory_files := absolute_path :: !inventory_files;
        if discover_here && metadata.Unix.st_kind = Unix.S_REG then
          match source_kind relative_path with
          | None -> ()
          | Some kind ->
            candidates :=
              {
                file =
                  {
                    path = without_current_dir_segments relative_path;
                    modified = metadata.Unix.st_mtime;
                  };
                kind;
                is_dev = source.is_dev;
              }
              :: !candidates
      in
      List.iter
        (fun name ->
          let relative_path = Filename.concat relative name in
          let absolute_path =
            Filename.concat root (without_current_dir_segments relative_path)
          in
          match Unix.lstat absolute_path with
          | metadata -> (
            match metadata.Unix.st_kind with
            | Unix.S_DIR ->
              if inventory_children || discover_children || gentype_children
              then
                let identity =
                  Platform.directory_identity ~path:absolute_path metadata
                in
                scan_directory ~relative:relative_path
                  ~collect_inventory:inventory_children
                  ~discover_requested:discover_children
                  ~collect_gentype:gentype_children ~identity
            | Unix.S_LNK -> (
              match Unix.stat absolute_path with
              | target_metadata -> (
                match target_metadata.Unix.st_kind with
                | Unix.S_DIR ->
                  if inventory_here then
                    inventory_files := absolute_path :: !inventory_files;
                  if discover_children || gentype_children then
                    let identity =
                      Platform.directory_identity ~path:absolute_path
                        target_metadata
                    in
                    scan_directory ~relative:relative_path
                      ~collect_inventory:false
                      ~discover_requested:discover_children
                      ~collect_gentype:gentype_children ~identity
                | _ ->
                  record_candidate relative_path absolute_path target_metadata)
              | exception Unix.Unix_error ((Unix.ENOENT | Unix.ENOTDIR), _, _)
                ->
                ())
            | _ -> record_candidate relative_path absolute_path metadata)
          | exception Unix.Unix_error ((Unix.ENOENT | Unix.ENOTDIR), _, _) -> ())
        entries
  in
  let relative = source.dir in
  let absolute = Filename.concat root relative in
  match Unix.lstat absolute with
  | metadata -> (
    match metadata.Unix.st_kind with
    | Unix.S_DIR ->
      let identity = Platform.directory_identity ~path:absolute metadata in
      scan_directory ~relative ~collect_inventory
        ~discover_requested:discover_modules ~collect_gentype ~identity
    | Unix.S_LNK -> (
      match Unix.stat absolute with
      | target_metadata -> (
        match target_metadata.Unix.st_kind with
        | Unix.S_DIR ->
          inventory_files := absolute :: !inventory_files;
          let identity =
            Platform.directory_identity ~path:absolute target_metadata
          in
          scan_directory ~relative ~collect_inventory:false
            ~discover_requested:discover_modules ~collect_gentype ~identity
        | _ ->
          present_files := absolute :: !present_files;
          inventory_files := absolute :: !inventory_files;
          if discover_modules then on_missing absolute)
      | exception Unix.Unix_error ((Unix.ENOENT | Unix.ENOTDIR), _, _) ->
        if discover_modules then on_missing absolute)
    | _ ->
      present_files := absolute :: !present_files;
      inventory_files := absolute :: !inventory_files;
      if discover_modules then on_missing absolute)
  | exception Unix.Unix_error ((Unix.ENOENT | Unix.ENOTDIR), _, _) ->
    if discover_modules then on_missing absolute

let resolve_active_features (config : Config.t) requested =
  let active_features = Hashtbl.create 16 in
  let visiting_features = Hashtbl.create 16 in
  let features = Hashtbl.create (List.length config.features) in
  List.iter
    (fun (name, implied) -> Hashtbl.replace features name implied)
    config.features;
  let raise_feature_cycle feature visiting =
    let chain = List.rev (feature :: visiting) |> String.concat " -> " in
    raise (Error ("Cycle detected in `features` map: " ^ chain))
  in
  let rec activate feature visiting =
    if Hashtbl.mem visiting_features feature then
      raise_feature_cycle feature visiting;
    if not (Hashtbl.mem active_features feature) then (
      Hashtbl.add visiting_features feature ();
      let implied =
        Hashtbl.find_opt features feature |> Option.value ~default:[]
      in
      List.iter (fun name -> activate name (feature :: visiting)) implied;
      Hashtbl.remove visiting_features feature;
      Hashtbl.add active_features feature ())
  in
  List.iter (fun feature -> activate feature []) requested;
  active_features

let feature_enabled ~all_features ~active_features (source : Config.source) =
  all_features
  || Option.fold ~none:true
       ~some:(fun feature -> Hashtbl.mem active_features feature)
       source.feature

let source_is_active ~prod ~all_features ~active_features
    (source : Config.source) =
  (not (prod && source.is_dev))
  && feature_enabled ~all_features ~active_features source

let active_sources (config : Config.t) ~prod ~features =
  let active_features =
    resolve_active_features config (Option.value features ~default:[])
  in
  let all_features = Option.is_none features in
  List.filter
    (source_is_active ~prod ~all_features ~active_features)
    config.sources

let namespace_members ~entry modules =
  modules
  |> List.filter (fun module_ -> Some module_.name <> entry)
  |> List.filter (fun module_ -> is_non_exotic_module_name module_.name)

let scan_sources ~on_missing (config : Config.t) ~prod ~features
    ~collect_inventory ~collect_gentype =
  let active_features =
    resolve_active_features config (Option.value features ~default:[])
  in
  let all_features = features = None in
  let visited_dirs = Hashtbl.create 32 in
  let visited_inventory_dirs = Hashtbl.create 32 in
  let visited_gentype_dirs = Hashtbl.create 32 in
  let files = ref [] in
  let inventory_files = ref [] in
  let present_files = ref [] in
  let gentype_dirs = ref [] in
  config.sources
  |> List.iter (fun (source : Config.source) ->
      let discover_modules =
        source_is_active ~prod ~all_features ~active_features source
      in
      scan_source ~root:config.root source ~discover_modules ~on_missing
        ~visited_dirs ~visited_inventory_dirs ~collect_inventory
        ~collect_gentype:
          (collect_gentype
          && feature_enabled ~all_features ~active_features source)
        ~visited_gentype_dirs files inventory_files present_files gentype_dirs);
  {
    files = !files;
    inventory_files = List.sort_uniq String.compare !inventory_files;
    present_files = List.sort_uniq String.compare !present_files;
    gentype_dirs = List.sort_uniq String.compare !gentype_dirs;
  }

let discover_for_cleanup ~on_missing (config : Config.t) ~prod =
  let scanned =
    scan_sources ~on_missing config ~prod ~features:None
      ~collect_inventory:false ~collect_gentype:false
  in
  let implementations =
    scanned.files
    |> List.filter_map (fun source ->
        match source.kind with
        | Interface -> None
        | Implementation -> Some source.file.path)
    |> List.sort_uniq String.compare
  in
  implementations

let discover_files ~on_missing (config : Config.t) ~prod ~features =
  let scanned =
    scan_sources ~on_missing config ~prod ~features ~collect_inventory:false
      ~collect_gentype:false
  in
  scanned.files
  |> List.map (fun source -> source.file.path)
  |> List.sort_uniq String.compare

(* The ordinary pairing algorithm keeps its existing representation and
   diagnostics when the package has not opted into module variants. *)
let discover_ordinary ~display_root ~(config : Config.t) ~matches_filter
    ~on_orphan (scanned : scanned_sources) =
  let files = scanned.files in
  let table = Hashtbl.create (List.length files) in
  List.iter
    (fun source ->
      let file = source.file in
      let is_dev = source.is_dev in
      let name = module_name file.path in
      let implementation, interface, old_dev =
        match Hashtbl.find_opt table name with
        | None -> (None, None, is_dev)
        | Some values -> values
      in
      match source.kind with
      | Interface -> (
        match interface with
        | Some previous ->
          raise
            (duplicate_error ~display_root config.root name previous.path
               file.path)
        | None ->
          Hashtbl.replace table name
            (implementation, Some file, old_dev || is_dev))
      | Implementation -> (
        match implementation with
        | Some previous ->
          raise
            (duplicate_error ~display_root config.root name previous.path
               file.path)
        | None ->
          Hashtbl.replace table name (Some file, interface, old_dev || is_dev)))
    (List.filter (fun source -> matches_filter source.file.path) files);
  Hashtbl.iter
    (fun _ (implementation, interface, _) ->
      match (implementation, interface) with
      | Some implementation, Some interface
        when Filename.remove_extension implementation.path
             <> Filename.remove_extension interface.path ->
        raise (interface_mismatch_error implementation.path interface.path)
      | _ -> ())
    table;
  Hashtbl.to_seq table
  |> Seq.filter_map (fun (_, (implementation, interface, _)) ->
      match (implementation, interface) with
      | None, Some interface -> Some interface.path
      | _ -> None)
  |> List.of_seq |> List.sort String.compare |> List.iter on_orphan;
  let modules =
    Hashtbl.to_seq table
    |> Seq.filter_map (fun (name, (implementation, interface, is_dev)) ->
        match implementation with
        | None -> None
        | Some implementation ->
          Some
            {
              name;
              kind =
                Ordinary
                  {
                    implementation = implementation.path;
                    interface = Option.map (fun file -> file.path) interface;
                  };
              is_dev;
            })
    |> List.of_seq
    |> List.sort (fun a b -> String.compare a.name b.name)
  in
  let source_mtimes =
    Hashtbl.to_seq_values table
    |> Seq.flat_map (fun (implementation, interface, _) ->
        List.to_seq (Option.to_list implementation @ Option.to_list interface))
    |> Seq.map (fun file -> (file.path, file.modified))
    |> List.of_seq
  in
  {
    modules;
    source_mtimes;
    inventory_files = scanned.inventory_files;
    present_files = scanned.present_files;
    gentype_dirs = scanned.gentype_dirs;
  }

let discover_with_inventory ?(on_orphan = fun _ -> ()) ~on_missing
    ?(display_root = Sys.getcwd ()) (config : Config.t) ~prod ~features ~filter
    =
  let matches_filter =
    match filter with
    | None -> fun _ -> true
    | Some filter -> Source_filter.matches_basename filter
  in
  let scanned =
    scan_sources ~on_missing config ~prod ~features ~collect_inventory:true
      ~collect_gentype:(config.gentype_args <> [])
  in
  if config.module_variants = [] then
    discover_ordinary ~display_root ~config ~matches_filter ~on_orphan scanned
  else
    let files = scanned.files in
    let classified =
      List.map
        (fun source ->
          let variant = variant_path config source.file.path in
          let name =
            match variant with
            | None -> module_name source.file.path
            | Some (stem, _) ->
              Filename.basename stem |> String.capitalize_ascii
          in
          (name, variant, source))
        files
    in
    let families = Hashtbl.create 16 in
    List.iter
      (fun (name, variant, _) ->
        if Option.is_some variant then Hashtbl.replace families name false)
      classified;
    (* Selecting a physical member selects the entire active family. Ordinary
       files retain the existing basename-filter behavior. *)
    List.iter
      (fun (name, _, source) ->
        if Hashtbl.mem families name && matches_filter source.file.path then
          Hashtbl.replace families name true)
      classified;
    let table = Hashtbl.create (List.length files) in
    List.iter
      (fun (name, variant, source) ->
        let file = source.file in
        let is_dev = source.is_dev in
        let implementations, interface, old_dev =
          match Hashtbl.find_opt table name with
          | None -> ([], None, is_dev)
          | Some values -> values
        in
        match source.kind with
        | Interface -> (
          match interface with
          | Some previous ->
            raise
              (duplicate_error ~display_root config.root name previous.file.path
                 file.path)
          | None ->
            Hashtbl.replace table name
              (implementations, Some source, old_dev || is_dev))
        | Implementation -> (
          let label = Option.map snd variant in
          match
            List.find_opt
              (fun (previous_variant, _) ->
                Option.map snd previous_variant = label)
              implementations
          with
          | Some (_, previous) ->
            raise
              (duplicate_error ~display_root config.root name previous.file.path
                 file.path)
          | None ->
            Hashtbl.replace table name
              ( (variant, source) :: implementations,
                interface,
                old_dev || is_dev )))
      (List.filter
         (fun (name, _, source) ->
           matches_filter source.file.path
           || Hashtbl.find_opt families name = Some true)
         classified);
    let entries =
      Hashtbl.to_seq table |> List.of_seq
      |> List.sort (fun (a, _) (b, _) -> String.compare a b)
    in
    let modules =
      entries
      |> List.filter_map (fun (name, (implementations, interface, is_dev)) ->
          let variant_family =
            List.exists
              (fun (variant, _) -> Option.is_some variant)
              implementations
          in
          if variant_family then
            let shared =
              match interface with
              | Some shared -> shared
              | None ->
                raise
                  (Error
                     (Printf.sprintf
                        "Could not initialize build: Module variant family %s \
                         requires an ordinary shared .resi interface."
                        name))
            in
            let interface = shared.file.path in
            let shared_stem = Filename.remove_extension interface in
            let implementations =
              List.map
                (fun (variant, member) ->
                  let path = member.file.path in
                  let stem, label =
                    match variant with
                    | None -> (Filename.remove_extension path, None)
                    | Some (stem, label) -> (stem, Some label)
                  in
                  if stem <> shared_stem then
                    raise (interface_mismatch_error path interface);
                  if member.is_dev <> shared.is_dev then
                    raise
                      (Error
                         (Printf.sprintf
                            "Could not initialize build: Module variant family \
                             %s must have the same source classification: `%s` \
                             vs `%s`."
                            name path interface));
                  {path; label})
                implementations
              |> List.sort (fun (a : variant_implementation) b ->
                  String.compare a.path b.path)
            in
            Some
              {
                name;
                kind = Variant_family {interface; implementations};
                is_dev = shared.is_dev;
              }
          else
            match implementations with
            | [] -> None
            | [(None, implementation)] ->
              let implementation = implementation.file.path in
              let interface =
                Option.map (fun source -> source.file.path) interface
              in
              Option.iter
                (fun path ->
                  if
                    Filename.remove_extension implementation
                    <> Filename.remove_extension path
                  then raise (interface_mismatch_error implementation path))
                interface;
              Some {name; kind = Ordinary {implementation; interface}; is_dev}
            | _ -> assert false)
    in
    entries
    |> List.filter_map (fun (_, (implementations, interface, _)) ->
        match (implementations, interface) with
        | [], Some source -> Some source.file.path
        | _ -> None)
    |> List.sort String.compare |> List.iter on_orphan;
    let source_mtimes =
      entries
      |> List.concat_map (fun (_, (implementations, interface, _)) ->
          List.map (fun (_, source) -> source.file) implementations
          @ List.map (fun source -> source.file) (Option.to_list interface))
      |> List.map (fun file -> (file.path, file.modified))
    in
    {
      modules;
      source_mtimes;
      inventory_files = scanned.inventory_files;
      present_files = scanned.present_files;
      gentype_dirs = scanned.gentype_dirs;
    }

(* Module names are unique within a package, so the artifact directory is flat:
   src/nested/A.res and its interface parse to A.ast and A.iast. *)
let ast_path path =
  Filename.remove_extension (Filename.basename path)
  ^ if Filename.extension path = ".resi" then ".iast" else ".ast"

let compiler_basename config module_name =
  Config.namespaced_module_name config.Config.namespace module_name

(* Compiler artifacts preserve the source filename's case, while dependency
   graph module names are capitalized. Keep those two names distinct. *)
let compiler_asset_basename config path =
  let basename = path |> Filename.basename |> Filename.remove_extension in
  match config.Config.namespace with
  | Config.No_namespace -> basename
  | Config.Namespace namespace -> basename ^ "-" ^ namespace
  | Config.Namespace_with_entry {name; entry} ->
    if entry = module_name path then basename else basename ^ "-@" ^ name
