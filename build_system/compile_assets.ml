type entry = {path: string; modified: float}
type ast_source = {ast_path: string; source_path: string}

type t = {
  files_by_directory: (string, string list) Hashtbl.t;
  ast_sources_by_directory: (string, ast_source list) Hashtbl.t;
  ast_dependencies: (string, string list) Hashtbl.t;
  ast_by_source: (string, entry) Hashtbl.t;
  cmi_by_module: (string, entry) Hashtbl.t;
  cmt_by_module: (string, entry) Hashtbl.t;
  completion_by_path: (string, entry) Hashtbl.t;
}

let ast_header path =
  try Some (Ast_header.read path)
  with Unix.Unix_error ((Unix.ENOENT | Unix.ENOTDIR), _, _) -> None

let cleanup_extensions =
  [".cmi"; ".cmj"; ".cmt"; ".cmti"; ".ast"; ".iast"; ".mlmap"]

(* Compiler artifacts, and files a build killed while it published one left
   behind. *)
let is_managed_basename basename =
  List.exists (Filename.check_suffix basename) cleanup_extensions
  || String.starts_with ~prefix:File_util.atomic_write_prefix basename

let state_extension = function
  | ".ast" | ".iast" | ".cmi" | ".cmj" | ".cmt" | ".cmti" -> true
  | _ -> false

let read_directory directory =
  let names =
    try File_util.directory_entries directory
    with Unix.Unix_error ((Unix.ENOENT | Unix.ENOTDIR), _, _) -> []
  in
  (* Unlike source discovery, compiler artifact cleanup must not follow
     a symlink out of the owned artifact tree. *)
  let owned_directory_entries path =
    try
      if (Unix.lstat path).Unix.st_kind = Unix.S_DIR then
        File_util.directory_entries path
      else []
    with Unix.Unix_error ((Unix.ENOENT | Unix.ENOTDIR), _, _) -> []
  in
  let private_names =
    let private_dir = Filename.concat directory "__variants" in
    owned_directory_entries private_dir
    |> List.concat_map (fun label ->
        if label = "default" || String.starts_with ~prefix:"v-" label then
          let relative = Filename.concat "__variants" label in
          let dir = Filename.concat directory relative in
          owned_directory_entries dir |> List.map (Filename.concat relative)
        else [])
  in
  let names = names @ private_names in
  let files =
    names
    |> List.filter (fun name -> is_managed_basename (Filename.basename name))
    |> List.map (Filename.concat directory)
  in
  let state_names =
    List.filter (fun name -> state_extension (Filename.extension name)) names
  in
  (files, state_names)

(* Runs on any domain: one [stat] per artifact, and a header read per AST. *)
let read_state_entry directory name =
  let path = Filename.concat directory name in
  try
    let metadata = Unix.stat path in
    if metadata.Unix.st_kind = Unix.S_DIR then None
    else
      let header =
        match Filename.extension name with
        | ".ast" | ".iast" -> ast_header path
        | _ -> None
      in
      Some (({path; modified = metadata.Unix.st_mtime}, name), header)
  with Unix.Unix_error ((Unix.ENOENT | Unix.ENOTDIR), _, _) -> None

let module_key name =
  name |> Filename.remove_extension |> String.capitalize_ascii

let source_key = Platform.normalize_path_for_comparison

let add_module_artifact state (entry, name) =
  (match Filename.extension name with
  | ".cmj" | ".cmt" | ".cmti" ->
    Hashtbl.replace state.completion_by_path entry.path entry
  | _ -> ());
  if Filename.basename name = name then
    match Filename.extension name with
    | ".cmi" -> Hashtbl.replace state.cmi_by_module (module_key name) entry
    | ".cmt" -> Hashtbl.replace state.cmt_by_module (module_key name) entry
    | _ -> ()

let create directories =
  let state =
    {
      files_by_directory = Hashtbl.create (List.length directories);
      ast_sources_by_directory = Hashtbl.create (List.length directories);
      ast_dependencies = Hashtbl.create 64;
      ast_by_source = Hashtbl.create 64;
      cmi_by_module = Hashtbl.create 64;
      cmt_by_module = Hashtbl.create 64;
      completion_by_path = Hashtbl.create 64;
    }
  in
  let directories =
    directories
    |> List.sort_uniq String.compare
    |> List.map (fun directory -> (directory, read_directory directory))
  in
  (* A large project has thousands of artifacts, and reading them one after
     another was most of a small rebuild. *)
  let state_entries =
    directories
    |> List.concat_map (fun (directory, (_, state_names)) ->
        List.map (fun name -> (directory, name)) state_names)
    |> Parallel.map (fun (directory, name) -> read_state_entry directory name)
    |> Array.of_list
  in
  (* The entries keep the order of the names, so each directory's follow the
     previous directory's. *)
  let next_entry = ref 0 in
  directories
  |> List.iter (fun (directory, (files, state_names)) ->
      let count = List.length state_names in
      let state_entries =
        Array.sub state_entries !next_entry count
        |> Array.to_list |> List.filter_map Fun.id
      in
      next_entry := !next_entry + count;
      Hashtbl.replace state.files_by_directory directory files;
      let ast_sources =
        state_entries
        |> List.filter_map (fun ((entry, _), header) ->
            match header with
            | Some header ->
              Option.map
                (fun source -> (entry, source, header.Ast_header.dependencies))
                header.Ast_header.source
            | None -> None)
      in
      Hashtbl.replace state.ast_sources_by_directory directory
        (List.map
           (fun (entry, source, _) ->
             {ast_path = entry.path; source_path = source})
           ast_sources);
      List.iter
        (fun (entry, source, dependencies) ->
          Hashtbl.replace state.ast_dependencies entry.path dependencies;
          Hashtbl.replace state.ast_by_source (source_key source) entry)
        ast_sources;
      List.iter
        (fun (entry, _) -> add_module_artifact state entry)
        state_entries);
  state

let files state directory =
  Hashtbl.find_opt state.files_by_directory directory
  |> Option.value ~default:[]

let ast_sources state directory =
  Hashtbl.find_opt state.ast_sources_by_directory directory
  |> Option.value ~default:[]

let ast_dependencies state path =
  Hashtbl.find_opt state.ast_dependencies path |> Option.value ~default:[]

let ast state source = Hashtbl.find_opt state.ast_by_source (source_key source)

let cmi state key = Hashtbl.find_opt state.cmi_by_module key
let cmt state key = Hashtbl.find_opt state.cmt_by_module key

let replace_from_path table key path =
  try
    Hashtbl.replace table key {path; modified = (Unix.stat path).Unix.st_mtime}
  with Unix.Unix_error ((Unix.ENOENT | Unix.ENOTDIR), _, _) ->
    Hashtbl.remove table key

let refresh_cmi state ~key ~path =
  replace_from_path state.cmi_by_module key path

let completion state ~path = Hashtbl.find_opt state.completion_by_path path

let refresh_completion state ~path =
  replace_from_path state.completion_by_path path path

let refresh_cmt state ~key ~path =
  replace_from_path state.cmt_by_module key path

let refresh_ast state ~source ~path =
  replace_from_path state.ast_by_source (source_key source) path
