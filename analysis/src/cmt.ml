open Shared_types

let full_for_cmt ~module_name ~package ~uri cmt =
  match Shared.try_read_cmt cmt with
  | None -> None
  | Some infos ->
    let file = Process_cmt.file_for_cmt_infos ~module_name ~uri infos in
    let extra = Process_extra.get_extra ~file ~infos in
    Some {file; extra; package}

let full_for_incremental_cmt ~package ~module_name ~uri =
  if !Cfg.in_incremental_typechecking_mode then
    let path = Uri.to_path uri in
    let incremental_cmt_path =
      package.root_path ^ "/lib/rescript/incremental" ^ "/" ^ module_name
      ^
      match Files.classify_source_file path with
      | Resi -> ".cmti"
      | _ -> ".cmt"
    in
    match full_for_cmt ~module_name ~package ~uri incremental_cmt_path with
    | Some cmt_info ->
      if Debug.verbose () then
        Printf.printf "[cmt] Found incremental cmt: %s\n"
          (Filename.basename incremental_cmt_path);
      Some cmt_info
    | None -> None
  else None

(* A variant's saved CMT identifies its exact physical implementation. The
   incremental compiler mirrors that output path below the scratch directory. *)
let full_for_variant_incremental_cmt ~package ~module_name ~uri ~paths =
  if not !Cfg.in_incremental_typechecking_mode then None
  else
    Option.bind (get_cmt_path ~uri paths) (fun cmt ->
        let directory = Filename.dirname cmt in
        let basename = Filename.basename cmt in
        let incremental_cmt =
          if Uri.is_interface uri then
            Some
              (Filename.concat
                 (Filename.concat directory "incremental")
                 basename)
          else
            let variants = Filename.dirname directory in
            if Filename.basename variants <> "__variants" then None
            else
              let root = Filename.dirname variants in
              let scratch = Filename.concat root "incremental" in
              let relative =
                Filename.concat
                  (Filename.basename variants)
                  (Filename.concat (Filename.basename directory) basename)
              in
              Some (Filename.concat scratch relative)
        in
        Option.bind incremental_cmt (full_for_cmt ~module_name ~package ~uri))

let full_from_module_uri ~package ~module_name ~uri ~paths =
  let read_regular () =
    Option.bind (get_cmt_path ~uri paths)
      (full_for_cmt ~module_name ~package ~uri)
  in
  match paths with
  | VariantFamily _ -> (
    match
      full_for_variant_incremental_cmt ~package ~module_name ~uri ~paths
    with
    | Some cmt_info -> Some cmt_info
    | None -> read_regular ())
  | _ -> (
    match full_for_incremental_cmt ~package ~module_name ~uri with
    | Some cmt_info -> Some cmt_info
    | None -> read_regular ())

let full_from_uri ~state ~uri =
  let path = Uri.to_path uri in
  match Packages.get_package ~state ~uri with
  | None -> None
  | Some package -> (
    match Packages.module_and_paths_for_uri ~package ~uri with
    | Some (module_name, paths) ->
      full_from_module_uri ~package ~module_name ~uri ~paths
    | None -> (
      let module_name =
        Build_system.namespaced_name package.namespace
          (Find_files.get_name path)
      in
      match Hashtbl.find_opt package.paths_for_module module_name with
      | Some (VariantFamily _) -> None
      | _ -> (
        match full_for_incremental_cmt ~package ~module_name ~uri with
        | Some cmt_info -> Some cmt_info
        | None ->
          if Debug.verbose () then
            prerr_endline ("can't find module " ^ module_name);
          None)))

let full_from_module ~package ~module_name =
  Option.bind (Hashtbl.find_opt package.paths_for_module module_name)
  @@ fun paths ->
  let uri = get_uri paths in
  full_from_module_uri ~package ~module_name ~uri ~paths

let fulls_from_module ~package ~module_name =
  match Hashtbl.find_opt package.paths_for_module module_name with
  | None -> []
  | Some paths ->
    let uris = get_uris paths in
    uris
    |> List.filter_map (fun uri ->
        full_from_module_uri ~package ~module_name ~uri ~paths)

let load_full_cmt_from_path ~state ~path =
  let uri = Uri.from_path path in
  full_from_uri ~state ~uri

let load_cmt_infos_from_path ~state ~path =
  let uri = Uri.from_path path in
  match Packages.get_package ~state ~uri with
  | None -> None
  | Some package -> (
    match Packages.module_and_paths_for_uri ~package ~uri with
    | Some (_, paths) ->
      Option.bind (get_cmt_path ~uri paths) Shared.try_read_cmt
    | None -> None)
