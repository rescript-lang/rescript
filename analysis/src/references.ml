open Shared_types

let debug_references = ref true
let maybe_log m = if !debug_references then Log.log ("[ref] " ^ m)

let check_pos (line, char)
    {Location.loc_start = {pos_lnum; pos_bol; pos_cnum}; loc_end} =
  if line < pos_lnum || (line = pos_lnum && char < pos_cnum - pos_bol) then
    false
  else if
    line > loc_end.pos_lnum
    || (line = loc_end.pos_lnum && char > loc_end.pos_cnum - loc_end.pos_bol)
  then false
  else true

let loc_items_for_pos ~extra pos =
  extra.loc_items |> List.filter (fun {loc; loc_type = _} -> check_pos pos loc)

let line_col_to_cmt_loc ~pos:(line, col) = (line + 1, col)

(** External references in namespaced projects are indexed by the public
  * namespace path, e.g. MyNamespace.MyModule1.myFunc1, while definitions live
  * in hidden compiled modules like MyModule1-MyNamespace.
  * We return the lookup key pair used by the external reference index.
  *)
let normalize_external_reference_key ~namespace ~module_name ~path =
  match namespace with
  | Some namespace when String.ends_with ~suffix:("-" ^ namespace) module_name
    ->
    let suffix_len = String.length namespace + 1 in
    let source_module_len = String.length module_name - suffix_len in
    let source_module = String.sub module_name 0 source_module_len in
    (namespace, source_module :: path)
  | _ -> (module_name, path)

let get_loc_item ~full ~pos ~debug =
  let log n msg = if debug then Printf.printf "get_loc_item #%d: %s\n" n msg in
  let pos = line_col_to_cmt_loc ~pos in
  let loc_items = loc_items_for_pos ~extra:full.extra pos in
  if !Log.verbose then
    print_endline
      ("loc_items:\n  "
      ^ (loc_items |> List.map loc_item_to_string |> String.concat "\n  "));
  let name_of li =
    match li.loc_type with
    | Typed (n, _, _) -> n
    | _ -> "NotFound"
  in
  match loc_items with
  | [
   ({loc_type = Typed (_, _, LocalReference _)} as li1);
   ({loc_type = Typed (_, _, _)} as li2);
  ]
    when li1.loc = li2.loc ->
    log 5
      "heuristic for JSX and compiler combined:\n\
       ~x becomes Props#x\n\
       heuristic for: [Props, x], give loc of `x`";
    if debug then Printf.printf "n1:%s n2:%s\n" (name_of li1) (name_of li2);
    Some li2
  | [
   ({loc_type = Typed (_, _, LocalReference (_, Value))} as li1);
   ({loc_type = Typed (_, _, Definition (_, Value))} as li2);
  ] ->
    log 7
      "heuristic for JSX on type-annotated labeled (~arg:t):\n\
       (~arg:t) becomes Props#arg\n\
       Props has the location range of arg:t\n\
       arg has the location range of arg\n\
       heuristic for: [Props, arg], give loc of `arg`";
    if debug then Printf.printf "n1:%s n2:%s\n" (name_of li1) (name_of li2);
    Some li2
  | [li1; li2; li3] when li1.loc = li2.loc && li2.loc = li3.loc ->
    (* Not currently testable on 9.1.4 *)
    log 8
      "heuristic for JSX with at most one child\n\
       heuristic for: [makeProps, make, createElement], give the loc of `make` ";
    Some li2
  | [li1; li2; li3; li4]
    when li1.loc = li2.loc && li2.loc = li3.loc && li3.loc = li4.loc ->
    log 9
      "heuristic for JSX variadic, e.g. <C> {x} {y} </C>\n\
       heuristic for: [React.null, makeProps, make, createElementVariadic], \
       give the loc of `make`";
    if debug then
      Printf.printf "n1:%s n2:%s n3:%s n4:%s\n" (name_of li1) (name_of li2)
        (name_of li3) (name_of li4);
    Some li3
  | li :: _ -> Some li
  | _ -> None

let declared_for_tip ~(stamps : Stamps.t) stamp (tip : Tip.t) =
  match tip with
  | Value ->
    Stamps.find_value stamps stamp
    |> Option.map (fun x -> {x with Declared.item = ()})
  | Field _ | Constructor _ | Type ->
    Stamps.find_type stamps stamp
    |> Option.map (fun x -> {x with Declared.item = ()})
  | Module ->
    Stamps.find_module stamps stamp
    |> Option.map (fun x -> {x with Declared.item = ()})

let get_field (file : File.t) stamp name =
  match Stamps.find_type file.stamps stamp with
  | None -> None
  | Some {item = {kind}} -> (
    match kind with
    | Record fields -> fields |> List.find_opt (fun f -> f.fname.txt = name)
    | _ -> None)

let get_constructor (file : File.t) stamp name =
  match Stamps.find_type file.stamps stamp with
  | None -> None
  | Some {item = {kind}} -> (
    match kind with
    | Variant constructors -> (
      match
        constructors
        |> List.find_opt (fun const -> const.Constructor.cname.txt = name)
      with
      | None -> None
      | Some const -> Some const)
    | _ -> None)

let exported_for_tip ~state ~env ~path ~package ~(tip : Tip.t) =
  match Resolve_path.resolve_path ~state ~env ~path ~package with
  | None ->
    Log.log ("Cannot resolve path " ^ path_to_string path);
    None
  | Some (env, name) -> (
    let kind =
      match tip with
      | Value -> Exported.Value
      | Field _ | Constructor _ | Type -> Exported.Type
      | Module -> Exported.Module
    in
    match Exported.find env.exported kind name with
    | None ->
      Log.log ("Exported not found for tip " ^ name ^ " > " ^ Tip.to_string tip);
      None
    | Some stamp -> Some (env, name, stamp))

(* The member at [path] in the module [module_name], which may be in another
   file than the module's own: its environment, name and stamp. *)
let resolve_global ~state ~package module_name path tip =
  match Process_cmt.file_for_module ~state ~package module_name with
  | None ->
    Log.log ("Cannot get module " ^ module_name);
    None
  | Some file ->
    let env = Query_env.from_file file in
    exported_for_tip ~state ~env ~path ~package ~tip

let defined_for_loc ~state ~file ~package loc_kind =
  let inner ~file stamp (tip : Tip.t) =
    match tip with
    | Constructor name -> (
      match get_constructor file stamp name with
      | None -> None
      | Some constructor ->
        Some (constructor.docstring, `Constructor constructor))
    | Field name ->
      Some
        ( (match get_field file stamp name with
          | None -> []
          | Some field -> field.docstring),
          `Field )
    | _ -> (
      maybe_log
        ("Trying for declared " ^ Tip.to_string tip ^ " " ^ string_of_int stamp
       ^ " in file " ^ Uri.to_string file.uri);
      match declared_for_tip ~stamps:file.stamps stamp tip with
      | None -> None
      | Some declared -> Some (declared.docstring, `Declared))
  in
  match loc_kind with
  | NotFound -> None
  | LocalReference (stamp, tip) | Definition (stamp, tip) ->
    inner ~file stamp tip
  | GlobalReference (module_name, path, tip) -> (
    maybe_log ("Getting global " ^ module_name);
    match resolve_global ~state ~package module_name path tip with
    | None -> None
    | Some (env, name, stamp) -> (
      maybe_log ("Getting for " ^ string_of_int stamp ^ " in " ^ name);
      match inner ~file:env.file stamp tip with
      | None ->
        Log.log "could not get defined";
        None
      | Some res ->
        maybe_log "Yes!! got it";
        Some res))

(* The other file of the same module: the .res of a .resi, or the .resi of a
   .res, if there is one. *)
let alternate_full ~state ~(file : File.t) ~package =
  match Hashtbl.find_opt package.paths_for_module file.module_name with
  | Some (IntfAndImpl {resi; res}) ->
    maybe_log
      ("alternate_full for " ^ file.module_name ^ " has both resi and res");
    let alternate_uri = if Uri.is_interface file.uri then res else resi in
    Cmt.full_from_uri ~state ~uri:(Uri.from_path alternate_uri)
  | Some (VariantFamily {resi}) when not (Uri.is_interface file.uri) ->
    Cmt.full_from_uri ~state ~uri:(Uri.from_path resi)
  | Some _ | None ->
    maybe_log ("alternate_full for " ^ file.module_name ^ " not found");
    None

(* The member of [alternate] at the path of [declared]. A path that resolves
   into another file, such as through an alias to a module of that file, gives
   a stamp of that file, which may be any member of [alternate]. *)
let alternate_member ~state ~package ~(alternate : full)
    (declared : _ Declared.t) tip =
  let env = Query_env.from_file alternate.file in
  let path = Module_path.to_path declared.module_path declared.name.txt in
  maybe_log ("find declared for path " ^ path_to_string path);
  match exported_for_tip ~state ~env ~path ~package ~tip with
  | Some (env, _name, stamp) when env.file.uri = alternate.file.uri ->
    declared_for_tip ~stamps:alternate.file.stamps stamp tip
  | Some _ | None -> None

(** Find alternative declaration: from res in case of interface, or from resi in case of implementation  *)
let alternate_declared ~state ~file ~package declared tip =
  Option.bind (alternate_full ~state ~file ~package) (fun alternate ->
      alternate_member ~state ~package ~alternate declared tip
      |> Option.map (fun declared ->
          (alternate.file, alternate.extra, declared)))

let rec resolve_module_reference ?(paths_seen = []) ~state ~file ~package
    (declared : Module.t Declared.t) =
  match declared.item with
  | Structure _ -> Some (file, Some declared)
  | Constraint (_moduleItem, module_type_item) ->
    resolve_module_reference ~paths_seen ~state ~file ~package
      {declared with item = module_type_item}
  | Ident path -> (
    let env = Query_env.from_file file in
    match Resolve_path.from_compiler_path ~env path with
    | NotFound -> None
    | Exported (env, name) -> (
      match Exported.find env.exported Exported.Module name with
      | None -> None
      | Some stamp -> (
        match Stamps.find_module env.file.stamps stamp with
        | None -> None
        | Some md -> Some (env.file, Some md)))
    | Global (module_name, path) -> (
      match Process_cmt.file_for_module ~state ~package module_name with
      | None -> None
      | Some file -> (
        let env = Query_env.from_file file in
        match Resolve_path.resolve_path ~state ~env ~package ~path with
        | None -> None
        | Some (env, name) -> (
          match Exported.find env.exported Exported.Module name with
          | None -> None
          | Some stamp -> (
            match Stamps.find_module env.file.stamps stamp with
            | None -> None
            | Some md -> Some (env.file, Some md)))))
    | Stamp stamp -> (
      match Stamps.find_module file.stamps stamp with
      | None -> None
      | Some ({item = Ident path} as md) when not (List.mem path paths_seen) ->
        (* avoid possible infinite loops *)
        resolve_module_reference ~state ~file ~package
          ~paths_seen:(path :: paths_seen) md
      | Some md -> Some (file, Some md))
    | GlobalMod name -> (
      match Process_cmt.file_for_module ~state ~package name with
      | None -> None
      | Some file -> Some (file, None)))

let validate_loc (loc : Location.t) (backup : Location.t) =
  if loc.loc_start.pos_cnum = -1 then
    if backup.loc_start.pos_cnum = -1 then
      {
        Location.loc_ghost = true;
        loc_start = {pos_cnum = 0; pos_lnum = 1; pos_bol = 0; pos_fname = ""};
        loc_end = {pos_cnum = 0; pos_lnum = 1; pos_bol = 0; pos_fname = ""};
      }
    else backup
  else loc

let resolve_module_definition ~state ~(file : File.t) ~package stamp =
  match Stamps.find_module file.stamps stamp with
  | None -> None
  | Some md -> (
    match resolve_module_reference ~state ~file ~package md with
    | None -> None
    | Some (file, declared) ->
      let loc =
        match declared with
        | None -> Uri.to_top_level_loc file.uri
        | Some declared -> validate_loc declared.name.loc declared.extent_loc
      in
      Some (file.uri, loc))

let rec definition ~state ~(file : File.t) ~package stamp (tip : Tip.t) =
  match tip with
  | Constructor name ->
    label_definition ~state ~file ~package stamp tip ~own:(fun () ->
        get_constructor file stamp name
        |> Option.map (fun (constructor : Constructor.t) ->
            (file.uri, constructor.cname.loc)))
  | Field name ->
    label_definition ~state ~file ~package stamp tip ~own:(fun () ->
        get_field file stamp name
        |> Option.map (fun field -> (file.uri, field.fname.loc)))
  | Module -> resolve_module_definition ~state ~file ~package stamp
  | _ -> (
    match declared_for_tip ~stamps:file.stamps stamp tip with
    | None -> None
    | Some declared ->
      let file_impl, declared_impl =
        match alternate_declared ~state ~package ~file declared tip with
        | Some (file_impl, _extra, declared_impl) when Uri.is_interface file.uri
          ->
          (file_impl, declared_impl)
        | _ -> (file, declared)
      in
      let loc = validate_loc declared_impl.name.loc declared_impl.extent_loc in
      let env = Query_env.from_file file_impl in
      let uri =
        Resolve_path.get_source_uri ~state ~env ~package
          declared_impl.module_path
      in
      maybe_log ("Inner uri " ^ Uri.to_string uri);
      Some (uri, loc))

(* The constructors and fields of an included type have no location: use
   those of the type it copies, and [own] for any other type. *)
and label_definition ~state ~file ~package stamp tip ~own =
  let last_values = Process_extra.last_values ~file in
  match Process_extra.include_origin ~file ~last_values stamp tip with
  | Origin origin when origin <> stamp ->
    definition ~state ~file ~package origin tip
  | Other_file (module_name, path) ->
    global_definition ~state ~package module_name path tip
  | Origin _ -> own ()

and global_definition ~state ~package module_name path tip =
  match resolve_global ~state ~package module_name path tip with
  | None -> None
  | Some (env, _name, stamp) ->
    (* oooh wht do I do if the stamp is inside a pseudo-file? *)
    maybe_log ("Got stamp " ^ string_of_int stamp);
    definition ~state ~file:env.file ~package stamp tip

let definition_for_loc_item ~state ~full:{file; package} loc_item =
  match loc_item.loc_type with
  | Typed (_, _, Definition (stamp, tip)) -> (
    maybe_log
      ("Typed Definition stamp:" ^ string_of_int stamp ^ " tip:"
     ^ Tip.to_string tip);
    match declared_for_tip ~stamps:file.stamps stamp tip with
    | None -> None
    | Some declared ->
      maybe_log ("Declared " ^ declared.name.txt);
      if declared.is_exported then (
        maybe_log ("exported, looking for alternate " ^ file.module_name);
        match alternate_declared ~state ~package ~file declared tip with
        | None -> None
        | Some (file, _extra, declared) ->
          let loc = validate_loc declared.name.loc declared.extent_loc in
          Some (file.uri, loc))
      else None)
  | Typed (_, _, NotFound)
  | LModule (NotFound | Definition (_, _))
  | TypeDefinition (_, _, _)
  | Constant _ ->
    None
  | TopLevelModule name -> (
    maybe_log ("Toplevel " ^ name);
    match Hashtbl.find_opt package.paths_for_module name with
    | None -> None
    | Some paths ->
      let uri = get_uri paths in
      Some (uri, Uri.to_top_level_loc uri))
  | LModule (LocalReference (stamp, tip))
  | Typed (_, _, LocalReference (stamp, tip)) ->
    maybe_log ("Local defn " ^ Tip.to_string tip);
    definition ~state ~file ~package stamp tip
  | LModule (GlobalReference (module_name, path, tip))
  | Typed (_, _, GlobalReference (module_name, path, tip)) ->
    maybe_log
      ("Typed GlobalReference module_name:" ^ module_name ^ " path:"
     ^ path_to_string path ^ " tip:" ^ Tip.to_string tip);
    global_definition ~state ~package module_name path tip

let dig_constructor ~state ~env ~package path =
  match Resolve_path.resolve_from_compiler_path ~state ~env ~package path with
  | NotFound -> None
  | Stamp stamp -> (
    match Stamps.find_type env.file.stamps stamp with
    | None -> None
    | Some t -> Some (env, t))
  | Exported (env, name) -> (
    match Exported.find env.exported Exported.Type name with
    | None -> None
    | Some stamp -> (
      match Stamps.find_type env.file.stamps stamp with
      | None -> None
      | Some t -> Some (env, t)))
  | _ -> None

let type_definition_for_loc_item ~state ~full:{file; package} loc_item =
  match loc_item.loc_type with
  | Constant _ | TopLevelModule _ | LModule _ -> None
  | TypeDefinition _ -> Some (file.uri, loc_item.loc)
  | Typed (_, typ, _) -> (
    let env = Query_env.from_file file in
    match Shared.dig_constructor typ with
    | None -> None
    | Some path -> (
      match dig_constructor ~state ~env ~package path with
      | Some (env, declared) ->
        let uri =
          Resolve_path.get_source_uri ~state ~env ~package declared.module_path
        in
        Some (uri, declared.item.decl.type_loc)
      | None -> None))

let is_visible (declared : _ Declared.t) =
  declared.is_exported
  &&
  let rec loop (v : Module_path.t) =
    match v with
    | File _ -> true
    | NotVisible -> false
    | IncludedModule (_, inner) -> loop inner
    | ExportedModule {module_path = inner} -> loop inner
  in
  loop declared.module_path

type references = {
  uri: Uri.t;
  loc_opt: Location.t option; (* None: reference to a toplevel module *)
}

(* The stamps that stand for the same declaration as [stamp]: the member it
   was included from, when that is in this file, and all included copies of
   that member. For a constructor or field, these are stamps of its type. The
   origin of an origin is itself, so these are the stamps with the origin of
   [stamp]. *)
let include_family ~(file : File.t) stamp (tip : Tip.t) =
  let include_origin =
    let last_values = Process_extra.last_values ~file in
    fun stamp -> Process_extra.include_origin ~file ~last_values stamp tip
  in
  let origin = include_origin stamp in
  let family = ref [stamp] in
  let add stamp _ =
    if include_origin stamp = origin then family := stamp :: !family
  in
  (match tip with
  | Value -> Stamps.iter_values add file.stamps
  | Module -> Stamps.iter_modules add file.stamps
  | Type | Field _ | Constructor _ -> Stamps.iter_types add file.stamps);
  (origin, List.sort_uniq compare !family)

(* A module and path under which other files record their uses of a member,
   and the module whose own file is not searched. A use is recorded under the
   path it is written with, e.g. Use.S.add for a functor application S in
   Use.res, or Dep.Utils.x for a module of the namespaced dependency Dep. So a
   use under another path that ends in [name] is also one of the member when
   the path resolves to [declaration]: whether the member is in the owner's
   interface, and its stamp. *)
type external_key = {
  owner: string;
  module_name: string;
  path: path;
  name: string;
  declaration: (bool * int) option;
}

(* The stamp under which [file] records the references to [tip]: for a
   constructor or field, [stamp] is the stamp of its type. *)
let tip_stamp ~(file : File.t) stamp (tip : Tip.t) =
  match tip with
  | Constructor name ->
    get_constructor file stamp name |> Option.map (fun x -> x.Constructor.stamp)
  | Field name -> get_field file stamp name |> Option.map (fun x -> x.stamp)
  | Value | Type | Module -> Some stamp

(* The references to [stamp] in its file, and the key of its uses in other
   files. *)
let references_in_file ~full:{file; extra; package} stamp (tip : Tip.t) =
  match tip_stamp ~file stamp tip with
  | None -> ([], [])
  | Some local_stamp -> (
    let locs =
      Hashtbl.find_opt extra.internal_references local_stamp
      |> Option.value ~default:[]
      |> List.map (fun loc -> {uri = file.uri; loc_opt = Some loc})
    in
    match declared_for_tip ~stamps:file.stamps stamp tip with
    | Some declared when is_visible declared ->
      let path = Module_path.to_path declared.module_path declared.name.txt in
      maybe_log ("Now checking path " ^ path_to_string path);
      let module_name, path =
        normalize_external_reference_key ~namespace:package.namespace
          ~module_name:file.module_name ~path
      in
      ( locs,
        [
          {
            owner = file.module_name;
            module_name;
            path;
            name = declared.name.txt;
            declaration = Some (Uri.is_interface file.uri, stamp);
          };
        ] )
    | Some _ | None ->
      maybe_log "Not visible";
      (locs, []))

(* The uses of [tip] that other files record under [keys], found in one pass
   over the project. The resolutions of paths are cached. *)
let external_references ~state ~package keys tip =
  let resolutions = Hashtbl.create 16 in
  let resolve module_name path =
    match Hashtbl.find_opt resolutions (module_name, path) with
    | Some resolved -> resolved
    | None ->
      let resolved =
        resolve_global ~state ~package module_name path tip
        |> Option.map (fun ((env : Query_env.t), _name, stamp) ->
            (env.file.module_name, (Uri.is_interface env.file.uri, stamp)))
      in
      Hashtbl.replace resolutions (module_name, path) resolved;
      resolved
  in
  let refers_to keys module_name path =
    keys
    |> List.exists (fun key ->
        (key.module_name = module_name && key.path = path)
        ||
        match (key.declaration, List.rev path) with
        | Some declaration, name :: _ when name = key.name ->
          resolve module_name path = Some (key.owner, declaration)
        | _ -> false)
  in
  package.project_files |> File_set.elements
  |> List.concat_map (fun module_name ->
      match List.filter (fun key -> key.owner <> module_name) keys with
      | [] -> []
      | keys ->
        Cmt.fulls_from_module ~package ~module_name
        |> List.concat_map (fun {file; extra} ->
            Hashtbl.fold
              (fun module_name refs acc ->
                (refs
                |> List.filter_map (fun (p, t, loc) ->
                    if t = tip && refers_to keys module_name p then
                      Some {uri = file.uri; loc_opt = Some loc}
                    else None))
                @ acc)
              extra.external_references []))

(* The families of [stamps] in [full]: their stamps, their references in this
   file, the keys of their uses in other files, and the members of other files
   they copy. *)
let families_in_file ~full stamps tip =
  let families =
    stamps |> List.map (fun stamp -> include_family ~file:full.file stamp tip)
  in
  let stamps = families |> List.concat_map snd |> List.sort_uniq compare in
  let locs, keys =
    stamps
    |> List.map (fun stamp -> references_in_file ~full stamp tip)
    |> List.split
  in
  let sources =
    families
    |> List.filter_map (fun (origin, _) ->
        match origin with
        | Process_extra.Other_file (module_name, path) ->
          Some (module_name, path)
        | Origin _ -> None)
  in
  (stamps, List.concat locs, List.concat keys, sources)

(* The visible members among [stamps] of [full], in the other file of the same
   module (.res or .resi). *)
let alternate_stamps ~state ~(full : full) stamps tip =
  let match_in ~(source : full) ~(alternate : full) stamps =
    stamps
    |> List.filter_map (fun stamp ->
        match declared_for_tip ~stamps:source.file.stamps stamp tip with
        | Some declared when is_visible declared ->
          alternate_member ~state ~package:source.package ~alternate declared
            tip
          |> Option.map (fun (declared : _ Declared.t) -> declared.stamp)
        | Some _ | None -> None)
  in
  let match_implementations source stamps implementations =
    implementations
    |> List.filter_map (fun (res, _) ->
        let uri = Uri.from_path res in
        if uri = full.file.uri then None
        else
          Cmt.full_from_uri ~state ~uri
          |> Option.map (fun alternate ->
              (alternate, match_in ~source ~alternate stamps)))
  in
  match
    Hashtbl.find_opt full.package.paths_for_module full.file.module_name
  with
  | Some (VariantFamily {implementations}) when Uri.is_interface full.file.uri
    ->
    match_implementations full stamps implementations
  | Some (VariantFamily {implementations}) -> (
    (* Siblings only match through a shared contract member, never by
       accidentally giving two private declarations the same name. *)
    match alternate_full ~state ~file:full.file ~package:full.package with
    | None -> []
    | Some interface ->
      let shared_stamps = match_in ~source:full ~alternate:interface stamps in
      (interface, shared_stamps)
      :: match_implementations interface shared_stamps implementations)
  | _ -> (
    match alternate_full ~state ~file:full.file ~package:full.package with
    | None -> []
    | Some alternate -> [(alternate, match_in ~source:full ~alternate stamps)])

(* The references to [stamp], its included copies and the member they copy
   that are found in their own files, and the keys of their uses in other
   files. The same family is gathered in the other file of the module (.res or
   .resi), and a member copied from another file is looked up there. *)
let rec family_references ~state ~visited ~full stamp tip =
  let mark_visited (file : File.t) stamps =
    stamps
    |> List.iter (fun stamp -> Hashtbl.replace visited (file.uri, stamp) ())
  in
  let stamps, locs, keys, sources = families_in_file ~full [stamp] tip in
  mark_visited full.file stamps;
  let alternate_locs, alternate_keys, alternate_sources =
    alternate_stamps ~state ~full stamps tip
    |> List.fold_left
         (fun (all_locs, all_keys, all_sources) (alternate, alternate_stamps) ->
           let alternate_family, locs, alternate_keys, sources =
             families_in_file ~full:alternate alternate_stamps tip
           in
           mark_visited alternate.file alternate_family;
           (* A member of another file at a different path, such as S.s for N.s in
         `module N: S`, is shared with other modules. Uses of that shared
         member are not uses of this particular member. *)
           let alternate_keys =
             alternate_keys
             |> List.map (fun alternate_key ->
                 if List.exists (fun key -> key.path = alternate_key.path) keys
                 then alternate_key
                 else {alternate_key with declaration = None})
           in
           (all_locs @ locs, all_keys @ alternate_keys, all_sources @ sources))
         ([], [], [])
  in
  let source_locs, source_keys =
    List.sort_uniq compare (sources @ alternate_sources)
    |> List.map (fun (module_name, path) ->
        global_family_references ~state ~visited ~package:full.package
          module_name path tip)
    |> List.split
  in
  ( locs @ alternate_locs @ List.concat source_locs,
    keys @ alternate_keys @ List.concat source_keys )

(* Include chains can reach a member of another file twice, e.g. when a .res
   and its .resi include it through different modules, or reach two members of
   one family. [visited] holds the members of the families already gathered,
   so each family is gathered once. *)
and global_family_references ~state ~visited ~package module_name path tip =
  match resolve_global ~state ~package module_name path tip with
  | Some (env, _name, stamp)
    when not (Hashtbl.mem visited (env.file.uri, stamp)) -> (
    match Cmt.full_from_module ~package ~module_name:env.file.module_name with
    | None -> ([], [])
    | Some full ->
      maybe_log
        ("Finding references for (global) " ^ Uri.to_string env.file.uri
       ^ " and stamp " ^ string_of_int stamp ^ " and tip " ^ Tip.to_string tip);
      family_references ~state ~visited ~full stamp tip)
  | Some _ | None -> ([], [])

let references_with_keys ~state ~package (locs, keys) tip =
  locs @ external_references ~state ~package (List.sort_uniq compare keys) tip

let for_local_stamp ~state ~full stamp tip =
  references_with_keys ~state ~package:full.package
    (family_references ~state ~visited:(Hashtbl.create 8) ~full stamp tip)
    tip

let all_references_for_loc_item ~state ~full:({file; package} as full) loc_item
    =
  match loc_item.loc_type with
  | TopLevelModule module_name ->
    let other_modules_references =
      package.project_files |> File_set.elements
      |> List.concat_map (fun module_name ->
          match Hashtbl.find_opt package.paths_for_module module_name with
          | Some (VariantFamily _) ->
            Cmt.fulls_from_module ~package ~module_name
          | _ -> Cmt.full_from_module ~package ~module_name |> Option.to_list)
      |> List.map (fun full ->
          match Hashtbl.find_opt full.extra.file_references module_name with
          | None -> []
          | Some locs ->
            locs |> Location_set.elements
            |> List.map (fun loc ->
                {
                  uri = Uri.from_path loc.Location.loc_start.pos_fname;
                  loc_opt = Some loc;
                }))
      |> List.flatten
    in
    let target_module_references =
      match Hashtbl.find_opt package.paths_for_module module_name with
      | None -> []
      | Some paths ->
        let module_src_to_ref src = {uri = Uri.from_path src; loc_opt = None} in
        get_src paths |> List.map module_src_to_ref
    in
    List.append target_module_references other_modules_references
  | Typed (_, _, NotFound) | LModule NotFound | Constant _ -> []
  | TypeDefinition (_, _, stamp) -> for_local_stamp ~state ~full stamp Type
  | Typed (_, _, (LocalReference (stamp, tip) | Definition (stamp, tip)))
  | LModule (LocalReference (stamp, tip) | Definition (stamp, tip)) ->
    maybe_log
      ("Finding references for " ^ Uri.to_string file.uri ^ " and stamp "
     ^ string_of_int stamp ^ " and tip " ^ Tip.to_string tip);
    for_local_stamp ~state ~full stamp tip
  | LModule (GlobalReference (module_name, path, tip))
  | Typed (_, _, GlobalReference (module_name, path, tip)) ->
    references_with_keys ~state ~package
      (global_family_references ~state ~visited:(Hashtbl.create 8) ~package
         module_name path tip)
      tip
