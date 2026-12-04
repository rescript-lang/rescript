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
  | Some _ | None ->
    maybe_log ("alternate_full for " ^ file.module_name ^ " not found");
    None

(* The member at the path of [declared] in [alternate], and its file. A path
   can resolve into another file, such as through an alias to a module of that
   file: the member is then one of that file. *)
let alternate_member ~state ~package ~(alternate : File.t)
    (declared : _ Declared.t) tip =
  let env = Query_env.from_file alternate in
  let path = Module_path.to_path declared.module_path declared.name.txt in
  maybe_log ("find declared for path " ^ path_to_string path);
  match exported_for_tip ~state ~env ~path ~package ~tip with
  | Some (env, _name, stamp) ->
    declared_for_tip ~stamps:env.file.stamps stamp tip
    |> Option.map (fun declared -> (env.file, declared))
  | None -> None

(** Find alternative declaration: from res in case of interface, or from resi in case of implementation  *)
let alternate_declared ~state ~file ~package declared tip =
  Option.bind (alternate_full ~state ~file ~package) (fun alternate ->
      alternate_member ~state ~package ~alternate:alternate.file declared tip)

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
        | Some (file_impl, declared_impl) when Uri.is_interface file.uri ->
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
        | Some (file, declared) ->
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

(* A member, identified by its module, whether it is in the interface, and its
   stamp. A file can be read under different paths, such as ./src/A.res and
   src/A.res, so its uri does not identify it. *)
let member_key (file : File.t) stamp =
  (file.module_name, Uri.is_interface file.uri, stamp)

(* The member of the other file of a module (.res or .resi) at the path of a
   visible member. A path can lead elsewhere: through an alias, to the member
   the alias names, which is the same declaration; or through a module type,
   such as N.s to S.s for `module N: S`, to a member of the module type, which
   is shared with every module of that type. *)
type counterpart = Same of File.t * int | Shared of File.t * int

let rec in_module_type (module_path : Module_path.t) =
  match module_path with
  | ExportedModule {is_type = true} -> true
  | ExportedModule {module_path} | IncludedModule (_, module_path) ->
    in_module_type module_path
  | File _ | NotVisible -> false

(* The other file of the module of [file], without its references, read from
   the .cmt that the pass over files reads, so that stamps agree, e.g. with the
   incremental .cmt of a file being edited. Files are cached. *)
let alternate_file ~state ~package (file : File.t) =
  match Hashtbl.find_opt package.paths_for_module file.module_name with
  | Some (IntfAndImpl {resi; res} as paths) ->
    let uri = Uri.from_path (if Uri.is_interface file.uri then res else resi) in
    Process_cmt.file_for_cmt ~state ~module_name:file.module_name
      ~cmt:
        (Cmt.cmt_path_from_module_uri ~package ~module_name:file.module_name
           ~uri ~paths)
      ~uri
  | Some _ | None -> None

let counterpart ~state ~package (file : File.t) stamp tip =
  match declared_for_tip ~stamps:file.stamps stamp tip with
  | Some declared when is_visible declared -> (
    match alternate_file ~state ~package file with
    | None -> None
    | Some alternate -> (
      match alternate_member ~state ~package ~alternate declared tip with
      | Some (member_file, member)
        when Module_path.to_path member.module_path member.name.txt
             <> Module_path.to_path declared.module_path declared.name.txt
             && in_module_type member.module_path ->
        Some (Shared (member_file, member.stamp))
      | Some (member_file, member) -> Some (Same (member_file, member.stamp))
      | None -> None))
  | Some _ | None -> None

(* The declaration that the member [stamp] of [file] stands for: the member
   that its chain of includes copies, across files, and for a member of an
   interface, the same declaration in the implementation. A member of an
   implementation whose interface member is a copy, such as x for
   `module A: module type of Lib` in the interface, stands for what the copy
   stands for: renaming one of them needs renaming the other. For a
   constructor or field, [stamp] is the stamp of its type. [seen] guards
   against cycles. [include_origin] is [Process_extra.include_origin] for a
   file. *)
let rec root_declaration ~state ~package
    ~(include_origin : File.t -> int -> Tip.t -> Process_extra.include_origin)
    ~seen (file : File.t) stamp tip =
  if List.mem (member_key file stamp) seen then (file, stamp)
  else
    let seen = member_key file stamp :: seen in
    match include_origin file stamp tip with
    | Other_file (module_name, path) -> (
      match resolve_global ~state ~package module_name path tip with
      | Some (env, _name, source) ->
        root_declaration ~state ~package ~include_origin ~seen env.file source
          tip
      | None -> (file, stamp))
    | Origin origin when origin <> stamp ->
      root_declaration ~state ~package ~include_origin ~seen file origin tip
    | Origin _ -> (
      let is_copy (file : File.t) stamp =
        match include_origin file stamp tip with
        | Origin origin -> origin <> stamp
        | Other_file _ -> true
      in
      match counterpart ~state ~package file stamp tip with
      | Some (Same (other, other_stamp))
        when Uri.is_interface file.uri || is_copy other other_stamp ->
        root_declaration ~state ~package ~include_origin ~seen other other_stamp
          tip
      | Some (Same _ | Shared _) | None -> (file, stamp))

(* The stamp under which [file] records the references to [tip]: for a
   constructor or field, [stamp] is the stamp of its type. *)
let tip_stamp ~(file : File.t) stamp (tip : Tip.t) =
  match tip with
  | Constructor name ->
    get_constructor file stamp name |> Option.map (fun x -> x.Constructor.stamp)
  | Field name -> get_field file stamp name |> Option.map (fun x -> x.stamp)
  | Value | Type | Module -> Some stamp

(* The references to the member [stamp] of [file]: those of every member that
   stands for the same declaration, such as the copies an include makes, the
   member they copy and its counterpart in the interface, and the uses other
   files make of them, all found in one pass over the project and the module
   of the declaration.

   A use in another file is recorded under the path it is written with. It is
   one of the member when that is the path of one of these members, or when it
   resolves to one of them, e.g. Use.S.add for a functor application S in
   Use.res, or Dep.Utils.x for a module of the namespaced dependency Dep. Only
   paths ending in the member's name can. The roots of members and the
   resolutions of paths are cached. *)
let for_member ~state ~package (file : File.t) stamp (tip : Tip.t) =
  (* The last values of the file being scanned, built once for all its
     members: see [Process_extra.last_values]. A file loaded again is another
     [File.t], whose stamps can differ, so the file is compared physically. *)
  let scanned = ref None in
  let include_origin (file : File.t) stamp tip =
    let last_values =
      match !scanned with
      | Some (scanned_file, last_values) when scanned_file == file ->
        last_values
      | Some _ | None -> Process_extra.last_values ~file
    in
    Process_extra.include_origin ~file ~last_values stamp tip
  in
  let root_file, root_stamp =
    root_declaration ~state ~package ~include_origin ~seen:[] file stamp tip
  in
  let root = member_key root_file root_stamp in
  (* Whether the member [stamp] of [file] stands for the root. The cache holds
     keys, not files, which the pass drops once scanned. *)
  let roots = Hashtbl.create 16 in
  let is_root (file : File.t) stamp =
    match Hashtbl.find_opt roots (member_key file stamp) with
    | Some is_root -> is_root
    | None ->
      let root_file, root_stamp =
        root_declaration ~state ~package ~include_origin ~seen:[] file stamp tip
      in
      let is_root = member_key root_file root_stamp = root in
      Hashtbl.replace roots (member_key file stamp) is_root;
      is_root
  in
  let root_declared =
    declared_for_tip ~stamps:root_file.stamps root_stamp tip
  in
  (* The name that members and uses of the root have. None when the root has
     no such constructor or field, such as an extension constructor. *)
  let name =
    match (root_declared, tip_stamp ~file:root_file root_stamp tip) with
    | Some declared, Some _ -> Some declared.name.txt
    | Some _, None | None, (Some _ | None) -> None
  in
  let resolutions = Hashtbl.create 16 in
  let resolves_to_root module_name path =
    match Hashtbl.find_opt resolutions (module_name, path) with
    | Some resolved -> resolved
    | None ->
      let resolved =
        match resolve_global ~state ~package module_name path tip with
        | Some (env, _name, stamp) -> is_root env.file stamp
        | None -> false
      in
      Hashtbl.replace resolutions (module_name, path) resolved;
      resolved
  in
  (* The references in the query's own file come first, then those in other
     files of the declaration, then the uses. Each member's references are
     added once. *)
  let own = ref [] and internal = ref [] and keys = ref [] and uses = ref [] in
  let added = Hashtbl.create 8 in
  let add_references {file = member_file; extra} member =
    if not (Hashtbl.mem added (member_key member_file member)) then (
      Hashtbl.replace added (member_key member_file member) ();
      let references =
        if member_key member_file 0 = member_key file 0 then own else internal
      in
      match tip_stamp ~file:member_file member tip with
      | Some local_stamp ->
        Hashtbl.find_opt extra.internal_references local_stamp
        |> Option.value ~default:[]
        |> List.iter (fun loc ->
            references :=
              {uri = member_file.uri; loc_opt = Some loc} :: !references)
      | None -> ())
  in
  let add_member ({file} as full) member (declared : _ Declared.t) =
    add_references full member;
    if is_visible declared then (
      keys :=
        normalize_external_reference_key ~namespace:package.namespace
          ~module_name:file.module_name
          ~path:(Module_path.to_path declared.module_path declared.name.txt)
        :: !keys;
      (* A shared member only adds its own references. *)
      match counterpart ~state ~package file member tip with
      | Some (Shared (alternate, stamp)) -> (
        match
          Hashtbl.find_opt package.paths_for_module alternate.module_name
        with
        | Some paths -> (
          match
            Cmt.full_from_module_uri ~package ~module_name:alternate.module_name
              ~uri:alternate.uri ~paths
          with
          | Some alternate -> add_references alternate stamp
          | None -> ())
        | None -> ())
      | Some (Same _) | None -> ())
  in
  let scan ({file; extra} as full) =
    let candidate member (declared : _ Declared.t) =
      if Some declared.name.txt = name && is_root file member then
        add_member full member {declared with item = ()}
    in
    scanned := Some (file, Process_extra.last_values ~file);
    (match tip with
    | Value -> Stamps.iter_values candidate file.stamps
    | Module -> Stamps.iter_modules candidate file.stamps
    | Type | Field _ | Constructor _ -> Stamps.iter_types candidate file.stamps);
    scanned := None;
    extra.external_references
    |> Hashtbl.iter (fun module_name refs ->
        refs
        |> List.iter (fun (path, t, loc) ->
            match List.rev path with
            | last :: _ when t = tip && Some last = name ->
              uses := (module_name, path, file.uri, loc) :: !uses
            | _ -> ()))
  in
  (* Only the root's module can refer to a declaration that is not visible
     outside it, nor copy it. *)
  let modules =
    match root_declared with
    | Some declared when is_visible declared ->
      File_set.add root_file.module_name package.project_files
    | Some _ | None -> File_set.singleton root_file.module_name
  in
  modules
  |> File_set.add file.module_name
  |> File_set.elements
  |> List.iter (fun module_name ->
      Cmt.fulls_from_module ~package ~module_name |> List.iter scan);
  let keys = !keys in
  let uses =
    !uses |> List.rev
    |> List.filter_map (fun (module_name, path, uri, loc) ->
        if
          List.mem (module_name, path) keys || resolves_to_root module_name path
        then Some {uri; loc_opt = Some loc}
        else None)
  in
  List.rev !own @ List.rev !internal @ uses

let all_references_for_loc_item ~state ~full:{file; package} loc_item =
  match loc_item.loc_type with
  | TopLevelModule module_name ->
    let other_modules_references =
      package.project_files |> File_set.elements
      |> List.filter_map (fun module_name ->
          Cmt.full_from_module ~package ~module_name)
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
  | TypeDefinition (_, _, stamp) -> for_member ~state ~package file stamp Type
  | Typed (_, _, (LocalReference (stamp, tip) | Definition (stamp, tip)))
  | LModule (LocalReference (stamp, tip) | Definition (stamp, tip)) ->
    maybe_log
      ("Finding references for " ^ Uri.to_string file.uri ^ " and stamp "
     ^ string_of_int stamp ^ " and tip " ^ Tip.to_string tip);
    for_member ~state ~package file stamp tip
  | LModule (GlobalReference (module_name, path, tip))
  | Typed (_, _, GlobalReference (module_name, path, tip)) -> (
    match resolve_global ~state ~package module_name path tip with
    | Some (env, _name, stamp) -> for_member ~state ~package env.file stamp tip
    | None -> [])
