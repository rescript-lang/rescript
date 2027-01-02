open Shared_types

type resolution =
  | Exported of Query_env.t * file_path
  | Global of file_path * file_path list * Query_env.applied option
      (** The application holding the member, as in [Query_env.t]. *)
  | GlobalMod of file_path
  | NotFound
  | Stamp of int

let rec join_paths module_path path =
  match module_path with
  | Path.Pident ident -> (ident.stamp, ident.name, path)
  | Papply (fn_path, _argPath) -> join_paths fn_path path
  | Pdot (inner, name, _) -> join_paths inner (name :: path)

(* The identifier a path starts with. In an application path such as
   [F(X).t] that is [F]'s, like [join_paths] reads it. *)
let rec path_head = function
  | Path.Pident ident -> ident
  | Papply (fn_path, _arg_path) -> path_head fn_path
  | Pdot (inner, _, _) -> path_head inner

let rec make_path ~(env : Query_env.t) module_path =
  match env.applied with
  (* A type of a functor application names the other members by the
     identifiers of its signature, and anything else as the file applying the
     functor does. *)
  | Some applied -> (
    match Applied.binding_path applied (path_head module_path) with
    | Some prefix -> (
      (* Resolve the member from the application. *)
      let _stamp, name, path = join_paths module_path [] in
      match
        find_in_module ~env:applied.root_env ~name:applied.root_name
          (Module.Applied
             (applied.root_functor, Mty_signature applied.root_signature))
          (prefix @ (name :: path))
      with
      | None -> NotFound
      | Some (`Local (env, name)) -> Exported (env, name)
      | Some (`Global (module_name, full_path, applied)) ->
        Global (module_name, full_path, applied))
    | None ->
      make_local_path
        ~env:(Query_env.from_file applied.root_env.file)
        module_path)
  | None -> make_local_path ~env module_path

and make_local_path ~(env : Query_env.t) module_path =
  match module_path with
  | Path.Pident ident when ident.stamp == 0 -> GlobalMod ident.name
  | Pident ident -> Stamp ident.stamp
  | Papply (fn_path, _argPath) -> make_local_path ~env fn_path
  | Pdot (inner, name, _) -> (
    match join_paths inner [name] with
    | 0, module_name, path -> Global (module_name, path, None)
    | stamp, _moduleName, path -> (
      let res =
        match Stamps.find_module env.file.stamps stamp with
        | None -> None
        | Some {item = kind; name = {txt = name}} ->
          find_in_module ~env ~name kind path
      in
      match res with
      | None -> NotFound
      | Some (`Local (env, name)) -> Exported (env, name)
      | Some (`Global (module_name, full_path, applied)) ->
        Global (module_name, full_path, applied)))

and resolve_path_inner ~(env : Query_env.t) ~path =
  match path with
  | [] -> None
  | [name] -> Some (`Local (env, name))
  | sub_name :: sub_path -> (
    match Exported.find env.exported Exported.Module sub_name with
    | None -> None
    | Some stamp -> (
      match Stamps.find_module env.file.stamps stamp with
      | None -> None
      | Some {item} -> find_in_module ~env ~name:sub_name item sub_path))

(* [module_] is the module [name] of [env]. *)
and find_in_module ~(env : Query_env.t) ~name module_ path =
  match module_ with
  | Structure structure ->
    resolve_path_inner ~env:(Query_env.enter_structure env structure) ~path
  | Constraint (_, module1) -> find_in_module ~env ~name module1 path
  | Applied (functor_, Mty_signature signature) -> (
    (* The member is declared in the functor's body; its types are those of
       the application. A nested application's signature gives way to this
       one, which has this argument too. *)
    let outer applied =
      match Applied.holder ~env ~name functor_ signature path with
      | Some _ as holder -> holder
      | None -> applied
    in
    match find_in_module ~env ~name functor_ path with
    | Some (`Local (env, name)) ->
      Some (`Local (Query_env.set_applied_if_some env (outer None), name))
    | Some (`Global (module_name, full_path, applied)) ->
      Some (`Global (module_name, full_path, outer applied))
    | None -> None)
  | Applied (functor_, (Mty_functor _ | Mty_ident _ | Mty_alias _)) ->
    (* A partial application is the functor it applies. *)
    find_in_module ~env ~name functor_ path
  | Ident module_path -> (
    let stamp, module_name, full_path = join_paths module_path path in
    if stamp = 0 then Some (`Global (module_name, full_path, None))
    else
      match Stamps.find_module env.file.stamps stamp with
      | None -> None
      | Some {item; name = {txt = name}} ->
        find_in_module ~env ~name item full_path)

let rec resolve_path ~state ~env ~path ~package =
  Log.log ("resolve_path path:" ^ path_to_string path);
  match resolve_path_inner ~env ~path with
  | None -> None
  | Some result -> (
    match result with
    | `Local (env, name) -> Some (env, name)
    | `Global (module_name, full_path, applied) -> (
      Log.log
        ("resolve_path Global path:" ^ path_to_string full_path ^ " module:"
       ^ module_name);
      match Process_cmt.file_for_module ~state ~package module_name with
      | None -> None
      | Some file ->
        resolve_path ~state ~env:(Query_env.from_file file) ~path:full_path
          ~package
        |> Option.map (fun (env, name) ->
            (Query_env.set_applied_if_some env applied, name))))

let from_compiler_path ~(env : Query_env.t) path : resolution =
  match make_path ~env path with
  | Stamp stamp -> Stamp stamp
  | GlobalMod name -> GlobalMod name
  | NotFound -> NotFound
  | Exported (env, name) -> Exported (env, name)
  | Global (module_name, full_path, applied) ->
    Global (module_name, full_path, applied)

let resolve_module_from_compiler_path ~state ~env ~package path =
  match from_compiler_path ~env path with
  | Global (module_name, path, applied) -> (
    match Process_cmt.file_for_module ~state ~package module_name with
    | None -> None
    | Some file -> (
      let env = Query_env.from_file file in
      match resolve_path ~state ~env ~package ~path with
      | None -> None
      | Some (env, name) -> (
        let env = Query_env.set_applied_if_some env applied in
        match Exported.find env.exported Exported.Module name with
        | None -> None
        | Some stamp -> (
          match Stamps.find_module env.file.stamps stamp with
          | None -> None
          | Some declared -> Some (env, Some declared)))))
  | Stamp stamp -> (
    let env = Applied.stamp_env env in
    match Stamps.find_module env.file.stamps stamp with
    | None -> None
    | Some declared -> Some (env, Some declared))
  | GlobalMod module_name -> (
    match Process_cmt.file_for_module ~state ~package module_name with
    | None -> None
    | Some file ->
      let env = Query_env.from_file file in
      Some (env, None))
  | NotFound -> None
  | Exported (env, name) -> (
    match Exported.find env.exported Exported.Module name with
    | None -> None
    | Some stamp -> (
      match Stamps.find_module env.file.stamps stamp with
      | None -> None
      | Some declared -> Some (env, Some declared)))

let resolve_from_compiler_path ~state ~env ~package path =
  match from_compiler_path ~env path with
  | Global (module_name, path, applied) -> (
    let res =
      match Process_cmt.file_for_module ~state ~package module_name with
      | None -> None
      | Some file ->
        let env = Query_env.from_file file in
        resolve_path ~state ~env ~package ~path
    in
    match res with
    | None -> NotFound
    | Some (env, name) ->
      Exported (Query_env.set_applied_if_some env applied, name))
  | Stamp stamp -> Stamp stamp
  | GlobalMod _ -> NotFound
  | NotFound -> NotFound
  | Exported (env, name) -> Exported (env, name)

(* Like [resolve_module_from_compiler_path], but follows module aliases such
   as [module Make = Fn.MakeSet] to the module they name, and applications to
   the functor whose body declares their members. *)
let rec resolve_module_alias ~state ~env ~package path =
  match resolve_module_from_compiler_path ~state ~env ~package path with
  | Some (env, Some {item = Ident path | Applied (Ident path, _)}) ->
    resolve_module_alias ~state ~env ~package path
  | result -> result

let rec get_source_uri ~state ~(env : Query_env.t) ~package
    (path : Module_path.t) =
  match path with
  | File (uri, _moduleName) -> uri
  | NotVisible -> env.file.uri
  | IncludedModule (path, inner) -> (
    Log.log "INCLUDED MODULE";
    match resolve_module_alias ~state ~env ~package path with
    | None ->
      Log.log "NOT FOUND";
      get_source_uri ~state ~env ~package inner
    | Some (env, _declared) -> env.file.uri)
  | ExportedModule {module_path = inner} ->
    get_source_uri ~state ~env ~package inner
