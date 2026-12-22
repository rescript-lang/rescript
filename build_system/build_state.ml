module String_set = Set.Make (String)

type module_kind =
  | Source_module
  | Variant_contract
  | Variant_implementation
  | Namespace_map
type cmi_change = Cmi_changed | Cmi_unchanged | Cmi_change_unknown

type module_ = {
  key: string;
  kind: module_kind;
  mutable dependencies: string list;
  mutable dependents: String_set.t;
  mutable compile_dirty: bool;
  mutable last_compiled_cmi: float option;
  mutable last_compiled_cmt: float option;
}

type t = {modules: (string, module_) Hashtbl.t}

let create capacity = {modules = Hashtbl.create capacity}

let add state ~key ~kind ~last_compiled_cmi ~last_compiled_cmt =
  Hashtbl.add state.modules key
    {
      key;
      kind;
      dependencies = [];
      dependents = String_set.empty;
      compile_dirty = false;
      last_compiled_cmi;
      last_compiled_cmt;
    }

let find state key = Hashtbl.find_opt state.modules key

let find_exn state key =
  match find state key with
  | Some module_ -> module_
  | None -> raise (Invalid_argument ("unknown build module " ^ key))

let carry_forward_compile_dirty ~previous ~next ~same_source =
  Hashtbl.iter
    (fun key next_module ->
      match find previous key with
      | Some previous_module
        when previous_module.compile_dirty && same_source key ->
        next_module.compile_dirty <- true
      | Some _ | None -> ())
    next.modules

let has_complete_compile_assets module_ =
  match module_.kind with
  | Variant_implementation -> Option.is_some module_.last_compiled_cmt
  | Source_module | Variant_contract | Namespace_map ->
    Option.is_some module_.last_compiled_cmi
    && Option.is_some module_.last_compiled_cmt

let dependency_tree_compiled_after ?(namespace_freshness = Hashtbl.create 4)
    state module_ dependency =
  let rec latest_cmi dependency =
    match dependency.kind with
    | Source_module | Variant_contract -> dependency.last_compiled_cmi
    | Variant_implementation -> None
    | Namespace_map -> (
      match Hashtbl.find_opt namespace_freshness dependency.key with
      | Some modified -> modified
      | None ->
        let modified =
          dependency.dependencies
          |> List.fold_left
               (fun latest key ->
                 match (latest, latest_cmi (find_exn state key)) with
                 | None, member -> member
                 | latest, None -> latest
                 | Some latest, Some member -> Some (max latest member))
               None
        in
        Hashtbl.add namespace_freshness dependency.key modified;
        modified)
  in
  match (latest_cmi dependency, module_.last_compiled_cmt) with
  | Some dependency_time, Some module_time -> dependency_time > module_time
  | None, _ | _, None -> false

let set_dependencies state ~key dependencies =
  let module_ = find_exn state key in
  List.iter
    (fun dependency ->
      let dependency_module = find_exn state dependency in
      dependency_module.dependents <-
        String_set.remove key dependency_module.dependents)
    module_.dependencies;
  module_.dependencies <- dependencies;
  List.iter
    (fun dependency ->
      let dependency_module = find_exn state dependency in
      dependency_module.dependents <-
        String_set.add key dependency_module.dependents)
    dependencies

let mark_dependents_compile_dirty ?(visited = Hashtbl.create 8) state module_ =
  let rec mark dependent =
    if not (Hashtbl.mem visited dependent) then (
      Hashtbl.add visited dependent ();
      let dependent_module = find_exn state dependent in
      match dependent_module.kind with
      | Source_module | Variant_contract | Variant_implementation ->
        dependent_module.compile_dirty <- true
      | Namespace_map -> String_set.iter mark dependent_module.dependents)
  in
  String_set.iter mark module_.dependents

(* Changing which artifact is the logical import contract can affect callers
   that already copied a concrete value, even if a later CMI is identical.
   Preserve the full graph closure for those transitions rather than relying
   on direct CMI publication invalidation. The caller also receives the keys
   so it can invalidate their persisted freshness before continuing. *)
let mark_transitive_dependents_compile_dirty state module_ =
  let visited = Hashtbl.create 16 in
  let pending = Queue.create () in
  let add key =
    if not (Hashtbl.mem visited key) then (
      Hashtbl.add visited key ();
      Queue.add key pending)
  in
  String_set.iter add module_.dependents;
  while not (Queue.is_empty pending) do
    let dependent = find_exn state (Queue.take pending) in
    (match dependent.kind with
    | Namespace_map -> ()
    | Source_module | Variant_contract | Variant_implementation ->
      dependent.compile_dirty <- true);
    String_set.iter add dependent.dependents
  done;
  Hashtbl.to_seq_keys visited |> List.of_seq |> List.sort String.compare

let artifact_time = Option.map (fun entry -> entry.Compile_assets.modified)

let refresh_completion_time compile_assets path =
  Compile_assets.refresh_completion compile_assets ~path;
  Compile_assets.completion compile_assets ~path |> artifact_time

let record_published_cmi ?dirty_propagation state ~compile_assets module_ ~path
    change =
  match module_.kind with
  | Variant_implementation ->
    invalid_arg "a module variant implementation cannot publish a public CMI"
  | Source_module | Variant_contract | Namespace_map ->
    (match change with
    | Cmi_unchanged -> ()
    | Cmi_changed | Cmi_change_unknown ->
      mark_dependents_compile_dirty ?visited:dirty_propagation state module_);
    Compile_assets.refresh_cmi compile_assets ~key:module_.key ~path;
    let cmi_time =
      Compile_assets.cmi compile_assets module_.key |> artifact_time
    in
    module_.last_compiled_cmi <-
      (match module_.kind with
      | Variant_contract -> (
        let cmj_path = Filename.remove_extension path ^ ".cmj" in
        let cmj_time = refresh_completion_time compile_assets cmj_path in
        match (cmi_time, cmj_time) with
        | Some cmi, Some cmj -> Some (max cmi cmj)
        | _ -> None)
      | Source_module | Namespace_map -> cmi_time
      | Variant_implementation -> assert false)

let record_successful_compile ~compile_assets module_ ~cmt_path =
  module_.last_compiled_cmt <-
    (match module_.kind with
    | Variant_contract -> (
      let cmti = refresh_completion_time compile_assets cmt_path in
      match (module_.last_compiled_cmi, cmti) with
      | Some public_time, Some completed when completed >= public_time -> cmti
      | _ -> None)
    | Variant_implementation -> (
      let cmt_time = refresh_completion_time compile_assets cmt_path in
      let cmj_path = Filename.remove_extension cmt_path ^ ".cmj" in
      let cmj_time = refresh_completion_time compile_assets cmj_path in
      match (cmj_time, cmt_time) with
      | Some cmj, Some cmt when cmt >= cmj -> cmt_time
      | _ -> None)
    | Source_module | Namespace_map ->
      Compile_assets.refresh_cmt compile_assets ~key:module_.key ~path:cmt_path;
      Compile_assets.cmt compile_assets module_.key |> artifact_time);
  if
    (module_.kind = Variant_contract || module_.kind = Variant_implementation)
    && not (has_complete_compile_assets module_)
  then invalid_arg ("missing variant compile artifacts for " ^ module_.key);
  module_.compile_dirty <- false
