type cycle_info = {
  cycle: string list;
  blocked: string list;
  nodes_by_key: (string, cycle_node) Hashtbl.t;
}

and cycle_node = {
  key: string;
  package_root: string;
  source_path: string option;
  display_name: string;
}

type task_kind = Ordinary | Contract | Implementation of string option

type task = {kind: task_kind; source_path: string; paths: string list}

let task_key ~logical_key = function
  | Ordinary | Contract -> logical_key
  | Implementation label ->
    (* A graph-only identity; NUL cannot occur in a source/module name, and a
       configured label cannot contain the delimiter. No compiler request uses
       this key as a module name. *)
    "\000variant-implementation:"
    ^ Option.value ~default:"default" label
    ^ ":" ^ logical_key

let map_tasks f (module_ : Source.module_) =
  match module_.kind with
  | Source.Ordinary {implementation; interface} ->
    [
      f
        {
          kind = Ordinary;
          source_path = implementation;
          paths = implementation :: Option.to_list interface;
        };
    ]
  | Source.Variant_family {interface; implementations} ->
    let contract =
      f {kind = Contract; source_path = interface; paths = [interface]}
    in
    contract
    :: List.map
         (fun (member : Source.variant_implementation) ->
           f
             {
               kind = Implementation member.label;
               source_path = member.path;
               paths = [member.path];
             })
         implementations

let tasks module_ = map_tasks Fun.id module_

let task_for_source module_ path =
  tasks module_ |> List.find_opt (fun task -> List.mem path task.paths)

type module_node = {
  key: string;
  logical_key: string;
  logical_name: string;
  kind: task_kind;
  source_paths: string list;
  package_name: string;
  package_root: string;
  source_path: string;
  namespace: Config.namespace;
  visible_packages: (string, unit) Hashtbl.t;
  mutable raw_dependencies: string list;
}

type namespace_map = {
  key: string;
  compiler_name: string;
  namespace: string;
  package_name: string;
  package_root: string;
  members: string list;
}

let namespace_map_key package_root = "\000namespace:" ^ package_root

let dependency_head dependency =
  match String.split_on_char '.' dependency with
  | head :: _ -> head
  | [] -> dependency

let compiler_namespace (config : Config.t) =
  Config.namespace_compiler_name config.namespace

let validate_visible_namespaces ~(root_config : Config.t)
    (package_plans : Package_plan.t list) =
  let by_root = Hashtbl.create (List.length package_plans) in
  List.iter
    (fun (package : Package_plan.t) ->
      Hashtbl.replace by_root package.root package)
    package_plans;
  package_plans
  |> List.sort (fun first second ->
      String.compare first.Package_plan.root second.root)
  |> List.iter (fun consumer ->
      let visible =
        consumer
        :: (consumer.Package_plan.dependencies
           |> List.filter_map (fun dependency ->
               Hashtbl.find_opt by_root dependency.Package_plan.directory))
      in
      let namespaces = Hashtbl.create (List.length visible) in
      visible
      |> List.sort (fun first second ->
          String.compare first.Package_plan.root second.root)
      |> List.iter (fun package ->
          compiler_namespace package.Package_plan.compile_config
          |> Option.iter (fun namespace ->
              match Hashtbl.find_opt namespaces namespace with
              | None -> Hashtbl.add namespaces namespace package
              | Some previous when previous.Package_plan.root = package.root ->
                ()
              | Some previous ->
                let display package =
                  Printf.sprintf "%s (%s)" package.Package_plan.config.name
                    (Project_context.display_path ~root:root_config.root
                       package.root)
                in
                raise
                  (Project_context.Error
                     (Printf.sprintf
                        "Could not initialize build: Namespace %s is provided \
                         by both %s and %s while building %s. Give the \
                         packages distinct namespaces."
                        namespace (display previous) (display package)
                        (display consumer))))))

let resolve_dependency ~find_module ~find_namespace_maps (node : module_node)
    dependency =
  let raw_name = dependency_head dependency in
  let local_name =
    match
      (Config.namespace_name node.namespace, String.split_on_char '.' dependency)
    with
    | Some namespace, first :: second :: _ when first = namespace -> second
    | _ -> raw_name
  in
  let local_key = Config.namespaced_module_name node.namespace local_name in
  let is_visible (dependency_node : module_node) =
    Hashtbl.mem node.visible_packages dependency_node.package_name
  in
  match find_module local_key with
  | Some dependency_node when is_visible dependency_node -> [local_key]
  | _ when Config.namespace_name node.namespace = Some raw_name -> []
  | _ -> (
    match find_module raw_name with
    | Some dependency_node when is_visible dependency_node -> [raw_name]
    | _ -> (
      let explicit_namespaced_module =
        match String.split_on_char '.' dependency with
        | namespace :: module_name :: _ ->
          [module_name ^ "-" ^ namespace; module_name ^ "-@" ^ namespace]
          |> List.find_opt (fun key ->
              match find_module key with
              | Some dependency_node
                when Config.namespace_name dependency_node.namespace
                     = Some namespace
                     && is_visible dependency_node ->
                true
              | Some _ | None -> false)
        | _ -> None
      in
      match explicit_namespaced_module with
      | Some key -> [key]
      | None ->
        find_namespace_maps raw_name
        |> Option.value ~default:[]
        |> List.filter_map (fun (namespace_map : namespace_map) ->
            if Hashtbl.mem node.visible_packages namespace_map.package_name then
              Some namespace_map.key
            else None)))

let resolved_dependencies ~find_module ~find_namespace_maps (node : module_node)
    =
  let parsed =
    node.raw_dependencies
    |> List.concat_map
         (resolve_dependency ~find_module ~find_namespace_maps node)
  in
  let implicit_namespace_entry =
    match node.namespace with
    | Config.Namespace_with_entry {name = namespace; entry}
      when node.logical_name = entry ->
      find_namespace_maps namespace
      |> Option.value ~default:[]
      |> List.find_map (fun (namespace_map : namespace_map) ->
          if namespace_map.package_root = node.package_root then
            Some namespace_map.key
          else None)
      |> Option.to_list
    | Config.Namespace_with_entry _ | Config.Namespace _ | Config.No_namespace
      ->
      []
  in
  let dependencies =
    parsed @ implicit_namespace_entry
    |> List.filter (fun dependency -> dependency <> node.logical_key)
  in
  let dependencies =
    match node.kind with
    | Implementation _ -> node.logical_key :: dependencies
    | Ordinary | Contract -> dependencies
  in
  List.sort_uniq String.compare dependencies

let raw_dependencies ?(published_dependencies = fun _ -> None) ~artifact_dir
    ~parse_failed paths =
  let dependencies path =
    if parse_failed path then []
    else
      match published_dependencies path with
      | Some dependencies -> dependencies
      | None ->
        (Ast_header.read (Filename.concat artifact_dir (Source.ast_path path)))
          .dependencies
  in
  let names =
    match paths with
    | [path] -> dependencies path
    | _ -> List.concat_map dependencies paths
  in
  List.sort_uniq String.compare names

type initialized = {
  nodes: module_node list;
  namespace_maps: namespace_map list;
  build_state: Build_state.t;
  use_existing_ast_paths: string list;
}

let initialize ~(root_config : Config.t) ~package_plans ~compile_assets
    ~parsed_paths ~failed_parse_paths =
  let nodes = ref [] in
  let use_existing_ast_paths = ref [] in
  let modules =
    package_plans
    |> List.concat_map (fun (package : Package_plan.t) ->
        let visible_packages =
          Hashtbl.create (List.length package.dependencies + 1)
        in
        Hashtbl.replace visible_packages package.name ();
        List.iter
          (fun (dependency : Package_plan.dependency) ->
            Hashtbl.replace visible_packages dependency.declaration.name ())
          package.dependencies;
        List.concat_map
          (fun module_ ->
            map_tasks
              (fun task -> (package, visible_packages, module_, task))
              module_)
          package.modules)
  in
  (* Reading every module's AST header one after another was a large part of
     a small rebuild of a large project. *)
  let raw_dependencies =
    modules
    |> Parallel.map (fun ((package : Package_plan.t), _, _, (task : task)) ->
        raw_dependencies ~artifact_dir:package.artifact_dir
          ~published_dependencies:(fun path ->
            let path = Filename.concat package.root path in
            (* The published headers were read before this build parsed. *)
            if Hashtbl.mem parsed_paths path then None
            else
              Compile_assets.ast compile_assets path
              |> Option.map (fun (published : Compile_assets.entry) ->
                  Compile_assets.ast_dependencies compile_assets published.path))
          ~parse_failed:(fun path ->
            Hashtbl.mem failed_parse_paths (Filename.concat package.root path))
          task.paths)
  in
  let modified = Option.map (fun entry -> entry.Compile_assets.modified) in
  let completion path =
    Compile_assets.completion compile_assets ~path |> modified
  in
  List.iter2
    (fun ((package : Package_plan.t), visible_packages, module_, (task : task))
         raw_dependencies ->
      let logical_key =
        Source.compiler_basename package.compile_config module_.Source.name
      in
      let key = task_key ~logical_key task.kind in
      let last_compiled_cmi, last_compiled_cmt =
        match task.kind with
        | Ordinary ->
          ( Compile_assets.cmi compile_assets logical_key |> modified,
            Compile_assets.cmt compile_assets logical_key |> modified )
        | Contract ->
          let logical_base =
            Source.compiler_asset_basename package.compile_config
              (Source.logical_source_path module_)
          in
          let logical_asset extension =
            Filename.concat package.artifact_dir (logical_base ^ extension)
          in
          let cmi_time =
            match
              ( Compile_assets.cmi compile_assets logical_key |> modified,
                completion (logical_asset ".cmj") )
            with
            | Some cmi, Some cmj -> Some (max cmi cmj)
            | _ -> None
          in
          let completed =
            match (cmi_time, completion (logical_asset ".cmti")) with
            | Some public_time, Some marker when marker >= public_time ->
              Some marker
            | _ -> None
          in
          (cmi_time, completed)
        | Implementation label ->
          let logical_base =
            Source.compiler_asset_basename package.compile_config
              (Source.logical_source_path module_)
          in
          let private_asset extension =
            Filename.concat
              (Filename.concat package.artifact_dir
                 (Source.variant_artifact_dir label))
              (logical_base ^ extension)
          in
          (* An implementation has no public interface. A typed tree alone
             may be a failed/partially published compile, not completion. *)
          let compiled =
            match
              ( completion (private_asset ".cmj"),
                completion (private_asset ".cmt") )
            with
            | Some cmj, Some cmt when cmt >= cmj -> Some cmt
            | _ -> None
          in
          (None, compiled)
      in
      if
        Option.is_none last_compiled_cmt
        || (task.kind = Contract && Option.is_none last_compiled_cmi)
      then
        use_existing_ast_paths :=
          Filename.concat package.root task.source_path
          :: !use_existing_ast_paths;
      nodes :=
        ( {
            key;
            logical_key;
            logical_name = module_.name;
            kind = task.kind;
            source_paths = task.paths;
            package_name = package.name;
            package_root = package.root;
            source_path = task.source_path;
            namespace = package.compile_config.namespace;
            visible_packages;
            raw_dependencies;
          },
          last_compiled_cmi,
          last_compiled_cmt )
        :: !nodes)
    modules raw_dependencies;
  let nodes_with_assets =
    List.sort
      (fun ((first : module_node), _, _) (second, _, _) ->
        String.compare first.key second.key)
      !nodes
  in
  let nodes = List.map (fun (node, _, _) -> node) nodes_with_assets in
  let by_key : (string, module_node) Hashtbl.t =
    Hashtbl.create (List.length nodes)
  in
  List.iter
    (fun (node : module_node) ->
      match node.kind with
      | Implementation _ -> ()
      | Ordinary | Contract -> (
        match Hashtbl.find_opt by_key node.key with
        | None -> Hashtbl.add by_key node.key node
        | Some previous ->
          raise
            (Source.duplicate_error ~display_root:root_config.root "" node.key
               (Filename.concat previous.package_root previous.source_path)
               (Filename.concat node.package_root node.source_path))))
    nodes;
  let namespace_maps =
    package_plans
    |> List.filter_map (fun (package : Package_plan.t) ->
        let namespace = package.Package_plan.compile_config.namespace in
        let namespace_details =
          match namespace with
          | Config.No_namespace -> None
          | Config.Namespace name -> Some (name, name, None)
          | Config.Namespace_with_entry {name; entry} ->
            Some ("@" ^ name, name, Some entry)
        in
        namespace_details
        |> Option.map (fun (compiler_name, name, namespace_entry) ->
            let members =
              Source.namespace_members ~entry:namespace_entry package.modules
              |> List.map (fun module_ ->
                  Source.compiler_basename package.compile_config
                    module_.Source.name)
              |> List.sort_uniq String.compare
            in
            {
              key = namespace_map_key package.root;
              compiler_name;
              namespace = name;
              package_name = package.name;
              package_root = package.root;
              members;
            }))
  in
  let namespace_maps_by_name = Hashtbl.create (List.length namespace_maps) in
  List.iter
    (fun (namespace_map : namespace_map) ->
      let existing =
        Hashtbl.find_opt namespace_maps_by_name namespace_map.namespace
        |> Option.value ~default:[]
      in
      Hashtbl.replace namespace_maps_by_name namespace_map.namespace
        (namespace_map :: existing))
    namespace_maps;
  let source_graph_nodes =
    List.map
      (fun (node : module_node) ->
        ( node,
          resolved_dependencies ~find_module:(Hashtbl.find_opt by_key)
            ~find_namespace_maps:(Hashtbl.find_opt namespace_maps_by_name)
            node ))
      nodes
  in
  let build_state =
    Build_state.create
      (List.length source_graph_nodes + List.length namespace_maps)
  in
  List.iter
    (fun ((node : module_node), last_compiled_cmi, last_compiled_cmt) ->
      let kind =
        match node.kind with
        | Ordinary -> Build_state.Source_module
        | Contract -> Build_state.Variant_contract
        | Implementation _ -> Build_state.Variant_implementation
      in
      Build_state.add build_state ~key:node.key ~kind ~last_compiled_cmi
        ~last_compiled_cmt)
    nodes_with_assets;
  List.iter
    (fun (namespace_map : namespace_map) ->
      Build_state.add build_state ~key:namespace_map.key
        ~kind:Build_state.Namespace_map
        ~last_compiled_cmi:
          (Compile_assets.cmi compile_assets namespace_map.compiler_name
          |> modified)
        ~last_compiled_cmt:
          (Compile_assets.cmt compile_assets namespace_map.compiler_name
          |> modified))
    namespace_maps;
  List.iter
    (fun ((node : module_node), dependencies) ->
      Build_state.set_dependencies build_state ~key:node.key dependencies)
    source_graph_nodes;
  List.iter
    (fun (namespace_map : namespace_map) ->
      Build_state.set_dependencies build_state ~key:namespace_map.key
        namespace_map.members)
    namespace_maps;
  {
    nodes;
    namespace_maps;
    build_state;
    use_existing_ast_paths = !use_existing_ast_paths;
  }

let find_ordinary_cycle modules namespace_maps build_state =
  let nodes_by_key =
    Hashtbl.create (List.length modules + List.length namespace_maps)
  in
  List.iter
    (fun (node : module_node) ->
      let key = node.key in
      let module_name = node.logical_name in
      let display_name =
        match node.namespace with
        | Config.Namespace_with_entry {name = namespace; entry}
          when entry <> module_name ->
          namespace ^ "." ^ module_name
        | Config.Namespace namespace -> namespace ^ "." ^ module_name
        | Config.Namespace_with_entry _ | Config.No_namespace -> module_name
      in
      Hashtbl.add nodes_by_key key
        {
          key;
          package_root = node.package_root;
          source_path = Some node.source_path;
          display_name;
        })
    modules;
  List.iter
    (fun (namespace_map : namespace_map) ->
      let key = namespace_map.key in
      Hashtbl.add nodes_by_key key
        {
          key;
          package_root = namespace_map.package_root;
          source_path = None;
          display_name = namespace_map.compiler_name;
        })
    namespace_maps;
  let graph_nodes =
    Hashtbl.to_seq_values nodes_by_key
    |> List.of_seq
    |> List.sort (fun (first : cycle_node) second ->
        String.compare first.key second.key)
    |> List.map (fun (node : cycle_node) ->
        (node, (Build_state.find_exn build_state node.key).dependencies))
  in
  let name ((node : cycle_node), _) = node.key in
  let blocked_nodes = Graph.cycle_blocked_nodes graph_nodes ~name ~deps:snd in
  match blocked_nodes with
  | [] -> None
  | _ ->
    let cycle =
      match Graph.shortest_cycle blocked_nodes ~name ~deps:snd with
      | Some cycle -> cycle
      | None ->
        raise
          (Project_context.Error
             "cycle-blocked dependency graph contains no detectable cycle")
    in
    Some {cycle; blocked = List.map name blocked_nodes; nodes_by_key}

let find_variant_cycle modules namespace_maps build_state =
  (* The executable scheduling graph uses only the shared contract as an
     incoming dependency. For cycle policy, collapse every body's dependency
     edges back to its logical module, so earlier contract availability does
     not make mutual recursion legal. The implicit body-to-own-contract edge
     is not a source dependency. *)
  let nodes_by_key =
    Hashtbl.create (List.length modules + List.length namespace_maps)
  in
  let logical_modules = Hashtbl.create (List.length modules) in
  let logical_dependencies = Hashtbl.create (List.length modules) in
  let namespace_maps_by_name = Hashtbl.create (List.length namespace_maps) in
  List.iter
    (fun (namespace_map : namespace_map) ->
      let current =
        Hashtbl.find_opt namespace_maps_by_name namespace_map.namespace
        |> Option.value ~default:[]
      in
      Hashtbl.replace namespace_maps_by_name namespace_map.namespace
        (namespace_map :: current))
    namespace_maps;
  List.iter
    (fun (node : module_node) ->
      match node.kind with
      | Implementation _ -> ()
      | Ordinary | Contract ->
        Hashtbl.add logical_modules node.logical_key node;
        let module_name = node.logical_name in
        let display_name =
          match node.namespace with
          | Config.Namespace_with_entry {name = namespace; entry}
            when entry <> module_name ->
            namespace ^ "." ^ module_name
          | Config.Namespace namespace -> namespace ^ "." ^ module_name
          | Config.Namespace_with_entry _ | Config.No_namespace -> module_name
        in
        Hashtbl.add nodes_by_key node.key
          {
            key = node.key;
            package_root = node.package_root;
            source_path = Some node.source_path;
            display_name;
          })
    modules;
  List.iter
    (fun (node : module_node) ->
      let dependencies =
        (Build_state.find_exn build_state node.key).dependencies
      in
      let dependencies =
        match node.kind with
        | Ordinary -> dependencies
        | Contract | Implementation _ ->
          let dependencies =
            List.filter (fun key -> key <> node.logical_key) dependencies
          in
          (* A real reference to this family still creates a logical
             dependency on itself, unlike the implicit own-contract edge. *)
          let self_reference =
            List.exists
              (fun dependency ->
                resolve_dependency
                  ~find_module:(Hashtbl.find_opt logical_modules)
                  ~find_namespace_maps:(Hashtbl.find_opt namespace_maps_by_name)
                  node dependency
                |> List.mem node.logical_key)
              node.raw_dependencies
          in
          if self_reference then node.logical_key :: dependencies
          else dependencies
      in
      let existing =
        Hashtbl.find_opt logical_dependencies node.logical_key
        |> Option.value ~default:[]
      in
      Hashtbl.replace logical_dependencies node.logical_key
        (dependencies @ existing))
    modules;
  List.iter
    (fun (namespace_map : namespace_map) ->
      let key = namespace_map.key in
      Hashtbl.add nodes_by_key key
        {
          key;
          package_root = namespace_map.package_root;
          source_path = None;
          display_name = namespace_map.compiler_name;
        };
      Hashtbl.replace logical_dependencies key
        (Build_state.find_exn build_state key).dependencies)
    namespace_maps;
  let graph_nodes =
    Hashtbl.to_seq_values nodes_by_key
    |> List.of_seq
    |> List.sort (fun (first : cycle_node) second ->
        String.compare first.key second.key)
    |> List.map (fun (node : cycle_node) ->
        (node, Hashtbl.find logical_dependencies node.key))
  in
  let name ((node : cycle_node), _) = node.key in
  let blocked_nodes = Graph.cycle_blocked_nodes graph_nodes ~name ~deps:snd in
  match blocked_nodes with
  | [] -> None
  | _ ->
    let cycle =
      match Graph.shortest_cycle blocked_nodes ~name ~deps:snd with
      | Some cycle -> cycle
      | None ->
        raise
          (Project_context.Error
             "cycle-blocked dependency graph contains no detectable cycle")
    in
    let blocked_logical =
      List.map name blocked_nodes |> Build_state.String_set.of_list
    in
    let blocked =
      List.map name blocked_nodes
      @ List.filter_map
          (fun (node : module_node) ->
            match node.kind with
            | Implementation _
              when Build_state.String_set.mem node.logical_key blocked_logical
              ->
              Some node.key
            | Ordinary | Contract | Implementation _ -> None)
          modules
      |> List.sort_uniq String.compare
    in
    Some {cycle; blocked; nodes_by_key}

(* Without variant tasks the logical and executable graphs are identical.
   Do not allocate a second dependency graph for an ordinary build. *)
let find_cycle modules namespace_maps build_state =
  if List.for_all (fun (node : module_node) -> node.kind = Ordinary) modules
  then find_ordinary_cycle modules namespace_maps build_state
  else find_variant_cycle modules namespace_maps build_state
