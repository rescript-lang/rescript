open OUnit2

let check condition message = assert_bool message condition

let dependency_state_tests _context =
  let state = Build_state.create 2 in
  Build_state.add state ~key:"A" ~kind:Build_state.Source_module
    ~last_compiled_cmi:(Some 1.) ~last_compiled_cmt:(Some 2.);
  Build_state.add state ~key:"B" ~kind:Build_state.Source_module
    ~last_compiled_cmi:None ~last_compiled_cmt:None;
  Build_state.set_dependencies state ~key:"A" [];
  Build_state.set_dependencies state ~key:"B" ["A"];
  let a = Build_state.find_exn state "A" in
  let b = Build_state.find_exn state "B" in
  check
    (a.last_compiled_cmi = Some 1. && a.last_compiled_cmt = Some 2.)
    "compile asset timestamps initialize module state";
  check
    (Build_state.has_complete_compile_assets a)
    "both compile artifacts form a complete cached compile";
  check
    (not (Build_state.has_complete_compile_assets b))
    "a missing compile artifact requires compilation";
  check
    (not (Build_state.dependency_tree_compiled_after state b a))
    "a module without a prior CMT relies on its own dirty state";
  check
    (Build_state.String_set.equal a.dependents
       (Build_state.String_set.singleton "B")
    && b.dependencies = ["A"])
    "setting dependencies creates the reverse edge";
  Build_state.mark_dependents_compile_dirty state a;
  check b.compile_dirty "CMI changes preserve pending dependent work";
  b.last_compiled_cmt <- Some 0.5;
  check
    (Build_state.dependency_tree_compiled_after state b a)
    "dependency CMI timestamps invalidate older dependents";
  Build_state.set_dependencies state ~key:"B" [];
  check
    (Build_state.String_set.is_empty a.dependents && b.dependencies = [])
    "updating dependencies removes obsolete reverse edges";
  Build_state.set_dependencies state ~key:"B" ["A"];
  Build_state.set_dependencies state ~key:"B" ["A"];
  check
    (Build_state.String_set.equal a.dependents
       (Build_state.String_set.singleton "B")
    && b.dependencies = ["A"])
    "updating dependencies does not duplicate reverse edges";
  let namespace_state = Build_state.create 3 in
  Build_state.add namespace_state ~key:"A" ~kind:Build_state.Source_module
    ~last_compiled_cmi:None ~last_compiled_cmt:None;
  Build_state.add namespace_state ~key:"namespace"
    ~kind:Build_state.Namespace_map ~last_compiled_cmi:None
    ~last_compiled_cmt:None;
  Build_state.add namespace_state ~key:"Consumer"
    ~kind:Build_state.Source_module ~last_compiled_cmi:None
    ~last_compiled_cmt:None;
  Build_state.set_dependencies namespace_state ~key:"A" [];
  Build_state.set_dependencies namespace_state ~key:"namespace" ["A"];
  Build_state.set_dependencies namespace_state ~key:"Consumer" ["namespace"];
  let namespace = Build_state.find_exn namespace_state "namespace" in
  let consumer = Build_state.find_exn namespace_state "Consumer" in
  Build_state.mark_dependents_compile_dirty namespace_state
    (Build_state.find_exn namespace_state "A");
  check
    ((not namespace.compile_dirty) && consumer.compile_dirty)
    "namespace-map barriers propagate invalidation without scheduling map work";
  consumer.compile_dirty <- false;
  consumer.last_compiled_cmt <- Some 2.;
  (Build_state.find_exn namespace_state "A").last_compiled_cmi <- Some 3.;
  check
    (Build_state.dependency_tree_compiled_after namespace_state consumer
       namespace)
    "restart freshness traverses namespace-map members";
  let entry_source_path = "src/Entry.res" in
  let entry : Module_graph.module_node =
    {
      key = "Entry";
      logical_key = "Entry";
      logical_name = "Entry";
      kind = Module_graph.Ordinary;
      source_paths = [entry_source_path];
      package_name = "package";
      package_root = "root";
      source_path = entry_source_path;
      namespace =
        Config.Namespace_with_entry {name = "Namespace"; entry = "Entry"};
      visible_packages = Hashtbl.create 0;
      raw_dependencies = [];
    }
  in
  let namespace_map : Module_graph.namespace_map =
    {
      key = Module_graph.namespace_map_key "root";
      compiler_name = "@Namespace";
      namespace = "Namespace";
      package_name = "package";
      package_root = "root";
      members = [];
    }
  in
  let modules = Hashtbl.create 1 in
  Hashtbl.add modules entry.key entry;
  let namespace_maps = Hashtbl.create 1 in
  Hashtbl.add namespace_maps namespace_map.namespace [namespace_map];
  check
    (Module_graph.resolved_dependencies ~find_module:(Hashtbl.find_opt modules)
       ~find_namespace_maps:(Hashtbl.find_opt namespace_maps)
       entry
    = [namespace_map.key])
    "namespace entry implicitly depends on its namespace map"

let carries_forward_dirty_state_only_for_matching_sources _context =
  let previous = Build_state.create 2 in
  let next = Build_state.create 2 in
  List.iter
    (fun state ->
      List.iter
        (fun key ->
          Build_state.add state ~key ~kind:Build_state.Source_module
            ~last_compiled_cmi:(Some 1.) ~last_compiled_cmt:(Some 2.))
        ["Same"; "Renamed"])
    [previous; next];
  (Build_state.find_exn previous "Same").compile_dirty <- true;
  (Build_state.find_exn previous "Renamed").compile_dirty <- true;
  Build_state.carry_forward_compile_dirty ~previous ~next
    ~same_source:(fun key -> key = "Same");
  check (Build_state.find_exn next "Same").compile_dirty
    "blocked work survives a full rebuild for the same source";
  check
    (not (Build_state.find_exn next "Renamed").compile_dirty)
    "blocked work is not transferred to another source with the same key"

let variant_graph_tests _context =
  let visible_packages = Hashtbl.create 1 in
  Hashtbl.add visible_packages "package" ();
  let node logical_name kind source_path raw_dependencies :
      Module_graph.module_node =
    {
      key = Module_graph.task_key ~logical_key:logical_name kind;
      logical_key = logical_name;
      logical_name;
      kind;
      source_paths = [source_path];
      source_path;
      package_name = "package";
      package_root = "root";
      namespace = Config.No_namespace;
      visible_packages;
      raw_dependencies;
    }
  in
  let a = node "A" Module_graph.Contract "src/A.resi" [] in
  let a_ios =
    node "A" (Module_graph.Implementation (Some "ios")) "src/A.ios.res" ["B"]
  in
  let a_default = node "A" (Module_graph.Implementation None) "src/A.res" [] in
  let b = node "B" Module_graph.Contract "src/B.resi" [] in
  let b_android =
    node "B" (Module_graph.Implementation (Some "android")) "src/B.android.res"
      []
  in
  let consumer =
    node "Consumer" Module_graph.Ordinary "src/Consumer.res" ["A"]
  in
  let downstream =
    node "Downstream" Module_graph.Ordinary "src/Downstream.res" ["Consumer"]
  in
  let nodes = [a; a_ios; a_default; b; b_android; consumer; downstream] in
  let by_key = Hashtbl.create (List.length nodes) in
  let state = Build_state.create (List.length nodes) in
  List.iter
    (fun (node : Module_graph.module_node) ->
      Hashtbl.add by_key node.key node;
      let kind =
        match node.kind with
        | Ordinary -> Build_state.Source_module
        | Contract -> Build_state.Variant_contract
        | Implementation _ -> Build_state.Variant_implementation
      in
      Build_state.add state ~key:node.key ~kind
        ~last_compiled_cmi:
          (if kind = Build_state.Variant_implementation then None else Some 1.)
        ~last_compiled_cmt:(Some 2.))
    nodes;
  let update (node : Module_graph.module_node) =
    Build_state.set_dependencies state ~key:node.key
      (Module_graph.resolved_dependencies ~find_module:(Hashtbl.find_opt by_key)
         ~find_namespace_maps:(fun _ -> None)
         node)
  in
  List.iter update nodes;
  let state_of (node : Module_graph.module_node) =
    Build_state.find_exn state node.key
  in
  check
    ((state_of a).dependencies = [] && (state_of consumer).dependencies = ["A"])
    "a consumer waits only for the contract, never for a body";
  check
    ((state_of a_ios).dependencies = ["A"; "B"]
    && (state_of a_default).dependencies = ["A"])
    "each body depends on its own shared interface and its own imports";
  check
    (Build_state.has_complete_compile_assets (state_of a_ios))
    "private implementation completion does not require public CMI";
  check
    (Option.is_none (Module_graph.find_cycle nodes [] state))
    "an acyclic family arrangement is schedulable";
  Build_state.mark_dependents_compile_dirty state (state_of a_ios);
  check
    ((not (state_of consumer).compile_dirty)
    && not (state_of a_default).compile_dirty)
    "body changes do not invalidate callers or sibling implementations";
  let invalidated =
    Build_state.mark_transitive_dependents_compile_dirty state (state_of a)
  in
  check
    (List.mem a_ios.key invalidated
    && List.mem a_default.key invalidated
    && (state_of consumer).compile_dirty && (state_of downstream).compile_dirty
    && not (state_of b).compile_dirty)
    "logical contract identity changes invalidate the full consumer closure";
  (* Only B's Android body imports A, and only A's iOS body imports B.
     Neither interface contains the cycle, but the logical graph must reject
     it independent of which implementation a resolver might choose. *)
  b_android.raw_dependencies <- ["A"];
  update b_android;
  match Module_graph.find_cycle nodes [] state with
  | None ->
    assert_failure
      "family implementation dependencies must participate in cycle detection"
  | Some cycle ->
    check
      (cycle.cycle = ["A"; "B"; "A"])
      "diagnostics name logical modules, not private graph task keys";
    check
      (List.for_all
         (fun (node : Module_graph.module_node) ->
           List.mem node.key cycle.blocked)
         nodes)
      "both contracts, every body and all callers of a blocked family are \
       blocked"

let tests =
  "build_state_tests"
  >::: [
         "dependency state" >:: dependency_state_tests;
         "variant graph" >:: variant_graph_tests;
         "carry forward blocked work"
         >:: carries_forward_dirty_state_only_for_matching_sources;
       ]
