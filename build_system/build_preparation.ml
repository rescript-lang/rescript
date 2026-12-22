exception Error = Project_context.Error

type result = {
  prepared: Build_session.prepared;
  cycle: Module_graph.cycle_info option;
}

let bundled_bsc_path root =
  try
    Toolchain.bundled_bsc ~cwd:(Sys.getcwd ()) ~executable:Sys.executable_name
      ~root ~find_package:Project_context.dependency_path
  with Toolchain.Error message -> raise (Error message)

let runtime_path root =
  try Toolchain.runtime ~find_package:(Project_context.dependency_path root)
  with Toolchain.Error message -> raise (Error message)

let run ~(root_config : Config.t) ~prod ~features ~warn_error ~filter ~watch
    ~(attempt : Build_attempt.t) ~parse_step ~on_cleanup =
  let workspace_config = Project_context.workspace_config_for root_config in
  let package_plans =
    Package_graph.discover ~root_config ~workspace_config ~prod ~features
      ~warn_error ~filter ~attempt
  in
  Module_graph.validate_visible_namespaces ~root_config package_plans;
  let runtime = runtime_path root_config.root in
  let source_map_args = Compiler_args.source_map_args workspace_config ~watch in
  let compiler_context =
    Compiler_info.make_context
      ~compiler_path:(bundled_bsc_path root_config.root)
      ~compiler_identity:Compiler_process.build_identity ~runtime_path:runtime
      ~source_map_args
      ~inherited_compiler_args:
        (workspace_config.jsx_args @ workspace_config.experimental_args)
      ~package_output_specs:
        (Compiler_info.package_output_specs workspace_config)
  in
  let variant_directories =
    package_plans
    |> List.filter_map (fun (package : Package_plan.t) ->
        if List.exists Source.is_variant_family package.modules then
          Some package.artifact_dir
        else None)
  in
  let previous_compile_assets =
    package_plans
    |> List.map (fun (package : Package_plan.t) -> package.artifact_dir)
    |> Compile_assets.create ~variant_directories
  in
  let dependents_by_raw_dependency = Hashtbl.create 64 in
  package_plans
  |> List.concat_map (fun (package : Package_plan.t) ->
      Compile_assets.ast_sources previous_compile_assets package.artifact_dir)
  |> List.iter (fun (ast_source : Compile_assets.ast_source) ->
      Compile_assets.ast_dependencies previous_compile_assets
        ast_source.ast_path
      |> List.iter (fun dependency ->
          let dependents =
            Hashtbl.find_opt dependents_by_raw_dependency dependency
            |> Option.value ~default:[]
          in
          Hashtbl.replace dependents_by_raw_dependency dependency
            (ast_source.ast_path :: dependents)));
  let invalidate_removed_module module_name =
    if not (Hashtbl.mem attempt.removed_modules module_name) then (
      Hashtbl.add attempt.removed_modules module_name ();
      Build_session.mark_module_removed attempt.session module_name;
      let dependent_asts =
        Hashtbl.find_opt dependents_by_raw_dependency module_name
        |> Option.value ~default:[]
      in
      (* A cleanup failure can end the attempt before dependency preparation
         records why consumers need recompilation. Invalidate their freshness
         markers when the attempt finishes so the next invocation cannot reuse
         them, while the current invocation can still compile from the existing
         AST and report the source-level missing-module error. *)
      Build_attempt.register_cleanup attempt (fun () ->
          List.iter Build_artifacts.invalidate_ast dependent_asts))
  in
  let transitioned_by_package = Hashtbl.create 8 in
  let cleanup_stale (package : Package_plan.t) =
    let cleanup =
      Build_artifacts.cleanup_stale
        ~artifact_files:
          (Compile_assets.files previous_compile_assets package.artifact_dir)
        ~ast_sources:
          (Compile_assets.ast_sources previous_compile_assets
             package.artifact_dir)
        ~root:package.root ~present_source_files:package.present_source_files
        ~on_removed_module:invalidate_removed_module package.compile_config
        package.modules
    in
    Hashtbl.replace transitioned_by_package package.root
      cleanup.transitioned_modules;
    cleanup
  in
  (* Outputs written under the previous package-specs are removed before the
     package is cleaned, because the new specs no longer name them. *)
  let remove_previous_spec_outputs (package : Package_plan.t) package_context =
    Compiler_info.changed_package_output_specs package_context package.config
    |> Option.iter (fun previous_specs ->
        let previous_config =
          Compiler_info.config_with_package_output_specs package.compile_config
            previous_specs
        in
        let previous_implementations =
          List.concat_map Source.implementation_paths package.modules
          @ (Compile_assets.ast_sources previous_compile_assets
               package.artifact_dir
            |> List.filter_map (fun (source : Compile_assets.ast_source) ->
                if Filename.check_suffix source.ast_path ".iast" then None
                else
                  Project_context.relative_to_opt package.root
                    source.source_path))
          |> List.sort_uniq String.compare
        in
        Build_artifacts.remove_public_outputs previous_config
          previous_implementations)
  in
  let cleanup_started = Unix.gettimeofday () in
  (* A package that needs cleaning has its stale outputs removed before its
     artifact directory is emptied, while its ASTs still identify which public
     outputs it owns. That cleanup result is final, so the second pass only
     cleans up the remaining packages. *)
  let cleanups_before_clean =
    List.map
      (fun (package : Package_plan.t) ->
        let package_context =
          Compiler_info.for_package compiler_context package.compile_config
        in
        let cleanup =
          if Compiler_info.needs_clean package_context package.config then (
            remove_previous_spec_outputs package package_context;
            let cleanup = cleanup_stale package in
            Build_artifacts.clean ~preserve_transitions:true package.config.root;
            attempt.compiler_cleaned <- true;
            Some cleanup)
          else None
        in
        File_util.ensure_dir package.artifact_dir;
        (* Recorded once the package matches this compiler, so that a failed
           or interrupted build does not clean it again. *)
        Compiler_info.write_package package_context package.config;
        (package, cleanup))
      package_plans
  in
  List.iter
    (fun ((package : Package_plan.t), cleanup) ->
      let cleanup =
        match cleanup with
        | Some cleanup -> cleanup
        | None -> cleanup_stale package
      in
      Build_attempt.set_cleanup_result attempt package.root cleanup;
      attempt.cleaned <- attempt.cleaned + List.length cleanup.removed_modules)
    cleanups_before_clean;
  let compile_assets =
    if attempt.compiler_cleaned || Hashtbl.length attempt.removed_modules > 0
    then
      package_plans
      |> List.map (fun (package : Package_plan.t) -> package.artifact_dir)
      |> Compile_assets.create ~variant_directories
    else previous_compile_assets
  in
  on_cleanup (Unix.gettimeofday () -. cleanup_started);
  let parse_started = Unix.gettimeofday () in
  let parse_entries =
    package_plans
    |> List.concat_map (fun (package : Package_plan.t) ->
        package.modules
        |> List.concat_map (fun module_ ->
            let paths = Source.source_paths module_ in
            let dirty_paths =
              paths
              |> List.filter (fun path ->
                  Build_freshness.source_is_not_older_than_ast compile_assets
                    ~root:package.root ~source_mtimes:package.source_mtimes path)
            in
            if dirty_paths <> [] then
              Output.debug ~verbosity:attempt.verbosity
                ("Generating AST for module: "
                ^ Source.compiler_basename package.compile_config
                    module_.Source.name);
            let group = package.root ^ "\000" ^ module_.Source.name in
            List.map (fun path -> (package, path, group)) dirty_paths))
  in
  let parse_completed =
    Output.Progress.start_grouped attempt.progress ~step:parse_step
      ~symbol:Platform.parse_symbol ~label:"Parsing"
      (List.map (fun (_, _, group) -> group) parse_entries)
  in
  let parse_results =
    parse_entries
    |> List.map (fun ((package : Package_plan.t), path, _) ->
        (package.artifact_dir, package.compile_config, path))
    |> Compiler_process.run_parses ?poll:attempt.process_poll
         ~on_complete:parse_completed
  in
  let parsed_paths = Hashtbl.create (List.length parse_entries) in
  let failed_parse_paths = Hashtbl.create 8 in
  List.iter2
    (fun ((package : Package_plan.t), path, _) result ->
      let absolute_path = Filename.concat package.root path in
      let outcome = Build_attempt.preliminary_parse result in
      Hashtbl.replace attempt.preliminary_parses absolute_path outcome;
      match outcome with
      | Build_attempt.Parse_failed _ ->
        Hashtbl.replace failed_parse_paths absolute_path ()
      | Build_attempt.Parsed_successfully _ ->
        Hashtbl.replace parsed_paths absolute_path ()
      | Build_attempt.Use_existing_ast -> ())
    parse_entries parse_results;
  let graph =
    Module_graph.initialize ~root_config ~package_plans ~compile_assets
      ~parsed_paths ~failed_parse_paths
  in
  List.iter
    (fun path ->
      if not (Hashtbl.mem attempt.preliminary_parses path) then
        Hashtbl.replace attempt.preliminary_parses path
          Build_attempt.Use_existing_ast)
    graph.use_existing_ast_paths;
  List.iter
    (fun (node : Module_graph.module_node) ->
      Build_session.add_global_module attempt.session node.key node)
    graph.nodes;
  List.iter
    (Build_session.add_namespace_map attempt.session)
    graph.namespace_maps;
  let nodes = graph.nodes in
  let namespace_maps = graph.namespace_maps in
  let build_state = graph.build_state in
  (* A logical contract change can invalidate consumers which had previously
     copied an implementation value through another module, even when public
     type signatures are unchanged. The transition receipt survives a failed or
     interrupted build, so this closure is recomputed until the build succeeds. *)
  package_plans
  |> List.iter (fun (package : Package_plan.t) ->
      let transitioned =
        Hashtbl.find_opt transitioned_by_package package.root
        |> Option.value ~default:[]
      in
      List.iter
        (fun name ->
          let key = Source.compiler_basename package.compile_config name in
          Build_state.find build_state key
          |> Option.iter (fun (state : Build_state.module_) ->
              state.compile_dirty <- true;
              ignore
                (Build_state.mark_transitive_dependents_compile_dirty
                   build_state state)))
        transitioned);
  let packages = Hashtbl.create (List.length package_plans) in
  List.iter
    (fun (package : Package_plan.t) ->
      let regular_dependency_dirs, development_dependency_dirs =
        List.fold_left
          (fun (regular, development) (dependency : Package_plan.dependency) ->
            let directory = Build_artifacts.artifact_dir dependency.directory in
            match dependency.kind with
            | Package_traversal.Regular -> (directory :: regular, development)
            | Package_traversal.Development ->
              (regular, directory :: development))
          ([], []) package.dependencies
        |> fun (regular, development) -> (List.rev regular, List.rev development)
      in
      let common_args dependency_dirs =
        Compiler_args.compiler_common_arguments
          ~project_root:package.compile_config.root
          ~config:package.compile_config ~runtime ~dependency_dirs ~watch
          ~gentype_dependency_args:package.gentype_dependency_args
      in
      Hashtbl.add packages package.root
        Package_plan.
          {
            regular_common_args = common_args regular_dependency_dirs;
            development_common_args =
              common_args (development_dependency_dirs @ regular_dependency_dirs);
          })
    package_plans;
  let prepared =
    Build_session.{compiler_context; compile_assets; build_state; packages}
  in
  Build_session.install_prepared attempt.session prepared;
  let cycle = Module_graph.find_cycle nodes namespace_maps build_state in
  Build_session.set_graph_cycle attempt.session cycle;
  attempt.parse_seconds <- Unix.gettimeofday () -. parse_started;
  {prepared; cycle}
