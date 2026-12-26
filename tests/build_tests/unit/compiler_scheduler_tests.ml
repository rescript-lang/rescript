open OUnit2

let check condition message = assert_bool message condition

let write_file = Test_support.write_file

let process_job () =
  let executable = Unix.realpath Sys.executable_name in
  Process.
    {program = executable; args = ["--process-result"; ""; ""; "0"]; cwd = "."}

let wait_for_release_job root =
  let executable = Unix.realpath Sys.executable_name in
  Process.{program = executable; args = ["--wait-for-release"; root]; cwd = "."}

let with_temp_dir = Test_support.with_temp_dir "build-system-scheduler-"

let with_single_domain action =
  let previous = Sys.getenv_opt "RESCRIPT_COMPILER_DOMAINS" in
  Fun.protect
    ~finally:(fun () ->
      match previous with
      | Some value -> Unix.putenv "RESCRIPT_COMPILER_DOMAINS" value
      | None -> Test_support.unsetenv "RESCRIPT_COMPILER_DOMAINS")
    (fun () ->
      Unix.putenv "RESCRIPT_COMPILER_DOMAINS" "1";
      action ())

let source name =
  let path = Filename.concat "src" (name ^ ".res") in
  Module_graph.{kind = Ordinary; source_path = path; paths = [path]}

let publication_tests =
  "compiler_scheduler_tests" >:: fun _context ->
  with_single_domain (fun () ->
      with_temp_dir (fun root ->
          let artifact_dir = Build_artifacts.artifact_dir root in
          File_util.ensure_dir artifact_dir;
          Compiler_log.initialize root;
          let a_source = source "A" in
          let b_source = source "B" in
          let c_source = source "C" in
          let build_state = Build_state.create 3 in
          List.iter
            (fun key ->
              Build_state.add build_state ~key ~kind:Build_state.Source_module
                ~last_compiled_cmi:(Some 0.) ~last_compiled_cmt:(Some 0.))
            ["A"; "B"; "C"];
          Build_state.set_dependencies build_state ~key:"B" ["A"];
          let a_state = Build_state.find_exn build_state "A" in
          let b_state = Build_state.find_exn build_state "B" in
          let c_state = Build_state.find_exn build_state "C" in
          a_state.compile_dirty <- true;
          c_state.compile_dirty <- true;
          let a_cmi = Filename.concat artifact_dir "A.cmi" in
          let b_cmi = Filename.concat artifact_dir "B.cmi" in
          let c_cmi = Filename.concat artifact_dir "C.cmi" in
          let a_ast = Filename.concat artifact_dir "A.ast" in
          write_file a_cmi "old interface";
          write_file b_cmi "dependent interface";
          Test_support.write_ast_header a_ast ~dependencies:[]
            ~source:"src/A.res";
          let compile_assets = Compile_assets.create [artifact_dir] in
          let fail_a_publication = ref true in
          let b_compilations = ref 0 in
          let c_compilations = ref 0 in
          let c_candidates_built = ref 0 in
          let scheduler_thread = Thread.id (Thread.self ()) in
          let output_inventory = Hashtbl.create 1 in
          let make_scheduled key source state cmi_path =
            Compiler_scheduler.create ~key
              ~dependencies:state.Build_state.dependencies ~source ~state
              ~artifact_dir ~cmi_path
              ~cmt_path:(Filename.remove_extension cmi_path ^ ".cmt")
              ~prepare:(fun () -> ())
              ~compile:(fun ~source_kind:_ _path ->
                if key = "B" then incr b_compilations;
                if key = "C" then (
                  check (not !fail_a_publication)
                    "independent work starts after A's publication failure";
                  incr c_compilations);
                Process.task (process_job ()))
              ~publish:(fun ~source_kind:_ _path _result ->
                write_file cmi_path
                  (if key = "A" then "new interface" else "dependent interface");
                if key = "A" && !fail_a_publication then (
                  fail_a_publication := false;
                  raise (Failure "later publication failed"));
                Compiler_scheduler.
                  {
                    stderr = "";
                    cmi_change =
                      (if key = "A" then Cmi_changed else Cmi_unchanged);
                  })
              ~record_published_outputs:(fun ~source_kind:_ _path ->
                check
                  (Thread.id (Thread.self ()) = scheduler_thread)
                  "the scheduler thread owns the shared output inventory";
                for index = 0 to 127 do
                  Hashtbl.replace output_inventory
                    (Printf.sprintf "%s-%d" key index)
                    ()
                done)
              ~post_build:(fun _ -> [])
              ~package_root:root ~is_local:true
              ~mark_warning:(fun _ -> ())
          in
          let run () =
            let candidates =
              [
                ("A", a_source, a_state, a_cmi, fun () -> ());
                ("B", b_source, b_state, b_cmi, fun () -> ());
                ( "C",
                  c_source,
                  c_state,
                  c_cmi,
                  fun () -> incr c_candidates_built );
              ]
              |> List.map (fun (key, source, state, cmi_path, on_make) ->
                  Compiler_scheduler.candidate ~key ~state ~warning_paths:[]
                    ~make:(fun () ->
                      on_make ();
                      make_scheduled key source state cmi_path))
            in
            Compiler_scheduler.run ~poll:None
              ~warning_state:(Warning_state.create ()) ~compile_assets
              ~build_state ~candidates
              ~mark_compiled:(fun () -> ())
              ~mark_had_warnings:(fun () -> ())
              ~progress:(Output.Progress.create ~enabled:false ~color:false)
              ~compile_step:"1/1" ~namespace_count:0 ~verbosity:0
          in
          let first_failed =
            try
              run ();
              false
            with Compiler_scheduler.Build_failure message ->
              Test_support.contains_text message "later publication failed"
          in
          check first_failed "a later publication failure is reported normally";
          check
            (Sys.file_exists a_ast && (Unix.stat a_ast).st_mtime < 2.)
            "failed completion invalidates durable freshness for a later \
             process, keeping the AST that this process may still compile";
          check b_state.compile_dirty
            "a published CMI change survives a later publication failure";
          check (!b_compilations = 0)
            "a dependent is not compiled during its dependency's failed attempt";
          check (!c_compilations = 1)
            "independent work completes after another module fails";
          run ();
          check
            (!b_compilations = 1 && not b_state.compile_dirty)
            "the retained dependent recompiles after publication recovers";
          check
            (Hashtbl.length output_inventory = 384)
            "scheduler-owned publication inventory updates survive table growth";
          check
            (!c_candidates_built = 1 && !c_compilations = 1)
            "a completed independent module remains fresh on retry";
          let interrupted_state = Build_state.create 1 in
          Build_state.add interrupted_state ~key:"Interrupted"
            ~kind:Build_state.Source_module ~last_compiled_cmi:(Some 0.)
            ~last_compiled_cmt:(Some 0.);
          let interrupted_module =
            Build_state.find_exn interrupted_state "Interrupted"
          in
          interrupted_module.compile_dirty <- true;
          let interrupted_ast =
            Filename.concat artifact_dir "Interrupted.ast"
          in
          let interrupted_cmi =
            Filename.concat artifact_dir "Interrupted.cmi"
          in
          let interrupted_hook_root = Filename.concat root "interrupted-hook" in
          Unix.mkdir interrupted_hook_root 0o755;
          Test_support.write_ast_header interrupted_ast ~dependencies:[]
            ~source:"src/Interrupted.res";
          let interrupted_candidate =
            Compiler_scheduler.candidate ~key:"Interrupted"
              ~state:interrupted_module ~warning_paths:[] ~make:(fun () ->
                Compiler_scheduler.create ~key:"Interrupted" ~dependencies:[]
                  ~source:(source "Interrupted") ~state:interrupted_module
                  ~artifact_dir ~cmi_path:interrupted_cmi
                  ~cmt_path:(Filename.remove_extension interrupted_cmi ^ ".cmt")
                  ~prepare:(fun () -> ())
                  ~compile:(fun ~source_kind:_ _path ->
                    Process.task (process_job ()))
                  ~publish:(fun ~source_kind:_ _path _result ->
                    write_file interrupted_cmi "published CMI";
                    Compiler_scheduler.{stderr = ""; cmi_change = Cmi_changed})
                  ~record_published_outputs:(fun ~source_kind:_ _path -> ())
                  ~post_build:(fun output ->
                    [
                      Compiler_scheduler.
                        {
                          output;
                          task =
                            Process.task
                              (wait_for_release_job interrupted_hook_root);
                        };
                    ])
                  ~package_root:root ~is_local:true
                  ~mark_warning:(fun _ -> ()))
          in
          let hook_interrupted =
            try
              Compiler_scheduler.run
                ~poll:
                  (Some
                     (fun () ->
                       if
                         Sys.file_exists
                           (Filename.concat interrupted_hook_root
                              "child-started")
                       then raise Exit))
                ~warning_state:(Warning_state.create ())
                ~compile_assets:(Compile_assets.create [artifact_dir])
                ~build_state:interrupted_state
                ~candidates:[interrupted_candidate]
                ~mark_compiled:(fun () -> ())
                ~mark_had_warnings:(fun () -> ())
                ~progress:(Output.Progress.create ~enabled:false ~color:false)
                ~compile_step:"1/1" ~namespace_count:0 ~verbosity:0;
              false
            with Exit -> true
          in
          check hook_interrupted "a running post-build hook can be interrupted";
          check
            ((Unix.stat interrupted_ast).st_mtime < 2.)
            "interrupted post-build invalidates persistent compiler freshness";
          let marker = Failure "copy after CMI failed" in
          match
            Compiler_scheduler.capture_publication (fun () ->
                raise
                  (Compiler_scheduler.Publication_failure
                     (marker, Compiler_scheduler.Cmi_changed)))
          with
          | Compiler_scheduler.Failed_after_cmi_publication
              {error; cmi_change = Compiler_scheduler.Cmi_changed}
            when error == marker ->
            ()
          | _ ->
            assert_failure
              "publication capture must retain a CMI change across later copy \
               failure"))

let variant_scheduler_tests =
  "variant contract scheduling" >:: fun _context ->
  with_single_domain (fun () ->
      with_temp_dir (fun root ->
          let artifact_dir = Build_artifacts.artifact_dir root in
          File_util.ensure_dir artifact_dir;
          Compiler_log.initialize root;
          let task kind path =
            Module_graph.{kind; source_path = path; paths = [path]}
          in
          let contract = task Module_graph.Contract "src/A.resi" in
          let ios =
            task (Module_graph.Implementation (Some "ios")) "src/A.ios.res"
          in
          let generic = task (Module_graph.Implementation None) "src/A.res" in
          let consumer = source "Consumer" in
          let ios_key = Module_graph.task_key ~logical_key:"A" ios.kind in
          let generic_key =
            Module_graph.task_key ~logical_key:"A" generic.kind
          in
          let cmi = Filename.concat artifact_dir "A.cmi" in
          let private_prefix label =
            Filename.concat
              (Filename.concat artifact_dir (Source.variant_artifact_dir label))
              "A"
          in
          let entries =
            [
              ( "A",
                Build_state.Variant_contract,
                contract,
                cmi,
                Filename.concat artifact_dir "A.cmti" );
              ( ios_key,
                Build_state.Variant_implementation,
                ios,
                cmi,
                private_prefix (Some "ios") ^ ".cmt" );
              ( generic_key,
                Build_state.Variant_implementation,
                generic,
                cmi,
                private_prefix None ^ ".cmt" );
              ( "Consumer",
                Build_state.Source_module,
                consumer,
                Filename.concat artifact_dir "Consumer.cmi",
                Filename.concat artifact_dir "Consumer.cmt" );
            ]
          in
          let build_state = Build_state.create 4 in
          List.iter
            (fun (key, kind, (task : Module_graph.task), _, cmt_path) ->
              File_util.ensure_dir (Filename.dirname cmt_path);
              Test_support.write_ast_header
                (Build_artifacts.ast_path ~artifact_dir task.source_path)
                ~dependencies:[] ~source:task.source_path;
              Build_state.add build_state ~key ~kind ~last_compiled_cmi:None
                ~last_compiled_cmt:None;
              (Build_state.find_exn build_state key).compile_dirty <- true;
              if key <> "A" then
                Build_state.set_dependencies build_state ~key ["A"])
            entries;
          let compile_assets = Compile_assets.create [artifact_dir] in
          let counts = Hashtbl.create 4 in
          let count key =
            Hashtbl.find_opt counts key |> Option.value ~default:0
          in
          let fail_ios = ref true in
          let candidate (key, _, (task : Module_graph.task), cmi_path, cmt_path)
              =
            let state = Build_state.find_exn build_state key in
            Compiler_scheduler.candidate ~key ~state ~warning_paths:[]
              ~make:(fun () ->
                Compiler_scheduler.create ~key ~dependencies:state.dependencies
                  ~source:task ~state ~artifact_dir ~cmi_path ~cmt_path
                  ~prepare:(fun () -> ())
                  ~compile:(fun ~source_kind _path ->
                    Hashtbl.replace counts key (count key + 1);
                    (match task.kind with
                    | Module_graph.Contract ->
                      check
                        (source_kind = Source.Interface)
                        "contract must compile only the shared interface"
                    | Ordinary | Implementation _ ->
                      check
                        (source_kind = Source.Implementation)
                        "a body or consumer compiles only its source";
                      check (Sys.file_exists cmi)
                        "body and consumer see the already published interface");
                    Process.task (process_job ()))
                  ~publish:(fun ~source_kind:_ _path _result ->
                    if key = ios_key && !fail_ios then
                      raise (Failure "iOS publication failed");
                    (match task.kind with
                    | Module_graph.Contract ->
                      write_file cmi_path "shared interface";
                      write_file
                        (Filename.remove_extension cmi_path ^ ".cmj")
                        "shared conservative CMJ"
                    | Ordinary -> write_file cmi_path "consumer interface"
                    | Implementation _ ->
                      write_file
                        (Filename.remove_extension cmt_path ^ ".cmj")
                        "private body CMJ");
                    write_file cmt_path "completed";
                    Compiler_scheduler.{stderr = ""; cmi_change = Cmi_changed})
                  ~record_published_outputs:(fun ~source_kind:_ _path -> ())
                  ~post_build:(fun _ -> [])
                  ~package_root:root ~is_local:true
                  ~mark_warning:(fun _ -> ()))
          in
          let run () =
            Compiler_scheduler.run ~poll:None
              ~warning_state:(Warning_state.create ()) ~compile_assets
              ~build_state
              ~candidates:(List.map candidate entries)
              ~mark_compiled:(fun () -> ())
              ~mark_had_warnings:(fun () -> ())
              ~progress:(Output.Progress.create ~enabled:false ~color:false)
              ~compile_step:"1/1" ~namespace_count:0 ~verbosity:0
          in
          let failed =
            try
              run ();
              false
            with Compiler_scheduler.Build_failure message ->
              Test_support.contains_text message "iOS publication failed"
          in
          check failed "a failed implementation fails the overall build";
          check
            (List.for_all (fun (key, _, _, _, _) -> count key = 1) entries)
            "contract and independent tasks each ran once";
          check
            ((Build_state.find_exn build_state ios_key).compile_dirty
            && (not (Build_state.find_exn build_state generic_key).compile_dirty)
            && not (Build_state.find_exn build_state "Consumer").compile_dirty)
            "successful sibling and consumer are not dirtied by a body failure";
          fail_ios := false;
          run ();
          check
            (count ios_key = 2
            && count generic_key = 1
            && count "A" = 1
            && count "Consumer" = 1)
            "retry compiles only the failed private body";
          check
            (Option.is_none
               (Build_state.find_exn build_state ios_key).last_compiled_cmi
            && Build_state.has_complete_compile_assets
                 (Build_state.find_exn build_state ios_key))
            "implementation has its own completion marker, not a public CMI";
          check
            (File_util.read_file cmi = "shared interface")
            "the shared interface was never overwritten by a private body"))

let tests =
  "compiler_scheduler_tests" >::: [publication_tests; variant_scheduler_tests]
