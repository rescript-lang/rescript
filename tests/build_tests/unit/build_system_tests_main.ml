open OUnit2

let () =
  run_test_tt_main
    ("build_system"
    >::: [
           Build_attempt_tests.tests;
           Build_artifacts_tests.tests;
           Build_file_tests.tests;
           Build_state_tests.tests;
           Clean_tests.tests;
           Cli_tests.tests;
           Compile_assets_tests.tests;
           Compiler_args_tests.tests;
           Compiler_args_tests.check_flags_tests;
           Compiler_info_tests.tests;
           Compiler_process_tests.tests;
           Compiler_scheduler_tests.tests;
           Config_tests.tests;
           File_util_tests.tests;
           Format_tests.tests;
           Native_watcher_tests.tests;
           Output_tests.tests;
           Package_metadata_tests.tests;
           Project_context_tests.tests;
           Source_tests.tests;
           Toolchain_tests.tests;
           Traversal_coverage_tests.tests;
           Unit_tests.tests;
           Warning_state_tests.tests;
           Watcher_tests.tests;
           Watcher_tests.edit_between_snapshots_tests;
         ])
