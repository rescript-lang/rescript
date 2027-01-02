let ( /+ ) = Filename.concat

let with_workspace f =
  let root = Filename.temp_file "module-resolution-" "" in
  Sys.remove root;
  let rec mkdir path =
    if not (Sys.file_exists path) then (
      mkdir (Filename.dirname path);
      Unix.mkdir path 0o755)
  in
  let rec remove path =
    if Sys.is_directory path then (
      Sys.readdir path |> Array.iter (fun name -> remove (path /+ name));
      Unix.rmdir path)
    else Sys.remove path
  in
  mkdir root;
  Fun.protect ~finally:(fun () -> remove root) (fun () -> f root mkdir)

let%expect_test "runtime resolution uses the compiler-selected runtime" =
  with_workspace (fun root mkdir ->
      let project = root /+ "project" in
      mkdir (project /+ "node_modules" /+ "@rescript" /+ "runtime");
      let compiler_runtime = root /+ "compiler-runtime" in
      mkdir compiler_runtime;
      Compiler_request_state.with_fresh (fun () ->
          Runtime_package.set_path compiler_runtime;
          let resolved =
            Analysis.Module_resolution.resolve_node_module_path
              ~start_path:project "@rescript/runtime"
          in
          Printf.printf "compiler runtime wins over project runtime: %b\n"
            (resolved = Some compiler_runtime);
          Runtime_package.set_path (root /+ "missing-runtime");
          Printf.printf "runtime resolution preserves the compiler path: %b\n"
            (Analysis.Module_resolution.resolve_node_module_path
               ~start_path:project "@rescript/runtime"
            = Some (Runtime_package.get_path ()))));
  [%expect
    {|
    compiler runtime wins over project runtime: true
    runtime resolution preserves the compiler path: true
    |}]

let%expect_test
    "dependency resolution walks node_modules, not package-manager caches" =
  with_workspace (fun root mkdir ->
      let project = root /+ "project" in
      mkdir project;
      let dependency = root /+ "node_modules" /+ "@scope" /+ "dependency" in
      mkdir dependency;
      List.iter
        (fun cache ->
          let cache_root =
            project /+ "node_modules" /+ cache /+ "node_modules"
          in
          mkdir (cache_root /+ "@scope" /+ "dependency");
          mkdir (cache_root /+ "@rescript" /+ "runtime"))
        [".deno"; ".pnpm"];
      Printf.printf "ancestor dependency resolves despite both caches: %b\n"
        (Analysis.Module_resolution.resolve_node_module_path ~start_path:project
           "@scope/dependency"
        = Some dependency);
      Compiler_request_state.with_fresh (fun () ->
          let compiler_runtime = root /+ "compiler-runtime" in
          Runtime_package.set_path compiler_runtime;
          Printf.printf "runtime ignores both package-manager caches: %b\n"
            (Analysis.Module_resolution.resolve_node_module_path
               ~start_path:project "@rescript/runtime"
            = Some compiler_runtime)));
  [%expect
    {|
    ancestor dependency resolves despite both caches: true
    runtime ignores both package-manager caches: true
    |}]
