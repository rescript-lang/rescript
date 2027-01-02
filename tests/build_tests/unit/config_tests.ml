open OUnit2

let check condition message = assert_bool message condition

let write_file = Test_support.write_file

let contains = Test_support.contains_text

let count_occurrences text fragment =
  let text_length = String.length text in
  let fragment_length = String.length fragment in
  let rec loop index count =
    if index + fragment_length > text_length then count
    else if String.sub text index fragment_length = fragment then
      loop (index + fragment_length) (count + 1)
    else loop (index + 1) count
  in
  if fragment_length = 0 then 0 else loop 0 0

let rejects path contents fragment =
  write_file path contents;
  try
    ignore (Config.load path);
    false
  with Config.Error message -> contains message fragment

let has_diagnostic config field =
  List.exists
    (fun message -> contains message ("'" ^ field ^ "'"))
    config.Config.diagnostics

let rec contains_adjacent left right = function
  | current :: next :: _ when current = left && next = right -> true
  | _ :: rest -> contains_adjacent left right rest
  | [] -> false

let with_config_file test _context =
  let root = Filename.temp_file "build-system-config-" "" in
  Sys.remove root;
  Unix.mkdir root 0o755;
  let root = Unix.realpath root in
  Fun.protect
    ~finally:(fun () -> File_util.remove_tree root)
    (fun () ->
      let path = Filename.concat root "rescript.json" in
      test ~root ~path)

let loading_tests =
  with_config_file (fun ~root ~path ->
      let missing_path = Filename.concat root "missing.json" in
      check
        (try
           ignore (Config.load missing_path);
           false
         with Config.Error message ->
           contains message "Could not read"
           && count_occurrences message missing_path = 1)
        "missing configuration files produce contextual config errors";
      let directory_path = Filename.concat root "config-directory" in
      Unix.mkdir directory_path 0o755;
      check
        (try
           ignore (Config.load directory_path);
           false
         with Config.Error message ->
           contains message "Could not read"
           && count_occurrences message directory_path = 1)
        "configuration directories produce contextual config errors";
      write_file path {|{"name":"missing-sources"}|};
      let config = Config.load path in
      check
        (not config.sources_defined)
        "an omitted sources field remains distinguishable for package warnings";
      let project = Filename.concat root "project" in
      let shared = Filename.concat root "shared" in
      Unix.mkdir project 0o755;
      Unix.mkdir shared 0o755;
      let shared_config = Filename.concat shared "rescript.json" in
      write_file shared_config {|{"name":"symlinked-config"}|};
      let symlinked_config = Filename.concat project "rescript.json" in
      (if Test_support.symlink_if_supported shared_config symlinked_config then
         let config = Config.load symlinked_config in
         check (config.root = project)
           "a configuration symlink does not relocate the project root");
      write_file path {|{"name":"empty-sources","sources":[]}|};
      let config = Config.load path in
      check config.sources_defined
        "an explicit empty sources field does not trigger the missing-field \
         warning";
      File_util.ensure_dir (Filename.concat root "src/dev");
      write_file (Filename.concat root "src/dev/Foo.res") "let value = 1\n";
      write_file path
        {|{"name":"overlap","sources":[{"dir":"src","subdirs":true},{"dir":"src/dev","type":"dev"}]}|};
      let config = Config.load path in
      check
        (not (Config.source_is_dev config "src/dev/Foo.res"))
        "the first applicable source declaration determines development scope";
      write_file path
        {|{"name":"overlap","sources":[{"dir":"src/dev","type":"dev"},{"dir":"src","subdirs":true}]}|};
      let config = Config.load path in
      check
        (Config.source_is_dev config "src/dev/Foo.res")
        "development scope follows source declaration order";
      write_file path
        {|{"name":"@testrepo/deprecated-config","namespace":true}|};
      let config = Config.load path in
      check
        (config.namespace = Config.Namespace "TestrepoDeprecatedConfig")
        "a boolean namespace is derived from a scoped package name";
      write_file path
        {|{"name":"namespace-test","namespace":"some.namespace/name_here"}|};
      let config = Config.load path in
      check
        (config.namespace = Config.Namespace "SomenamespaceName_here")
        "namespace punctuation is normalized while decoding";
      let namespace_with_entry namespace =
        write_file path
          (Printf.sprintf
             {|{"name":"namespace-test","namespace":%S,"namespace-entry":"Entry"}|}
             namespace);
        Config.namespace_name (Config.load path).namespace
      in
      List.iter
        (fun (namespace, expected) ->
          check
            (namespace_with_entry namespace = Some expected)
            (Printf.sprintf "namespace %S with an entry is named %s" namespace
               expected))
        [
          ("my_lib", "MyLib");
          ("my-lib", "MyLib");
          ("myLib", "MyLib");
          ("HTTPServer", "HttpServer");
          ("FOO", "FOO");
        ];
      write_file path
        {|{
          "name": "unknown-fields",
          "sources": {"dir": "src", "nested-source-key": true},
          "package-specs": {
            "module": "esmodule",
            "nested-package-key": true
          },
          "warnings": {"nested-warning-key": true},
          "jsx": {"nested-jsx-key": true},
          "sourceMap": {
            "enabled": "always",
            "mode": "linked",
            "nested-map-key": true
          },
          "gentypeconfig": {"nested-gentype-key": true},
          "js-post-build": {"cmd": "true", "nested-post-key": true},
          "top-key": true
        }|};
      let config = Config.load path in
      List.iter
        (fun field ->
          check
            (has_diagnostic config field)
            ("missing unknown-field diagnostic for " ^ field))
        [
          "warnings.?.nested-warning-key";
          "jsx.?.nested-jsx-key";
          "gentypeconfig.?.nested-gentype-key";
          "js-post-build.?.nested-post-key";
          "top-key";
        ];
      List.iter
        (fun field ->
          check
            (not (has_diagnostic config field))
            ("unexpected unknown-field diagnostic for " ^ field))
        [
          "sources.?.nested-source-key";
          "package-specs.?.nested-package-key";
          "sourceMap.?.nested-map-key";
        ];
      write_file path
        {|{"name":"different-outputs","package-specs":[{"module":"esmodule","in-source":true,"suffix":".js"},{"module":"commonjs","in-source":false,"suffix":".js"}]}|};
      let config = Config.load path in
      check
        (List.length config.package_specs = 2)
        "the same suffix is allowed in different output locations";
      write_file path
        {|{"name":"gentype-precedence","package-specs":{"module":"commonjs"},"gentypeconfig":{"module":"esmodule"}}|};
      let config = Config.load path in
      check
        (contains_adjacent "-bs-gentype-module" "esmodule" config.gentype_args)
        "an explicit GenType module overrides package-specs")

let gentype_discovery_tests =
  with_config_file (fun ~root ~path ->
      let source_dir = Filename.concat root "src" in
      let shim_dir = Filename.concat source_dir "shims" in
      Unix.mkdir source_dir 0o755;
      Unix.mkdir shim_dir 0o755;
      write_file path
        {|{"name":"gentype-subdirs","sources":{"dir":"src","subdirs":true},"gentypeconfig":{}}|};
      let config = Config.load path in
      let attempt =
        Build_attempt.create_full ~warning_state:(Warning_state.create ())
          ~process_poll:None
          ~progress:(Output.Progress.create ~enabled:false ~color:false)
          ~verbosity:0
      in
      let package =
        Package_graph.discover ~root_config:config ~workspace_config:config
          ~prod:false ~features:None ~warn_error:None ~filter:None ~attempt
        |> List.hd
      in
      check
        (contains_adjacent "-bs-gentype-source-dir"
           (Filename.concat "src" "shims")
           package.compile_config.gentype_args)
        "GenType recursively includes directories that may contain TypeScript \
         shims";
      write_file path {|{"name":"no-gentype"}|};
      let config = Config.load path in
      check (config.gentype_args = [])
        "GenType arguments are absent without gentypeconfig";
      write_file path {|{"name":"ignored-payload","ignored-dirs":true}|};
      let config = Config.load path in
      check
        (has_diagnostic config "ignored-dirs")
        "unsupported ignored-dirs payloads are diagnosed but not decoded")

let validation_tests =
  with_config_file (fun ~root ~path ->
      write_file path
        {|{"name":"jsx-obsolete","jsx":{"version":4,"mode":true,"v3-dependencies":"react","mode":"classic"}}|};
      let config = Config.load path in
      check
        (config.jsx_args = ["-bs-jsx"; "4"] && config.diagnostics = [])
        "obsolete jsx.mode and jsx.v3-dependencies are ignored with any value";
      write_file path
        {|{"name":"namespace-entry-without-namespace","namespace-entry":"Entry"}|};
      let rejected =
        try
          ignore (Config.load path);
          false
        with Config.Error message -> contains message "requires a namespace"
      in
      check rejected "namespace-entry requires namespace configuration";
      write_file path {|{"name":"unsupported-jsx","jsx":{"version":3}}|};
      let rejected =
        try
          ignore (Config.load path);
          false
        with Config.Error message -> contains message "jsx.version"
      in
      check rejected "unsupported JSX versions are rejected without panicking";
      List.iter
        (fun field ->
          write_file path
            (Printf.sprintf
               {|{"name":"jsx-file-path","jsx":{"version":4,"%s":"./OwnDom"}}|}
               field);
          let rejected =
            try
              ignore (Config.load path);
              false
            with Config.Error message ->
              message
              = Printf.sprintf
                  {|%s: field "jsx.%s" must be a module or the path of one, such as "MyLib" or "MyLib.Jsx", but it is "./OwnDom"|}
                  path field
          in
          check rejected
            ("jsx." ^ field ^ " rejects a value that is not a module path"))
        ["module"; "elements"];
      write_file path {|{"name":"_","namespace":true}|};
      let rejected =
        try
          ignore (Config.load path);
          false
        with Config.Error message ->
          message
          = path
            ^ {|: namespace "_" derived from package name "_" is not a valid module name; set "namespace" to a valid module name or rename the package|}
      in
      check rejected "a namespace must be a valid module name";
      write_file path
        {|{"name":"internal-path","path":"ignored","gentypeconfig":{}}|};
      let alias_dir = Filename.concat root "alias" in
      Unix.mkdir alias_dir 0o755;
      let aliased_path =
        Filename.concat alias_dir
          (Filename.concat Filename.parent_dir_name "rescript.json")
      in
      let config = Config.load aliased_path in
      check
        (config.path = Unix.realpath path)
        "config loading canonicalizes a noncanonical path alias";
      check
        (config.root = Unix.realpath root)
        "the package root uses the canonical config path")

let compiler_job_tests =
  with_config_file (fun ~root ~path ->
      write_file path {|{"name":"compiler-jobs","gentypeconfig":{}}|};
      let config = Config.load path in
      let source = Filename.concat root "src/A.res" in
      let artifact_dir = Filename.concat config.root "lib/rescript" in
      File_util.ensure_dir artifact_dir;
      File_util.ensure_dir (Filename.dirname source);
      write_file source "let value = 1\n";
      let parse_job =
        Compiler_process.parse_request ~artifact_dir ~config "src/A.res"
      in
      let module_ =
        Source.
          {
            name = "A";
            kind =
              Source.Ordinary {implementation = "src/A.res"; interface = None};
            is_dev = false;
          }
      in
      let compile_job =
        Compiler_process.compile_request ~artifact_dir ~config
          ~target:Compiler_args.Ordinary
          ~common_args:
            (Compiler_args.compiler_common_arguments ~project_root:config.root
               ~config ~runtime:"runtime" ~dependency_dirs:[] ~watch:false
               ~gentype_dependency_args:[])
          module_ ~source_kind:Source.Implementation "src/A.res"
      in
      let rec argument_after expected = function
        | argument :: value :: _ when argument = expected -> Some value
        | _ :: rest -> argument_after expected rest
        | [] -> None
      in
      check
        (parse_job.Compiler_process.cwd = compile_job.Compiler_process.cwd
        && parse_job.cwd = artifact_dir)
        "parser and compiler jobs derive the same canonical working directory";
      check
        (argument_after "-bs-project-root" compile_job.args = Some config.root)
        "the compiler project-root argument uses the canonical job root")

let compiler_argument_tests =
  with_config_file (fun ~root:_ ~path ->
      write_file path {|{"name":"internal-path","path":false}|};
      let config = Config.load path in
      check
        (List.exists
           (fun diagnostic -> contains diagnostic "unknown field 'path'")
           config.diagnostics)
        "the internal path field is ignored as unknown configuration";
      check
        (config.path = Unix.realpath path)
        "the config filename remains authoritative over an ignored path field";
      write_file path
        {|{"name":"flag-whitespace","compiler-flags":["  -w  +A  "]}|};
      let config = Config.load path in
      check
        (config.compiler_flags = ["-w"; "+A"])
        "compiler flag whitespace does not create empty subprocess arguments";
      write_file path
        {|{
          "name": "argument-order",
          "compiler-flags": ["-open Belt"],
          "warnings": {"number": "+A"},
          "jsx": {"version": 4},
          "sourceMap": {"enabled": "always", "mode": "hidden"},
          "gentypeconfig": {},
          "experimental-features": {"LetUnwrap": true}
        }|};
      let config = Config.load path in
      check
        (Compiler_args.parser_flags config
        = [
            "-bs-jsx";
            "4";
            "-enable-experimental";
            "LetUnwrap";
            "-w";
            "+A";
            "-open";
            "Belt";
          ])
        "parser arguments follow phase ordering";
      check
        (Compiler_args.compiler_flags ~watch:false config
        = [
            "-bs-jsx";
            "4";
            "-bs-source-map";
            "hidden";
            "-open";
            "Belt";
            "-w";
            "+A";
            "-bs-gentype";
            "-enable-experimental";
            "LetUnwrap";
          ])
        "compiler arguments follow phase ordering";
      let source_dir source_kind path =
        let rec source_dir = function
          | "-bs-source-dir" :: dir :: _ -> Some dir
          | _ :: rest -> source_dir rest
          | [] -> None
        in
        source_dir
          (Compiler_args.compiler_arguments_with_common ~config ~common_args:[]
             ~module_name:"A" ~source_kind ~has_interface:true ~path)
      in
      check
        (source_dir Source.Interface "src/nested/A.resi" = Some "src/nested"
        && source_dir Source.Implementation "src/nested/A.res"
           = Some "src/nested"
        && source_dir Source.Implementation "A.res" = Some ".")
        "an interface and its implementation get the directory of the source";
      check
        (Compiler_args.parser_flags
           ~ppx_flags:[["./ppx/local.js"; "--flag"]; ["../shared-ppx"]]
           config
        |> List.filter (fun flag -> flag <> "-ppx")
        |> List.filteri (fun index _ -> index < 2)
        = [
            String.concat " "
              [Filename.concat config.root "./ppx/local.js"; "--flag"];
            Filename.concat config.root "../shared-ppx";
          ])
        "dot-relative PPX paths resolve against the package directory";
      let optional_ppx =
        [
          ["graphql-ppx"];
          ["graphql_ppx"];
          ["spice"];
          ["rescript-relay"];
          ["re-formality"];
          ["rescript-schema-ppx"];
          ["sury-ppx/bin"];
          ["bisect_ppx"];
          ["always"];
          [];
        ]
      in
      check
        (Compiler_args.filter_ppx_flags ~bisect_enabled:false optional_ppx
           "let value = 1"
        = [["always"]])
        "source-specific and disabled Bisect PPXs are filtered";
      check
        (Compiler_args.filter_ppx_flags ~bisect_enabled:true optional_ppx
           "%graphql @spice %relay %form @schema"
        = [
            ["graphql-ppx"];
            ["graphql_ppx"];
            ["spice"];
            ["rescript-relay"];
            ["re-formality"];
            ["rescript-schema-ppx"];
            ["sury-ppx/bin"];
            ["bisect_ppx"];
            ["always"];
          ])
        "source markers and the Bisect environment enable their PPXs";
      List.iter
        (fun (command, marker) ->
          check
            (Compiler_args.filter_ppx_flags ~bisect_enabled:false [[command]]
               marker
            = [[command]])
            ("source marker enables only its PPX: " ^ command))
        [
          ("graphql-ppx", "%graphql");
          ("graphql_ppx", "%graphql");
          ("spice", "@spice");
          ("rescript-relay", "%relay");
          ("re-formality", "%form");
          ("rescript-schema-ppx", "@schema");
          ("sury-ppx/bin", "@schema");
        ];
      check
        (match
           Compiler_args.parser_flags ~ppx_flags:[["tool"; "--arg"]] config
         with
        | "-ppx" :: "tool --arg" :: _ -> true
        | _ -> false)
        "parser arguments include the filtered PPX command")

let decoder_semantics_tests =
  with_config_file (fun ~root:_ ~path ->
      [
        {|{"name":"first","name":"second"}|};
        {|{"name":"duplicate-source","sources":{"dir":"a","dir":"b"}}|};
        {|{"name":"duplicate-spec","package-specs":{"module":"esmodule","module":"commonjs"}}|};
        {|{"name":"duplicate-warning","warnings":{"number":"A","number":"B"}}|};
        {|{"name":"duplicate-jsx","jsx":{"version":4,"version":4}}|};
        {|{"name":"duplicate-gentype","gentypeconfig":{"module":"esmodule","module":"commonjs"}}|};
        {|{"name":"duplicate-post","js-post-build":{"cmd":"true","cmd":"false"}}|};
        {|{"name":"duplicate-dependency","dependencies":[{"name":"a","name":"b"}]}|};
      ]
      |> List.iter (fun json ->
          check
            (rejects path json "duplicate field")
            "typed configuration objects reject duplicate fields");
      [
        {|{"name":"duplicate-map","sourceMap":{"enabled":"dev","enabled":"always","mode":"linked"}}|};
        {|{"name":"duplicate-map","features":{"selected":[],"selected":["last"]}}|};
        {|{"name":"duplicate-map","experimental-features":{"LetUnwrap":false,"LetUnwrap":true}}|};
        {|{"name":"duplicate-map","gentypeconfig":{"shims":{"A":"One","A":"Two"}}}|};
        {|{"name":"duplicate-map","gentypeconfig":{"shims":["A=One","A=Two"]}}|};
        {|{"name":"duplicate-map","gentypeconfig":{"debug":{"all":false,"all":true}}}|};
      ]
      |> List.iter (fun json ->
          check
            (rejects path json "duplicate field")
            "interpreted configuration maps reject duplicate keys");
      write_file path {|{"name":"unknown-map","future":1,"future":2}|};
      let config = Config.load path in
      check
        (List.exists
           (fun message -> contains message "unknown field 'future'")
           config.diagnostics)
        "opaque unknown values remain outside duplicate validation";
      write_file path
        {|{"name":"opaque-tooling","editor":{"mode":1,"mode":2},"reanalyze":{"mode":1,"mode":2}}|};
      let config = Config.load path in
      check
        ((not (has_diagnostic config "editor"))
        && not (has_diagnostic config "reanalyze"))
        "opaque tooling payloads remain outside duplicate validation";
      [
        "sources";
        "package-specs";
        "warnings";
        "suffix";
        "dependencies";
        "bs-dependencies";
        "dev-dependencies";
        "bs-dev-dependencies";
        "features";
        "ppx-flags";
        "compiler-flags";
        "bsc-flags";
        "namespace";
        "jsx";
        "sourceMap";
        "experimental-features";
        "gentypeconfig";
        "js-post-build";
        "namespace-entry";
        "allowed-dependents";
      ]
      |> List.iter (fun field ->
          write_file path
            (Printf.sprintf {|{"name":"null-option","%s":null}|} field);
          ignore (Config.load path));
      write_file path
        {|{
          "name": "nested-null-options",
          "sources": {"dir": "src", "subdirs": null, "type": null, "feature": null},
          "package-specs": {"module": "esmodule", "suffix": null},
          "warnings": {"number": null, "error": null},
          "dependencies": [{"name": "dep", "features": null}],
          "jsx": {"version": null, "module": null, "elements": null, "mode": null, "v3-dependencies": null, "preserve": null},
          "sourceMap": {"enabled": "always", "mode": "linked", "sourcesContent": null, "sourceRoot": null},
          "gentypeconfig": {"module": null, "moduleResolution": null, "exportInterfaces": null, "generatedFileExtension": null}
        }|};
      ignore (Config.load path);
      write_file path
        {|{"name":"jsx","jsx":{"module":"Voby.JSX","elements":"VobyDom.Elements","preserve":true}}|};
      let config = Config.load path in
      check
        (contains_adjacent "-bs-jsx-module" "Voby.JSX" config.jsx_args)
        "custom JSX modules are accepted";
      check
        (contains_adjacent "-bs-jsx-elements" "VobyDom.Elements" config.jsx_args)
        "the module of the host elements is accepted";
      check
        (List.mem "-bs-jsx-preserve" config.jsx_args)
        "JSX preserve is projected to compiler arguments";
      write_file path {|{"name":"maps-disabled","sourceMap":false}|};
      let config = Config.load path in
      check
        (config.source_map_args = ["-bs-source-map"; "false"])
        "sourceMap false disables source maps explicitly";
      write_file path
        {|{"name":"tooling-config","editor":{"anything":true},"reanalyze":[1,2,3]}|};
      let config = Config.load path in
      check
        ((not (has_diagnostic config "editor"))
        && not (has_diagnostic config "reanalyze"))
        "editor and reanalyze payloads are accepted without validation";
      write_file path
        {|{"name":"bad-module","package-specs":{"module":"es6-global"}}|};
      let rejected =
        try
          ignore (Config.load path);
          false
        with Config.Error message ->
          contains message
            {|unsupported module "es6-global" in field "package-specs"; expected "commonjs" or "esmodule"|}
      in
      check rejected "unsupported package modules name the accepted values";
      check
        (rejects path {|{"name":"x","sources":42}|}
           {|field "sources" must be a string, an object, or an array of them|})
        "invalid sources name the field";
      check
        (rejects path {|{"name":"x","dependencies":[1]}|}
           {|entries of field "dependencies" must be strings or objects|})
        "invalid dependencies name the field";
      check
        (rejects path {|{"name":"x","dev-dependencies":[{}]}|}
           {|an object in field "dev-dependencies" is missing field "name"|})
        "dependency objects without a name name the field";
      check
        (rejects path {|[]|} "rescript.json must contain a JSON object")
        "a configuration that is not an object is rejected";
      write_file path
        {|{"name":"hidden-map","sourceMap":{"enabled":"always","mode":"hidden"}}|};
      let config = Config.load path in
      check
        (contains_adjacent "-bs-source-map" "hidden" config.source_map_args)
        "hidden source maps are accepted";
      write_file path
        {|{"name":"bad-map","sourceMap":{"enabled":"always","mode":"external"}}|};
      let rejected =
        try
          ignore (Config.load path);
          false
        with Config.Error message -> contains message "sourceMap.mode"
      in
      check rejected "unknown source map modes are rejected";
      write_file path
        {|{"name":"legacy-dev-deps","bs-dev-dependencies":["dep"]}|};
      let config = Config.load path in
      check
        (match config.dev_dependencies with
        | [{name = "dep"; features = None}] -> true
        | _ -> false)
        "bs-dev-dependencies is accepted";
      check
        (List.exists
           (fun message -> contains message "field 'bs-dev-dependencies'")
           config.diagnostics)
        "bs-dev-dependencies emits its deprecation";
      write_file path {|{"suffix":".mjs"}|};
      let rejected =
        try
          ignore (Config.load path);
          false
        with Config.Error message ->
          contains message "missing required field \"name\""
      in
      check rejected "a package config without a name is rejected";
      write_file path
        {|{"name":"getters","suffix":".mjs","package-specs":{"module":"esmodule"},"dependencies":["plain",{"name":"qualified","features":["native"]}]}|};
      let config = Config.load path in
      check (config.name = "getters") "the package name is retained";
      check
        (match config.package_specs with
        | [spec] -> Config.package_spec_suffix config spec = ".mjs"
        | _ -> false)
        "the configured suffix applies to package specs";
      check
        (match config.dependencies with
        | [plain; qualified] ->
          plain.name = "plain" && plain.features = None
          && qualified.name = "qualified"
          && qualified.features = Some ["native"]
        | _ -> false)
        "shorthand and feature-qualified dependencies retain their data")

let strict_json_tests =
  with_config_file (fun ~root:_ ~path ->
      let rejected contents ~line ~column message =
        match Strict_json.check contents with
        | Error error ->
          error.line = line && error.column = column && error.message = message
        | Ok () -> false
      in
      check
        (rejected {|{"a": 1, /* note */ "b": 2}|} ~line:1 ~column:10
           "comments are not allowed in JSON")
        "block comments are rejected";
      check
        (rejected "{\n  \"a\": 1 // note\n}" ~line:2 ~column:10
           "comments are not allowed in JSON")
        "line comments are rejected on their line";
      check
        (rejected {|{"a": [1, 2,],}|} ~line:1 ~column:13 "trailing comma")
        "trailing commas in arrays are rejected";
      check
        (rejected {|{"a": 1,}|} ~line:1 ~column:9 "trailing comma")
        "trailing commas in objects are rejected";
      check
        (rejected {|{name: "x"}|} ~line:1 ~column:2 "expected a string key")
        "unquoted keys are rejected";
      check
        (rejected {|{"a": NaN}|} ~line:1 ~column:7 "expected a value")
        "NaN is rejected";
      check
        (rejected {|{"a": -Infinity}|} ~line:1 ~column:8 "invalid number")
        "Infinity is rejected";
      check
        (rejected {|{"a": 01}|} ~line:1 ~column:8 "expected ',' or '}'")
        "leading zeros are rejected";
      check
        (rejected "\xEF\xBB\xBF{}" ~line:1 ~column:1
           "byte order mark is not allowed")
        "a byte order mark is rejected";
      check
        (rejected "{\"\xC3\xA9\": x}" ~line:1 ~column:7 "expected a value")
        "columns count characters rather than bytes";
      check
        (Strict_json.check
           {|{"s": "\"\\\/\b\f\n\r\t\u00e9 Ã©", "n": [-0.5e+3, 0, 12E-1], "x": [true, false, null, {}, []]}|}
        = Ok ())
        "standard JSON is accepted";
      check
        (rejects path {|{"name": "x",
  "sources": "src",
}|}
           "rescript.json:3:1: invalid JSON: trailing comma")
        "configuration syntax errors name the file, line, and column")

let semantics_tests =
  with_config_file (fun ~root ~path ->
      write_file path {|{"name":"file-casing","namespace":"FileCasing"}|};
      let file_casing_config = Config.load path in
      check
        (Source.compiler_asset_basename file_casing_config "src/produce.res"
        = "produce-FileCasing")
        "compiler artifact basename preserves source filename case";
      write_file path
        {|{
          "name": "source-type",
          "sources": {"dir": "src", "type": "lib"}
        }|};
      let config = Config.load path in
      check
        (match config.sources with
        | [source] -> not source.is_dev
        | _ -> false)
        "non-dev source type strings are accepted as ordinary sources";
      write_file path
        {|{
          "name": "source-type-inheritance",
          "sources": {
            "dir": "src",
            "subdirs": [{"dir": "test", "type": "dev"}]
          }
        }|};
      let config = Config.load path in
      check
        (match config.sources with
        | [_parent; child] -> not child.is_dev
        | _ -> false)
        "an ordinary parent source overrides a nested dev type";
      write_file path
        {|{
          "name": "source-type-inheritance",
          "sources": {
            "dir": "src",
            "type": "dev",
            "subdirs": [{"dir": "lib", "type": "lib"}]
          }
        }|};
      let config = Config.load path in
      check
        (match config.sources with
        | [_parent; child] -> child.is_dev
        | _ -> false)
        "a dev parent source overrides a nested non-dev type";
      write_file path {|{"name":"default-output","suffix":".mjs"}|};
      let config = Config.load path in
      check
        (match config.package_specs with
        | [spec] -> Config.package_spec_suffix config spec = ".mjs"
        | _ -> false)
        "the default package spec uses the top-level suffix";
      write_file path {|{"name":"default-output"}|};
      let config = Config.load path in
      check
        (match config.package_specs with
        | [spec] -> Config.package_spec_suffix config spec = ".js"
        | _ -> false)
        "the default package spec falls back to .js";
      write_file path
        {|{"name":"legacy-output","package-specs":{"module":"cjs"}}|};
      let config = Config.load path in
      check
        (List.exists
           (fun message -> contains message "module 'cjs'")
           config.diagnostics)
        "legacy package module alias is diagnosed";
      write_file path
        {|{
          "name": "source-map",
          "sourceMap": {"enabled": "dev", "mode": "linked"}
        }|};
      let config = Config.load path in
      check config.source_map_dev "sourceMap dev mode is parsed";
      check
        (contains_adjacent "-bs-source-map" "false"
           (Compiler_args.compiler_flags ~watch:false config))
        "sourceMap dev mode is disabled for one-shot builds";
      check
        (contains_adjacent "-bs-source-map" "linked"
           (Compiler_args.compiler_flags ~watch:true config))
        "sourceMap dev mode is enabled for watch builds";
      write_file path
        {|{
          "name": "source-map",
          "sourceMap": {"enabled": "always", "mode": "inline"}
        }|};
      let config = Config.load path in
      check (not config.source_map_dev) "sourceMap always mode is parsed";
      check
        (contains_adjacent "-bs-source-map" "inline"
           (Compiler_args.compiler_flags ~watch:false config))
        "sourceMap always mode is enabled for one-shot builds";
      Sys.remove path;
      let legacy_path = Filename.concat root "bsconfig.json" in
      write_file legacy_path {|{"name":"legacy-config"}|};
      let config = Config.load_root root in
      check (config.path = legacy_path) "bsconfig.json is used as a fallback";
      check
        (List.exists
           (fun message -> contains message "filename 'bsconfig.json'")
           config.diagnostics)
        "bsconfig.json emits a deprecation diagnostic";
      write_file path {|{"name":"current-config"}|};
      let config = Config.load_root root in
      check (config.path = path)
        "rescript.json takes precedence over bsconfig.json";
      write_file path
        {|{
          "name": "gentype-defaults",
          "package-specs": {"module": "commonjs"},
          "gentypeconfig": {}
        }|};
      let config = Config.load path in
      check
        (contains_adjacent "-bs-gentype-module" "commonjs" config.gentype_args)
        "GenType inherits object package module";
      check
        (not (List.mem "-bs-gentype-suffix" config.gentype_args))
        "GenType omits an unconfigured suffix";
      write_file path
        {|{"name":"gentype-suffix","suffix":".mjs","gentypeconfig":{}}|};
      let config = Config.load path in
      check
        (contains_adjacent "-bs-gentype-suffix" ".mjs" config.gentype_args)
        "GenType includes an explicitly configured suffix";
      write_file path
        {|{
          "name": "gentype-shims",
          "gentypeconfig": {
            "shims": [" From = First ", "A=B"]
          }
        }|};
      let config = Config.load path in
      check
        (contains_adjacent "-bs-gentype-shim" "From=First" config.gentype_args)
        "legacy GenType shims are trimmed";
      check
        (List.length
           (List.filter (( = ) "-bs-gentype-shim") config.gentype_args)
        = 2)
        "legacy GenType shims retain distinct entries";
      write_file path {|{"name":"unsupported","generators":["legacy"]}|};
      let config = Config.load path in
      check
        (List.exists
           (fun message ->
             contains message "field 'generators'"
             && contains message "is not supported")
           config.diagnostics)
        "known unsupported config fields are distinguished from unknown fields")

(* The repository's docs/docson/build-schema.json, found from the working
   directory: dune runs the tests below _build, CI from the repository root. *)
let build_schema () =
  let rec find directory =
    let path =
      List.fold_left Filename.concat directory
        ["docs"; "docson"; "build-schema.json"]
    in
    if Sys.file_exists path then Yojson.Safe.from_file path
    else
      let parent = Filename.dirname directory in
      if parent = directory then
        assert_failure "docs/docson/build-schema.json not found"
      else find parent
  in
  find (Sys.getcwd ())

(* The schema documents the fields that take effect, except the deprecated
   aliases, and no others. *)
let build_schema_tests _context =
  let open Yojson.Safe.Util in
  let schema = build_schema () in
  let assert_keys properties keys what =
    List.iter
      (fun key ->
        check
          (member key properties <> `Null)
          (Printf.sprintf
             "%s key `%s` is missing from docs/docson/build-schema.json" what
             key))
      keys;
    List.iter
      (fun key ->
        check (List.mem key keys)
          (Printf.sprintf
             "%s key `%s` in docs/docson/build-schema.json has no effect or is \
              deprecated"
             what key))
      (Yojson.Safe.Util.keys properties)
  in
  let deprecated = List.map fst Config_decode.deprecated_field_aliases in
  assert_keys
    (member "properties" schema)
    (Config_decode.supported_fields Config_decode.configuration_fields
    |> List.filter (fun key -> not (List.mem key deprecated)))
    "rescript.json";
  let definition name = schema |> member "definitions" |> member name in
  let one_of name index =
    List.nth (definition name |> member "oneOf" |> to_list) index
    |> member "properties"
  in
  assert_keys (one_of "sourceItem" 0)
    (Config_decode.supported_fields Config_decode.source_fields)
    "Source";
  assert_keys (one_of "bs-dependency" 1)
    (Config_decode.supported_fields Config_decode.dependency_fields)
    "Dependency";
  List.iter
    (fun (name, fields) ->
      assert_keys
        (definition name |> member "properties")
        (Config_decode.supported_fields fields)
        name)
    [
      ("gentype-specs", Config_decode.gentype_fields);
      ("jsx-specs", Config_decode.jsx_fields);
      ("module-format-object", Config_decode.package_spec_fields);
      ("js-post-build", Config_decode.js_post_build_fields);
    ];
  let properties = member "properties" schema in
  assert_keys
    (member "warnings" properties |> member "properties")
    (Config_decode.supported_fields Config_decode.warning_fields)
    "warnings";
  let type_of value = value |> member "type" |> to_string in
  assert_equal ~printer:Fun.id "string"
    (type_of (member "namespace-entry" properties));
  let allowed_dependents = member "allowed-dependents" properties in
  assert_equal ~printer:Fun.id "array" (type_of allowed_dependents);
  assert_equal ~printer:Fun.id "string"
    (type_of (member "items" allowed_dependents));
  (* package-specs takes an object or an array of objects, never a bare module
     string, and an object without "in-source" builds in source. *)
  let package_spec = "#/definitions/module-format-object" in
  assert_equal ~printer:(String.concat ", ")
    [package_spec; package_spec]
    (definition "package-specs" |> member "oneOf" |> to_list
    |> List.map (fun alternative ->
        match member "items" alternative with
        | `Null -> alternative |> member "$ref" |> to_string
        | items -> items |> member "$ref" |> to_string));
  let in_source_description =
    definition "module-format-object"
    |> member "properties" |> member "in-source" |> member "description"
    |> to_string
  in
  check
    (contains in_source_description "Default: true.")
    "the in-source description gives its default as true";
  check
    (Config_decode.parse_package_spec "rescript.json"
       (`Assoc [("module", `String "esmodule")]))
      .Config_types.in_source
    "in-source defaults to true"

let module_variant_tests =
  with_config_file (fun ~root:_ ~path ->
      write_file path {|{"name":"no-variants"}|};
      let absent = Config.load path in
      assert_equal [] absent.module_variants;
      write_file path {|{"name":"empty-variants","module-variants":[]}|};
      assert_equal [] (Config.load path).module_variants;
      write_file path
        {|{"name":"variants","module-variants":["ios","android","con","aux","mock2","foo_bar-baz"]}|};
      let configured = Config.load path in
      assert_equal
        ["android"; "aux"; "con"; "foo_bar-baz"; "ios"; "mock2"]
        configured.module_variants;
      check
        (not (has_diagnostic configured "module-variants"))
        "module-variants is recognized as a supported configuration field";
      assert_equal []
        (Config.with_root_options absent configured).module_variants;
      assert_equal configured.module_variants
        (Config.with_root_options configured absent).module_variants;
      List.iter
        (fun (contents, expected) ->
          check
            (rejects path contents expected)
            ("expected module-variants rejection: " ^ contents))
        [
          ( {|{"name":"x","module-variants":["ios","ios"]}|},
            "Duplicate module-variants label" );
          ({|{"name":"x","module-variants":["default"]}|}, "reserved");
          ( {|{"name":"x","module-variants":[""]}|},
            "Invalid module-variants label" );
          ( {|{"name":"x","module-variants":["i.os"]}|},
            "Invalid module-variants label" );
          ( {|{"name":"x","module-variants":["i/os"]}|},
            "Invalid module-variants label" );
          ( {|{"name":"x","module-variants":["i\\os"]}|},
            "Invalid module-variants label" );
          ( {|{"name":"x","module-variants":["IOS"]}|},
            "Invalid module-variants label" );
          ( {|{"name":"x","module-variants":["9ios"]}|},
            "Invalid module-variants label" );
          ({|{"name":"x","module-variants":[true]}|}, "must be a string");
          ( {|{"name":"x","module-variants":"ios"}|},
            "must be an array of strings" );
          ( {|{"name":"x","module-variants":null}|},
            "must be an array of strings" );
          ( {|{"name":"x","module-variants":[],"module-variants":[]}|},
            "duplicate field" );
        ])

let tests =
  "config_tests"
  >::: [
         "strict_json" >:: strict_json_tests;
         "loading" >:: loading_tests;
         "module-variants" >:: module_variant_tests;
         "gentype_discovery" >:: gentype_discovery_tests;
         "validation" >:: validation_tests;
         "compiler_jobs" >:: compiler_job_tests;
         "compiler_arguments" >:: compiler_argument_tests;
         "decoder_semantics" >:: decoder_semantics_tests;
         "semantics" >:: semantics_tests;
         "build_schema" >:: build_schema_tests;
       ]
