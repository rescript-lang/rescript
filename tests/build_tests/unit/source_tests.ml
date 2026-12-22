open OUnit2

let check condition message = assert_bool message condition

let write_file = Test_support.write_file

let names modules =
  List.map (fun (module_ : Source.module_) -> module_.name) modules

let discover config ?(prod = false) ?features ?filter () =
  let filter =
    Option.map
      (fun pattern ->
        match Source_filter.compile pattern with
        | Ok filter -> filter
        | Error message -> failwith message)
      filter
  in
  (Source.discover_with_inventory config ~on_missing:ignore ~prod ~features
     ~filter)
    .modules

let discover_with_inventory config ?(prod = false) ?features () =
  Source.discover_with_inventory config ~on_missing:ignore ~prod ~features
    ~filter:None

let tests =
  "source_tests" >:: fun _context ->
  let namespace_modules =
    [
      Source.
        {
          name = "Entry";
          kind = Ordinary {implementation = "Entry.res"; interface = None};
          is_dev = false;
        };
      Source.
        {
          name = "Member";
          kind = Ordinary {implementation = "Member.res"; interface = None};
          is_dev = false;
        };
      Source.
        {
          name = "Member-with-dash";
          kind =
            Ordinary {implementation = "Member-with-dash.res"; interface = None};
          is_dev = false;
        };
    ]
  in
  check
    (names (Source.namespace_members ~entry:(Some "Entry") namespace_modules)
    = ["Member"])
    "namespace membership excludes the entry and exotic module names";
  let root = Filename.temp_file "build-system-sources-" "" in
  Sys.remove root;
  Unix.mkdir root 0o755;
  let root = Unix.realpath root in
  Fun.protect
    ~finally:(fun () -> File_util.remove_tree root)
    (fun () ->
      write_file (Test_support.path root "src/Main.res") "let value = 1\n";
      write_file
        (Test_support.path root "src/nested/NotDiscovered.res")
        "let value = 1\n";
      write_file (Test_support.path root "test/Test.res") "let value = 1\n";
      write_file
        (Test_support.path root "test/nested/Nested.res")
        "let value = 1\n";
      write_file (Test_support.path root "native/Native.res") "let value = 1\n";
      write_file (Test_support.path root "native/Native.mjs") "export {}\n";
      let config_path = Filename.concat root "rescript.json" in
      write_file config_path
        {|{
          "name": "source-tests",
          "sources": [
            "src",
            {"dir": "test", "type": "dev", "subdirs": true},
            {"dir": "native", "feature": "native"}
          ]
        }|};
      let config = Config.load config_path in
      check
        (names (discover config ()) = ["Main"; "Native"; "Nested"; "Test"])
        "an unrestricted build includes shorthand, dev, recursive, and tagged \
         sources";
      check
        (names (discover config ~prod:true ()) = ["Main"; "Native"])
        "a production build excludes a recursive dev source";
      check
        (names (discover config ~features:["native"] ())
        = ["Main"; "Native"; "Nested"; "Test"])
        "an active leaf feature includes tagged and untagged sources";
      check
        (names (discover config ~features:["other"] ())
        = ["Main"; "Nested"; "Test"])
        "an inactive feature excludes only its tagged source";
      check
        (names (discover config ~filter:"^Nested\\.res$" ()) = ["Nested"])
        "source filters match file basenames";
      check
        (names (discover config ~filter:"test" ()) = [])
        "source filters do not match directory components";
      check
        (names (discover config ~filter:"Nested|Other" ()) = ["Nested"])
        "source filters support alternation";
      check
        (names (discover config ~filter:"(?:Nested|Other)\\.res$" ())
        = ["Nested"])
        "source filters support non-capturing groups";
      check
        (names (discover config ~filter:"Nested\\d*\\.res$" ()) = ["Nested"])
        "source filters support shorthand classes and repetition";
      write_file config_path
        {|{
          "name": "cyclic-features",
          "sources": ["src", {"dir": "native", "feature": "a"}],
          "features": {"a": ["b"], "b": ["a"]}
        }|};
      let cyclic_config = Config.load config_path in
      check
        (names (discover cyclic_config ()) = ["Main"; "Native"])
        "an unrestricted feature selection does not traverse implication cycles";
      check
        (try
           ignore (discover cyclic_config ~features:["a"] ());
           false
         with Source.Error message ->
           Test_support.contains_text message "a -> b -> a")
        "a restricted feature selection rejects an implication cycle";
      let discovery = discover_with_inventory config ~features:["other"] () in
      check
        (List.mem
           (Test_support.path root "src/nested/NotDiscovered.res")
           discovery.inventory_files)
        "cleanup inventory descends through a non-recursive source";
      check
        (List.mem
           (Test_support.path root "native/Native.mjs")
           discovery.inventory_files)
        "cleanup inventory retains non-source files from an inactive feature";
      check
        (not (List.mem "NotDiscovered" (names discovery.modules)))
        "cleanup inventory does not make nested files into source modules";
      check
        (List.assoc (Filename.concat "src" "Main.res") discovery.source_mtimes
        = (Unix.stat (Test_support.path root "src/Main.res")).Unix.st_mtime)
        "source discovery retains the metadata used by freshness checks";
      write_file config_path
        {|{
          "name": "gentype-source-tests",
          "sources": [
            "src",
            {"dir": "test", "type": "dev", "subdirs": true},
            {"dir": "native", "feature": "native"}
          ],
          "gentypeconfig": {}
        }|};
      let discovery =
        Config.load config_path |> fun config ->
        discover_with_inventory config ~prod:true ~features:["other"] ()
      in
      check
        (discovery.gentype_dirs
        = ["src"; "test"; Filename.concat "test" "nested"])
        "GenType directories use active features but retain dev sources";
      write_file config_path
        {|{
          "name": "overlapping-source-tests",
          "sources": ["src", {"dir": "src", "subdirs": true}],
          "gentypeconfig": {}
        }|};
      let overlapping =
        Config.load config_path |> fun config ->
        discover_with_inventory config ()
      in
      check
        (names overlapping.modules = ["Main"; "NotDiscovered"])
        "a recursive declaration upgrades an earlier shallow traversal";
      check
        (overlapping.gentype_dirs = ["src"; Filename.concat "src" "nested"])
        "GenType traversal also upgrades overlapping source coverage";
      write_file (Test_support.path root "ignored/Nested.res") "let value = 1\n";
      write_file config_path
        {|{
          "name": "unsupported-ignored-dirs",
          "sources": {"dir": "ignored", "subdirs": true},
          "ignored-dirs": ["ignored"]
        }|};
      let config = Config.load config_path in
      check
        (names (discover config ()) = ["Nested"])
        "unsupported ignored-dirs does not suppress source discovery";
      write_file (Test_support.path root "case/lower.res") "let value = 1\n";
      write_file (Test_support.path root "case/Lower.resi") "let value: int\n";
      write_file config_path {|{"name":"interface-case","sources":["case"]}|};
      let config = Config.load config_path in
      let casing_rejected =
        try
          ignore (discover config ());
          false
        with Source.Error message ->
          Test_support.contains_text message
            "Could not initialize build: Implementation and interface have \
             different path names or different cases"
      in
      check casing_rejected
        "implementation and interface basename casing must match";
      write_file (Test_support.path root "case/Lower.res") "let value = 1\n";
      let lower = Unix.stat (Test_support.path root "case/lower.res") in
      let upper = Unix.stat (Test_support.path root "case/Lower.res") in
      (* Case-insensitive filesystems give both spellings the same directory
         entry, so they cannot represent the two inputs needed by this check. *)
      (if lower.st_dev <> upper.st_dev || lower.st_ino <> upper.st_ino then
         let duplicate_rejected =
           try
             ignore (discover config ());
             false
           with Source.Error message ->
             Test_support.contains_text message "Duplicate module name: Lower"
         in
         check duplicate_rejected
           "adding the exact implementation still exposes the \
            differently-cased duplicate");
      write_file (Test_support.path root "paths/a/Path.res") "let value = 1\n";
      write_file (Test_support.path root "paths/b/Path.resi") "let value: int\n";
      write_file config_path
        {|{"name":"interface-path","sources":{"dir":"paths","subdirs":true}}|};
      let config = Config.load config_path in
      let path_rejected =
        try
          ignore (discover config ());
          false
        with Source.Error message ->
          Test_support.contains_text message
            "different path names or different cases"
      in
      check path_rejected
        "an interface cannot attach to a same-named implementation in another \
         directory";
      if not Sys.win32 then (
        write_file
          (Test_support.path root "linked-target/Linked.res")
          "let value = 1\n";
        Unix.symlink
          (Filename.concat root "linked-target")
          (Filename.concat root "linked-source");
        write_file config_path
          {|{"name":"linked-source","sources":["linked-source"]}|};
        let discovery =
          Config.load config_path |> fun config ->
          discover_with_inventory config ()
        in
        check
          (names discovery.modules = ["Linked"])
          "source discovery follows a configured directory symlink";
        check
          (discovery.inventory_files = [Filename.concat root "linked-source"])
          "cleanup inventory retains a directory symlink as a leaf";
        check
          (List.mem
             (Test_support.path root "linked-source/Linked.res")
             discovery.present_files)
          "freshness inventory includes files below a directory symlink";
        File_util.ensure_dir (Filename.concat root "special");
        Unix.mkfifo (Test_support.path root "special/Blocked.res") 0o600;
        write_file
          (Test_support.path root "special/Regular.res")
          "let value = 1\n";
        write_file config_path
          {|{"name":"special-source","sources":["special"]}|};
        let discovered =
          Config.load config_path |> fun config -> discover config ()
        in
        check
          (names discovered = ["Regular"])
          "source discovery excludes FIFOs even when their names have source \
           extensions"))

let ordinary_tests = tests

let variant_tests =
  "variant_families" >:: fun _context ->
  let root = Filename.temp_file "build-system-variants-" "" in
  Sys.remove root;
  Unix.mkdir root 0o755;
  let root = Unix.realpath root in
  Fun.protect
    ~finally:(fun () -> File_util.remove_tree root)
    (fun () ->
      let path relative = Test_support.path root relative in
      let implementation relative =
        write_file (path relative) "let value = 1\n"
      in
      let interface relative = write_file (path relative) "let value: int\n" in
      let config_path = path "rescript.json" in
      let config contents =
        write_file config_path contents;
        Config.load config_path
      in
      let rejects config fragment =
        try
          ignore (discover config ());
          false
        with Source.Error message ->
          Test_support.contains_text message fragment
      in
      interface "family/Foo.resi";
      implementation "family/Foo.android.res";
      implementation "family/Foo.ios.res";
      implementation "family/Foo.con.res";
      implementation "family/Foo.test.res";
      let no_variants = config {|{"name":"test","sources":["family"]}|} in
      assert_equal
        ["Foo.android"; "Foo.con"; "Foo.ios"; "Foo.test"]
        (names (discover no_variants ()));
      let empty_variants =
        config {|{"name":"test","sources":["family"],"module-variants":[]}|}
      in
      assert_equal (discover no_variants ()) (discover empty_variants ());
      let variants =
        config
          {|{"name":"test","sources":["family"],"module-variants":["ios","android","con","unused"]}|}
      in
      let family_path file = Filename.concat "family" file in
      let family = List.hd (discover variants ()) in
      assert_equal ["Foo"; "Foo.test"] (names (discover variants ()));
      check
        (Source.is_variant_family family)
        "tagged sources form a logical family";
      assert_equal (Some (family_path "Foo.resi")) (Source.interface family);
      assert_equal (family_path "Foo.resi") (Source.logical_source_path family);
      assert_equal
        Source.
          [
            {path = family_path "Foo.android.res"; label = Some "android"};
            {path = family_path "Foo.con.res"; label = Some "con"};
            {path = family_path "Foo.ios.res"; label = Some "ios"};
          ]
        (Source.implementations family);
      assert_equal
        (Filename.concat "__variants" "v-con")
        (Source.variant_artifact_dir (Some "con"));
      assert_equal
        (Filename.concat "__variants" "default")
        (Source.variant_artifact_dir None);
      assert_equal [family]
        (Source.namespace_members ~entry:None (discover variants ()));
      assert_equal [] (Source.namespace_members ~entry:(Some "Foo") [family]);
      assert_equal [family] (discover variants ~filter:"^Foo\\.ios\\.res$" ());
      assert_equal [family] (discover variants ~filter:"^Foo\\.resi$" ());
      let reordered =
        config
          {|{"name":"test","sources":["family"],"module-variants":["unused","con","android","ios"]}|}
      in
      assert_equal (discover variants ()) (discover reordered ());
      let inventory = discover_with_inventory variants () in
      List.iter
        (fun source ->
          check
            (List.mem_assoc source inventory.source_mtimes)
            ("missing source modification time: " ^ source))
        (Source.source_paths family);
      implementation "family/Foo.res";
      let with_default = List.hd (discover variants ()) in
      check
        (List.mem
           Source.{path = family_path "Foo.res"; label = None}
           (Source.implementations with_default))
        "only a real unsuffixed implementation is a default";
      assert_equal [with_default] (discover variants ~filter:"^Foo\\.res$" ());
      assert_equal [with_default]
        (discover variants ~filter:"^Foo\\.android\\.res$" ());
      List.iter
        (fun file -> Sys.remove (path ("family/" ^ file)))
        ["Foo.android.res"; "Foo.ios.res"; "Foo.con.res"];
      let ordinary = List.hd (discover variants ()) in
      check
        (not (Source.is_variant_family ordinary))
        "removing the last named implementation restores ordinary identity";
      assert_equal (family_path "Foo.res") (Source.logical_source_path ordinary);

      implementation "dev/Dev.ios.res";
      interface "dev/Dev.resi";
      implementation "feature/Tagged.ios.res";
      interface "feature/Tagged.resi";
      let activated =
        config
          {|{"name":"test","sources":[{"dir":"dev","type":"dev"},{"dir":"feature","feature":"mobile"}],"module-variants":["ios"]}|}
      in
      assert_equal ["Dev"; "Tagged"] (names (discover activated ()));
      assert_equal ["Tagged"] (names (discover activated ~prod:true ()));
      assert_equal ["Dev"] (names (discover activated ~features:[] ()));
      assert_equal ["Tagged"]
        (names (discover activated ~prod:true ~features:["mobile"] ()));

      implementation "missing/Missing.ios.res";
      let missing =
        config
          {|{"name":"test","sources":["missing"],"module-variants":["ios"]}|}
      in
      check
        (rejects missing "requires an ordinary shared .resi")
        "an active named implementation needs the shared interface";
      interface "missing/Missing.ios.resi";
      check
        (rejects missing "Variant-specific interface")
        "recognized named interfaces are rejected";

      implementation "compound/Compound.ios.android.res";
      let compound =
        config
          {|{"name":"test","sources":["compound"],"module-variants":["ios","android"]}|}
      in
      check
        (rejects compound "Compound module variant stem")
        "compound variant stems are rejected";
      implementation "different/a/Different.ios.res";
      interface "different/b/Different.resi";
      let different =
        config
          {|{"name":"test","sources":{"dir":"different","subdirs":true},"module-variants":["ios"]}|}
      in
      check
        (rejects different "different path names or different cases")
        "family members cannot attach across directories";
      implementation "variant-case/lower.ios.res";
      interface "variant-case/Lower.resi";
      let casing =
        config
          {|{"name":"test","sources":["variant-case"],"module-variants":["ios"]}|}
      in
      check
        (rejects casing "different path names or different cases")
        "family members preserve exact source basename case";
      implementation "duplicates/a/Duplicate.ios.res";
      implementation "duplicates/b/Duplicate.ios.res";
      interface "duplicates/a/Duplicate.resi";
      let duplicates =
        config
          {|{"name":"test","sources":{"dir":"duplicates","subdirs":true},"module-variants":["ios"]}|}
      in
      check
        (rejects duplicates "Duplicate module name: Duplicate")
        "two implementations of the same label are duplicate modules";
      implementation "duplicated-ordinary/a/Ordinary.res";
      implementation "duplicated-ordinary/b/Ordinary.res";
      let duplicate_ordinary =
        config
          {|{"name":"test","sources":{"dir":"duplicated-ordinary","subdirs":true},"module-variants":["ios"]}|}
      in
      check
        (rejects duplicate_ordinary "Duplicate module name: Ordinary")
        "opting into variants preserves unrelated duplicate module diagnostics")

let tests = "source" >::: [ordinary_tests; variant_tests]
