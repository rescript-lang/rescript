let ( >:: ), ( >::: ) = OUnit.(( >:: ), ( >::: ))

(* The class of an [@instanceOf] type with a relative [@module] path is a
   file of the package: [Runtime_attributes.file_in_package] names it from
   the package root, [Ext_path.node_path_from_dir] gives the path that a
   module of the package imports it by and [Js_packages_info.file_path] the
   path for an output of another package. *)

let file ~dir path expected =
  OUnit.assert_equal ~printer:Fun.id expected
    (Runtime_attributes.file_in_package ~dir path)

let import ~dir file expected =
  OUnit.assert_equal ~printer:Fun.id expected
    (Ext_path.node_path_from_dir ~dir file)

let package name outputs =
  List.fold_left Js_packages_info.add_npm_package_path
    (Js_packages_info.from_name name)
    outputs

let from_package ~from ?source_dir module_system path expected =
  OUnit.assert_equal ~printer:Fun.id expected
    (Js_packages_info.file_path from ~source_dir module_system
       {package = "shapes"; path})

let suites =
  __FILE__
  >::: [
         ( "a file beside or below the module" >:: fun _ ->
           file ~dir:"src/shapes" "./shapes.js" "src/shapes/shapes.js";
           file ~dir:"src" "./shapes/round/circle.js"
             "src/shapes/round/circle.js";
           file ~dir:"." "./shapes.js" "shapes.js" );
         ( "a file above the module" >:: fun _ ->
           file ~dir:"src/app" "../shapes/shapes.js" "src/shapes/shapes.js";
           file ~dir:"src/app/deep" "../../shapes.js" "src/shapes.js";
           file ~dir:"lib/js/src" "../../../shapes.js" "shapes.js" );
         ( "segments that name no directory" >:: fun _ ->
           file ~dir:"src/shapes" "./js/./../shapes.js" "src/shapes/shapes.js";
           file ~dir:"src/shapes" "./js//shapes.js" "src/shapes/js/shapes.js" );
         ( "a directory" >:: fun _ ->
           file ~dir:"src/shapes" "." "src/shapes/";
           file ~dir:"src/shapes" "./" "src/shapes/";
           file ~dir:"src/shapes/sub" ".." "src/shapes/";
           file ~dir:"src/shapes" "./round/" "src/shapes/round/";
           file ~dir:"src" ".." "";
           file ~dir:"." "." "" );
         ( "above the package root" >:: fun _ ->
           file ~dir:"src" "../../shapes.js" "../shapes.js";
           file ~dir:"." ".." "../";
           file ~dir:"src/shapes" "../../../other/src/shapes.js"
             "../other/src/shapes.js";
           (* a source directory beside the package *)
           file ~dir:"../shared/geo" "./shapes.js" "../shared/geo/shapes.js";
           file ~dir:"../shared/geo" "../../../shapes.js" "../../shapes.js" );
         ( "from the same package" >:: fun _ ->
           import ~dir:"src/app" "src/shapes/shapes.js" "../shapes/shapes.js";
           import ~dir:"src/shapes" "src/shapes/shapes.js" "./shapes.js";
           import ~dir:"src" "src/shapes/shapes.js" "./shapes/shapes.js";
           import ~dir:"." "src/shapes/shapes.js" "./src/shapes/shapes.js";
           import ~dir:"src/app/deep" "shapes.js" "../../../shapes.js" );
         ( "a directory from the same package" >:: fun _ ->
           import ~dir:"src/app" "src/shapes/" "../shapes/";
           import ~dir:"src" "src/shapes/" "./shapes/";
           import ~dir:"src/shapes" "src/shapes/" ".";
           import ~dir:"src/shapes/sub" "src/shapes/" "..";
           import ~dir:"src/shapes/sub/deep" "src/shapes/" "../..";
           import ~dir:"src" "" "..";
           import ~dir:"." "" ".";
           import ~dir:"src/app" "../shared/geo/shapes.js"
             "../../../shared/geo/shapes.js" );
         ( "from another package" >:: fun _ ->
           let from =
             package "app"
               ["esmodule:src/app:.mjs"; "commonjs:lib/js/src/app:.cjs"]
           in
           let source_dir = "src/app" in
           from_package ~from ~source_dir Esmodule "src/shapes/shapes.js"
             "shapes/src/shapes/shapes.js";
           from_package ~from ~source_dir Commonjs "src/shapes/shapes.js"
             "shapes/lib/js/src/shapes/shapes.js";
           from_package ~from ~source_dir Commonjs "src/shapes/"
             "shapes/lib/js/src/shapes/";
           from_package ~from ~source_dir Esmodule "" "shapes/";
           (* a source directory configured with ".." in it, which the
              output directory spells the same *)
           from_package
             ~from:(package "app" ["commonjs:lib/js/src/extra/../app:.cjs"])
             ~source_dir:"src/extra/../app" Commonjs "src/shapes/shapes.js"
             "shapes/lib/js/src/shapes/shapes.js";
           from_package
             ~from:(package "app" ["commonjs:lib/js/../outside:.cjs"])
             ~source_dir:"../outside" Commonjs "src/shapes/shapes.js"
             "shapes/lib/js/src/shapes/shapes.js";
           (* sources in the package root *)
           from_package
             ~from:(package "app" ["commonjs:lib/js/.:.cjs"])
             ~source_dir:"." Commonjs "shapes.js" "shapes/lib/js/shapes.js" );
         ( "from an output whose place among the outputs is not known"
         >:: fun _ ->
           (* without a package, or without the directory of the source *)
           from_package ~from:Js_packages_info.empty Commonjs
             "src/shapes/shapes.js" "shapes/src/shapes/shapes.js";
           from_package
             ~from:(package "app" ["commonjs:lib/js/src/app:.cjs"])
             Commonjs "src/shapes/shapes.js" "shapes/src/shapes/shapes.js";
           (* an output directory that does not end with the source's *)
           from_package
             ~from:(package "app" ["commonjs:dist:.cjs"])
             ~source_dir:"src/app" Commonjs "src/shapes/shapes.js"
             "shapes/src/shapes/shapes.js" );
       ]
