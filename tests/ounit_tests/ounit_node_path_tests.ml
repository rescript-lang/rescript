let ( >:: ), ( >::: ) = OUnit.(( >:: ), ( >::: ))

(* [Ext_path.node_path_from_dir] gives the import path of a file that a
   module in another directory names with a relative path. *)

let check ~dir relative expected =
  OUnit.assert_equal ~printer:Fun.id expected
    (Ext_path.node_path_from_dir ~dir relative)

let suites =
  __FILE__
  >::: [
         ( "a file beside the module" >:: fun _ ->
           check ~dir:"." "./shapes.js" "./shapes.js";
           check ~dir:"../shapes" "./shapes.js" "../shapes/shapes.js";
           check ~dir:"./shapes/round" "./circle.js" "./shapes/round/circle.js";
           check ~dir:"../.." "./shapes.js" "../../shapes.js" );
         ( "a file above the module" >:: fun _ ->
           check ~dir:"." "../shapes.js" "../shapes.js";
           check ~dir:"./shapes" "../shapes.js" "./shapes.js";
           check ~dir:"../shapes" "../js/shapes.js" "../js/shapes.js";
           check ~dir:"../shapes" "../../shapes.js" "../../shapes.js";
           check ~dir:".." "../shapes.js" "../../shapes.js" );
         ( "segments that name no directory" >:: fun _ ->
           check ~dir:"../shapes" "./js/./../shapes.js" "../shapes/shapes.js";
           (* left to the module loader *)
           check ~dir:"../shapes" "./js//../shapes.js"
             "../shapes/js//../shapes.js" );
         ( "a module of a package" >:: fun _ ->
           check ~dir:"shapes/src" "./shapes.js" "shapes/src/shapes.js";
           check ~dir:"@scope/shapes/src/round" "../js/shapes.js"
             "@scope/shapes/src/js/shapes.js";
           (* what is above a package is not known *)
           check ~dir:"shapes" "../shapes.js" "shapes/../shapes.js";
           check ~dir:"shapes/src" "../../shapes.js" "shapes/../shapes.js";
           (* the directory of a module at the root of a package *)
           check ~dir:"shapes/." "./shapes.js" "shapes/shapes.js";
           check ~dir:"shapes/." "../shapes.js" "shapes/../shapes.js";
           check ~dir:"shapes/lib/js/." "../shapes.js" "shapes/lib/shapes.js";
           check ~dir:"@scope/shapes/src" "../../shapes.js"
             "@scope/shapes/../shapes.js" );
       ]
