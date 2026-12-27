(* The names that [%%raw] code declares, and the externals that read them *)
let ( >:: ), ( >::: ) = OUnit.(( >:: ), ( >::: ))

let binding = Ounit_lambda_source.binding ~module_name:"Raw"

(* [%%raw(code)] *)
let raw_program code =
  Lambda.prim
    ~primitive:
      (Praw_js_code
         {
           code;
           code_info = Stmt (Classify_function.classify_stmt code);
           ends_in_line_comment = false;
         })
    ~args:[] Location.none

(* [%raw(code)] *)
let raw_expression code =
  Lambda.prim
    ~primitive:(Praw_js_code (Classify_function.classify_raw code))
    ~args:[] Location.none

let assert_declared expected lam =
  OUnit.assert_equal ~printer:(String.concat ", ") expected
    (Set_string.elements (Lam_analysis.raw_declared lam))

let assert_found expected ~declared lam =
  OUnit.assert_equal
    ~printer:(Option.value ~default:"nothing")
    expected
    (Lam_analysis.find_raw_declared (Set_string.of_list declared) lam)

let calls =
  {|@val external helper: int => int = "helper"
@val external method: int => int = "obj.nested.method"
@scope("scoped") @val external inScope: int => int = "method"
@module("m") external imported: int => int = "helper"
let nested = x => { let inner = y => [helper(y)]; inner(x) }
let path = x => method(x)
let scope = x => inScope(x)
let fromModule = x => imported(x)|}

let jsx : Lambda.t =
  Lambda.prim
    ~primitive:
      (Pjsx
         {
           jsx_name = "jsx";
           jsx_ffi =
             {
               kind = Decl_val {name = "myJsx"};
               module_ = None;
               scopes = [];
               variadic = false;
               effective_arity = 2;
             };
           jsx_multi = false;
           jsx_fragment = false;
           jsx_spread = false;
           jsx_props = [];
           jsx_children = None;
           jsx_key = false;
         })
    ~args:[Lambda.var (Ident.create "tag")]
    Location.none

let suites =
  __FILE__
  >::: [
         ( "raw programs in the module and in its submodules" >:: fun _ ->
           let submodule =
             Lambda.seq
               (raw_program "const b = 1, c = 2")
               (Lambda.const Lambda.const_unit)
           in
           assert_declared ["a"; "b"; "c"]
             (Lambda.seq
                (raw_program "function a() {}")
                (Lambda.let_ Strict (Ident.create "M") submodule
                   (Lambda.const Lambda.const_unit))) );
         ( "raw expressions declare nothing" >:: fun _ ->
           assert_declared [] (raw_expression "function a() {}") );
         ( "a call in a nested function" >:: fun _ ->
           let lam = binding ~name:"nested" calls in
           assert_found (Some "helper") ~declared:["other"; "helper"] lam;
           assert_found None ~declared:["other"] lam;
           assert_found None ~declared:[] lam );
         ( "a path and a scope are read from their first name" >:: fun _ ->
           let path = binding ~name:"path" calls in
           assert_found (Some "obj") ~declared:["obj"] path;
           assert_found None ~declared:["nested"; "method"] path;
           let scope = binding ~name:"scope" calls in
           assert_found (Some "scoped") ~declared:["scoped"] scope;
           assert_found None ~declared:["method"] scope );
         ( "an import reads no global" >:: fun _ ->
           assert_found None ~declared:["helper"]
             (binding ~name:"fromModule" calls) );
         ( "a JSX function" >:: fun _ ->
           assert_found (Some "myJsx") ~declared:["myJsx"] jsx;
           assert_found None ~declared:["jsx"] jsx );
       ]
