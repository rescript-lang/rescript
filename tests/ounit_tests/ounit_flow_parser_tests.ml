let ( >:: ), ( >::: ) = OUnit.(( >:: ), ( >::: ))

let assert_classification expected source =
  OUnit.assert_equal expected (Classify_function.classify source)

let parse_expression source =
  let open Parser_flow in
  let env = Parser_env.init_env None source in
  do_parse env Parse.expression false

let statements code =
  let source = Raw_js.of_raw_source (Raw_string (Location.mknoloc code)) in
  (Raw_js.statements source).code_info

let suites =
  __FILE__
  >::: [
         ( __LOC__ >:: fun _ ->
           assert_classification
             (Js_raw_info.Js_function {arity = 2; arrow = false})
             "function (x, y) { return x + y; }" );
         ( __LOC__ >:: fun _ ->
           assert_classification
             (Js_raw_info.Js_function {arity = 2; arrow = true})
             "(x, y) => x + y" );
         ( __LOC__ >:: fun _ ->
           assert_classification
             (Js_raw_info.Js_literal {comment = None; reads_undefined = true})
             "{x: [1, -2, null, undefined]}" );
         ( __LOC__ >:: fun _ ->
           assert_classification
             (Js_raw_info.Js_literal
                {comment = Some "/* keep */"; reads_undefined = false})
             "/* keep */ 1" );
         ( __LOC__ >:: fun _ ->
           assert_classification Js_raw_info.Js_exp_unknown "value + 1";
           assert_classification Js_raw_info.Js_exp_unknown "{...value}" );
         ( __LOC__ >:: fun _ ->
           let (_, expression), errors = parse_expression "/rescript/gi" in
           OUnit.assert_equal [] errors;
           match expression with
           | Flow_ast.Expression.RegExpLiteral _ -> ()
           | _ -> OUnit.assert_failure "expected a regular expression literal"
         );
         ( __LOC__ >:: fun _ ->
           let _, errors = parse_expression "1 +" in
           match errors with
           | ({Loc.start; _end}, _) :: _ ->
             OUnit.assert_equal 1 start.line;
             OUnit.assert_equal 1 _end.line;
             OUnit.assert_bool __LOC__ (_end.column >= start.column)
           | [] -> OUnit.assert_failure "expected a parser error" );
         ( __LOC__ >:: fun _ ->
           OUnit.assert_equal (Js_raw_info.Stmt Js_stmt_comment)
             (statements "// only a comment");
           OUnit.assert_equal
             (Js_raw_info.Stmt (Js_stmt_unknown {declared = []}))
             (statements "console.log('hello')") );
         ( __LOC__ >:: fun _ ->
           let declared source =
             match statements source with
             | Stmt (Js_stmt_unknown {declared}) -> List.sort compare declared
             | Stmt Js_stmt_comment | Exp _ ->
               OUnit.assert_failure "expected code"
           in
           OUnit.assert_equal ~printer:(String.concat ", ")
             ["a"; "b"; "c"; "d"; "e"; "f"; "g"; "h"; "i"; "j"; "k"]
             (declared
                "import a, * as b from 'x'; import {c, y as d} from 'y';\n\
                 function e() {} class f {} var g = 1;\n\
                 let {h, z: [i, ...j]} = {}; export const k = 2;\n\
                 { function nested() {} }");
           OUnit.assert_equal ~printer:(String.concat ", ")
             ["v1"; "v2"; "v3"; "v4"; "v5"; "v6"; "v7"; "v8"; "v9"]
             (declared
                "if (x) { var v1 } else var v2;\n\
                 for (var v3 = 0; ;) { var v4 } for (var v5 of []) {}\n\
                 label: var v6; try { var v7 } catch (e) {} finally { var v8 }\n\
                 switch (x) { case 1: var v9 }\n\
                 { let blockLet; const blockConst = 1 }\n\
                 while (x) { (function () { var inFunction }) }");
           OUnit.assert_equal ~printer:(String.concat ", ") ["l"]
             (declared "export default function l() {}") );
       ]
