let ( >:: ), ( >::: ) = OUnit.(( >:: ), ( >::: ))

let located_string txt = Location.mknoloc txt

let assert_decoded ~encoded ~expected =
  OUnit.assert_equal ~printer:Ext_obj.dump (Some expected)
    (String_literal.decode_js_escapes encoded)

let assert_template_decoded ~encoded ~expected =
  OUnit.assert_equal ~printer:Ext_obj.dump (Some expected)
    (String_literal.decode_js_template_escapes encoded)

let assert_invalid_template encoded =
  OUnit.assert_equal ~printer:Ext_obj.dump None
    (String_literal.decode_js_template_escapes encoded)

let assert_encoded ~semantic ~expected =
  let encoded = String_literal.encode_js_string semantic in
  OUnit.assert_equal ~printer:(Printf.sprintf "%S") expected encoded;
  assert_decoded ~encoded ~expected:semantic

let assert_invalid_backquoted_pattern encoded =
  let source = "let f = value => switch value { | `" ^ encoded ^ "` => 1 }" in
  let result =
    Res_driver.parse_implementation_from_source
      ~display_filename:"StringLiteralTest.res" ~source
  in
  OUnit.assert_bool "expected an invalid string escape" result.invalid

let assert_invalid_backquoted_pattern_after_diagnostic () =
  let source =
    {|
let invalidBigint = 0x1n
let f = value => switch value { | `\uD800` => 1 }
|}
  in
  let result =
    Res_driver.parse_implementation_from_source
      ~display_filename:"StringLiteralTest.res" ~source
  in
  OUnit.assert_equal ~printer:string_of_int 2 (List.length result.diagnostics)

let assert_invalid_tagged_template_pattern tag =
  let source =
    "let f = value => switch value { | " ^ tag ^ "`literal` => 1 }"
  in
  let result =
    Res_driver.parse_implementation_from_source
      ~display_filename:"StringLiteralTest.res" ~source
  in
  OUnit.assert_bool "expected a tagged template pattern error" result.invalid

let assert_invalid_string encoded =
  let result =
    Res_driver.parse_implementation_from_source
      ~display_filename:"StringLiteralTest.res"
      ~source:("let value = \"" ^ encoded ^ "\"")
  in
  OUnit.assert_bool "expected an invalid string escape" result.invalid

let assert_invalid_template_expression source =
  let result =
    Res_driver.parse_implementation_from_source
      ~display_filename:"StringLiteralTest.res"
      ~source:("let value = `" ^ source ^ "`")
  in
  OUnit.assert_bool "expected an invalid template escape" result.invalid

let assert_parsed_string ~source ~expected_semantic =
  let result =
    Res_driver.parse_implementation_from_source
      ~display_filename:"StringLiteralTest.res"
      ~source:("let value = \"" ^ source ^ "\"")
  in
  match result.parsetree with
  | [
   {
     pstr_desc =
       Pstr_value
         (_, [{pvb_expr = {pexp_desc = Pexp_constant (Pconst_string actual)}}]);
   };
  ] ->
    OUnit.assert_equal ~printer:(Printf.sprintf "%S") source
      (String_literal.string_source actual);
    OUnit.assert_equal ~printer:(Printf.sprintf "%S") expected_semantic
      (String_literal.string_semantic actual)
  | _ -> OUnit.assert_failure "expected a parsed string literal"

let assert_invalid_utf8_after_diagnostic () =
  let source = "let x = (1,\nlet value = \"bad " ^ "\xff" ^ " byte\"" in
  let result =
    Res_driver.parse_implementation_from_source
      ~display_filename:"StringLiteralTest.res" ~source
  in
  OUnit.assert_equal ~printer:string_of_int 2 (List.length result.diagnostics);
  OUnit.assert_bool "expected an invalid-code-point diagnostic"
    (List.exists
       (fun diagnostic ->
         Res_diagnostics.explain diagnostic = "Invalid code point")
       result.diagnostics)

let assert_parsed_char ~source ~expected_semantic =
  let result =
    Res_driver.parse_implementation_from_source
      ~display_filename:"StringLiteralTest.res"
      ~source:("let value = '" ^ source ^ "'")
  in
  match result.parsetree with
  | [
   {
     pstr_desc =
       Pstr_value
         ( _,
           [
             {
               pvb_expr =
                 {
                   pexp_desc =
                     Pexp_constant
                       (Pconst_char {source = actual_source; semantic});
                 };
             };
           ] );
   };
  ] ->
    OUnit.assert_equal ~printer:(Printf.sprintf "%S") source actual_source;
    OUnit.assert_equal ~printer:string_of_int expected_semantic semantic
  | _ -> OUnit.assert_failure "expected a parsed character literal"

let assert_parsed_template_literal ~source =
  let result =
    Res_driver.parse_implementation_from_source
      ~display_filename:"StringLiteralTest.res"
      ~source:("let value = `" ^ source ^ "`")
  in
  match result.parsetree with
  | [
   {
     pstr_desc =
       Pstr_value
         ( _,
           [
             {
               pvb_expr =
                 {
                   pexp_desc =
                     Pexp_template {source_segments = [actual]; values = []};
                   pexp_attributes = [];
                 };
             };
           ] );
   };
  ] ->
    OUnit.assert_equal ~printer:(Printf.sprintf "%S") source actual.txt
  | _ -> OUnit.assert_failure "expected an explicit template expression"

let assert_parsed_template_pattern ~source ~expected_semantic =
  let result =
    Res_driver.parse_implementation_from_source
      ~display_filename:"StringLiteralTest.res"
      ~source:("let f = value => switch value { | `" ^ source ^ "` => 1 }")
  in
  let actual = ref None in
  let mapper =
    {
      Ast_mapper.default_mapper with
      pat =
        (fun self pattern ->
          (match pattern.ppat_desc with
          | Ppat_constant (Pconst_string payload) ->
            actual :=
              Some
                ( String_literal.string_source payload,
                  String_literal.string_semantic payload,
                  pattern.ppat_attributes )
          | _ -> ());
          Ast_mapper.default_mapper.pat self pattern);
    }
  in
  ignore (mapper.structure mapper result.parsetree);
  match !actual with
  | Some (actual_source, semantic, []) ->
    OUnit.assert_equal ~printer:(Printf.sprintf "%S")
      (String_literal.encode_js_string expected_semantic)
      actual_source;
    OUnit.assert_equal ~printer:(Printf.sprintf "%S") expected_semantic semantic
  | _ -> OUnit.assert_failure "expected a normalized string pattern"

let assert_parsed_template () =
  let result =
    Res_driver.parse_implementation_from_source
      ~display_filename:"StringLiteralTest.res"
      ~source:"let value = `head\\n${item}tail`"
  in
  match result.parsetree with
  | [
   {
     pstr_desc =
       Pstr_value
         ( _,
           [
             {
               pvb_expr =
                 {
                   pexp_desc =
                     Pexp_template
                       {
                         source_segments;
                         values =
                           [
                             {
                               pexp_desc =
                                 Pexp_ident {txt = Longident.Lident "item"};
                             };
                           ];
                       };
                 };
             };
           ] );
   };
  ] ->
    OUnit.assert_equal ~printer:Ext_obj.dump [{|head\n|}; "tail"]
      (List.map (fun {Location.txt} -> txt) source_segments)
  | _ -> OUnit.assert_failure "expected an explicit parsed template"

let assert_tagged_template_location () =
  let prefix = "let value = " in
  let source = prefix ^ "tag`head${item}tail`" in
  let result =
    Res_driver.parse_implementation_from_source
      ~display_filename:"StringLiteralTest.res" ~source
  in
  match result.parsetree with
  | [
   {
     pstr_desc =
       Pstr_value
         (_, [{pvb_expr = {pexp_desc = Pexp_tagged_template _; pexp_loc}}]);
   };
  ] ->
    OUnit.assert_equal ~printer:string_of_int (String.length prefix)
      pexp_loc.loc_start.pos_cnum;
    OUnit.assert_equal ~printer:string_of_int (String.length source)
      pexp_loc.loc_end.pos_cnum
  | _ -> OUnit.assert_failure "expected a parsed tagged template"

let assert_json_interpolation_is_a_tagged_template () =
  let result =
    Res_driver.parse_implementation_from_source
      ~display_filename:"StringLiteralTest.res"
      ~source:{|let value = json`head${item}tail`|}
  in
  match result.parsetree with
  | [
   {
     pstr_desc =
       Pstr_value
         ( _,
           [
             {
               pvb_expr =
                 {
                   pexp_desc =
                     Pexp_tagged_template
                       {
                         tag = {pexp_desc = Pexp_ident {txt = Lident "json"}};
                         raw_sources = [_; _];
                         values = [_];
                       };
                 };
             };
           ] );
   };
  ] ->
    ()
  | _ -> OUnit.assert_failure "expected an ordinary tagged template"

let assert_int_equal expected actual =
  OUnit.assert_equal ~printer:string_of_int expected actual

let assert_code_point_at string index expected =
  OUnit.assert_equal ~printer:Ext_obj.dump expected
    (String_literal.code_point_at_utf16_index string index)

let semantic_string s = Lambda.const (Lambda.Const_string s)

let template_segment source =
  match String_literal.template_from_source source with
  | Some segment -> segment
  | None -> OUnit.assert_failure "expected a valid template segment"

let template_literal source =
  Js_exp_make.template_literal (template_segment source)

let lam_int i = Lambda.const (Lambda.Const_int (Int32.of_int i))

let assert_lam_int expected = function
  | Lambda.Lconst (Lambda.Const_int i) ->
    OUnit.assert_equal ~printer:Int32.to_string (Int32.of_int expected) i
  | _ -> OUnit.assert_failure "expected a folded Lambda integer"

let assert_lam_char expected = function
  | Lambda.Lconst (Lambda.Const_char actual) -> assert_int_equal expected actual
  | _ -> OUnit.assert_failure "expected a folded Lambda character"

let typed_string s =
  match Typecore.constant (Ast_helper.Const.string s) with
  | Ok constant -> constant
  | Error _ -> OUnit.assert_failure "expected a typed string constant"

let assert_typed_template ~source_segments ~expected_semantics =
  let value = Ast_helper.Exp.constant (Ast_helper.Const.string "value") in
  let expression =
    Ast_helper.Exp.template (List.map located_string source_segments) [value]
  in
  let typed =
    Typecore.type_exp
      (Env.initial_safe_string ())
      expression ~context:(Some Error_message_utils.StringConcat)
  in
  begin match typed.exp_desc with
  | Texp_template
      {segments; values = [{exp_desc = Texp_constant (Const_string "value")}]}
    ->
    OUnit.assert_equal ~printer:Ext_obj.dump source_segments
      (List.map String_literal.template_source segments);
    OUnit.assert_equal ~printer:Ext_obj.dump expected_semantics
      (List.map String_literal.template_semantic segments)
  | _ -> OUnit.assert_failure "expected an explicit typed template"
  end;
  match Translcore.transl_exp typed with
  | Lprim
      {primitive = Ptemplate segments; args = [Lconst (Const_string "value")]}
    ->
    OUnit.assert_equal ~printer:Ext_obj.dump source_segments
      (List.map String_literal.template_source segments);
    OUnit.assert_equal ~printer:Ext_obj.dump expected_semantics
      (List.map String_literal.template_semantic segments)
  | _ -> OUnit.assert_failure "expected an explicit Lambda template"

let convert_typed_constant constant = Lambda.const_of_typed constant

let assert_js_string ~expected constant =
  match (Lam_compile_const.translate constant).J.expression_desc with
  | Str actual ->
    OUnit.assert_equal ~printer:(Printf.sprintf "%S") expected actual
  | _ -> OUnit.assert_failure "expected a JavaScript string expression"

let assert_external_js_string ~expected constant =
  match (Lam_compile_const.translate_arg_cst constant).J.expression_desc with
  | Str actual ->
    OUnit.assert_equal ~printer:(Printf.sprintf "%S") expected actual
  | _ -> OUnit.assert_failure "expected a JavaScript string expression"

let assert_external_json_literal ~expected constant =
  match (Lam_compile_const.translate_arg_cst constant).J.expression_desc with
  | Json_literal actual ->
    OUnit.assert_equal ~printer:(Printf.sprintf "%S") expected actual
  | _ -> OUnit.assert_failure "expected a JavaScript JSON literal expression"

let inline_string semantic =
  match
    Ast_external_mk.inline_const_of_expression
      (Ast_helper.Exp.constant
         (Pconst_string (String_literal.string_from_semantic semantic)))
  with
  | Some constant -> constant
  | None -> OUnit.assert_failure "expected an inline constant"

let assert_js_global ~expected (expression : J.expression) =
  match expression.expression_desc with
  | Var (Id ident) ->
    OUnit.assert_bool "expected a JavaScript global" (Ext_ident.is_js ident);
    OUnit.assert_equal ~printer:(Printf.sprintf "%S") expected ident.name
  | _ -> OUnit.assert_failure "expected a JavaScript global reference"

let template_payload source =
  Parsetree.PStr
    [Ast_helper.Str.eval (Ast_helper.Exp.template [located_string source] [])]

let tagged_payload tag source =
  let tag = Ast_helper.Exp.ident (Location.mknoloc (Longident.Lident tag)) in
  Parsetree.PStr
    [
      Ast_helper.Str.eval
        (Ast_helper.Exp.tagged_template tag [located_string source] []);
    ]

(* Equal literals compare equal, however they were built: the parser and the
   conversions from and to the v0 AST rely on it *)
let test_equal_literals_have_one_form _ =
  let from_source source =
    match String_literal.string_from_source source with
    | Some literal -> literal
    | None -> OUnit.assert_failure ("invalid source: " ^ source)
  in
  List.iter
    (fun (source, semantic) ->
      let literal = from_source source in
      OUnit.assert_equal ~printer:(Printf.sprintf "%S") source
        (String_literal.string_source literal);
      OUnit.assert_equal ~printer:(Printf.sprintf "%S") semantic
        (String_literal.string_semantic literal);
      OUnit.assert_bool ("one form of " ^ source)
        (literal = String_literal.string_from_semantic semantic))
    [("", ""); ("name", "name"); ("é😀", "é😀"); ({|a\nb|}, "a\nb")];
  (* A source without escapes that isn't the canonical spelling is kept *)
  let quote = from_source {|a"b|} in
  OUnit.assert_equal {|a"b|} (String_literal.string_source quote);
  OUnit.assert_equal {|a"b|} (String_literal.string_semantic quote);
  OUnit.assert_equal {|a\"b|}
    (String_literal.string_source (String_literal.string_from_semantic {|a"b|}));
  (* Without escapes, but malformed *)
  OUnit.assert_equal None (String_literal.string_from_source "a\xffb")

let contains_text text fragment =
  let text_length = String.length text in
  let fragment_length = String.length fragment in
  let rec from index =
    index + fragment_length <= text_length
    && (String.sub text index fragment_length = fragment || from (index + 1))
  in
  from 0

(* [-dparsetree] prints names as they are spelled in the source *)
let test_names_in_the_parse_tree_dump _ =
  let source =
    {|let o = {"\u0041": 1}
let read = o["\u0042"]
let write = () => o["\u0043"] = 1
type o = {"\u0044": int}
let f = x => switch x { | #"\u0045" => #"\u0046" }
type t = [< #"\u0047" > #"\u0047"]
|}
  in
  let parsed =
    Res_driver.parse_implementation_from_source ~display_filename:"Names.res"
      ~source
  in
  OUnit.assert_bool "the source is valid" (not parsed.invalid);
  let dump = Format.asprintf "%a" Printast.implementation parsed.parsetree in
  List.iter
    (fun expected ->
      OUnit.assert_bool
        (expected ^ " is in the dump:\n" ^ dump)
        (contains_text dump expected))
    [
      {|field "\u0041"|};
      {|Pexp_object_get "\u0042"|};
      {|Pexp_object_set "\u0043"|};
      {|method \u0044|};
      {|Ppat_variant "\u0045"|};
      {|Pexp_variant "\u0046"|};
      {|Rtag "\u0047" true|};
    ]

let suites =
  __FILE__
  >::: [
         ( "plain text" >:: fun _ ->
           assert_decoded ~encoded:"plain" ~expected:"plain" );
         ( "named escapes" >:: fun _ ->
           assert_decoded ~encoded:{|\b\f\n\r\t\v\0|}
             ~expected:"\b\012\n\r\t\011\000" );
         ( "semantic strings get canonical source spelling" >:: fun _ ->
           assert_encoded ~semantic:"\b\012\n\r\t\011\000\"\\😀"
             ~expected:{|\b\f\n\r\t\v\x00\"\\😀|} );
         "equal literals have one form" >:: test_equal_literals_have_one_form;
         "names in the parse tree dump" >:: test_names_in_the_parse_tree_dump;
         ( "escaped punctuation and non-escapes" >:: fun _ ->
           assert_decoded ~encoded:{|\\\"\'\ \$\`\a|} ~expected:{|\"' $`a|};
           assert_decoded ~encoded:"\\é" ~expected:"é" );
         ( "hex escapes" >:: fun _ ->
           assert_decoded ~encoded:{|\x61\xE9|} ~expected:"aé" );
         ( "unicode escapes" >:: fun _ ->
           assert_decoded ~encoded:{|\u0061\u20AC|} ~expected:"a€";
           assert_decoded ~encoded:{|\u{1f600}|} ~expected:"😀";
           assert_decoded ~encoded:{|\uD83D\uDE00|} ~expected:"😀" );
         ( "malformed UTF-8 is rejected" >:: fun _ ->
           List.iter
             (fun encoded ->
               OUnit.assert_equal ~printer:Ext_obj.dump None
                 (String_literal.decode_js_escapes encoded);
               OUnit.assert_equal ~printer:Ext_obj.dump None
                 (String_literal.decode_js_template_escapes encoded))
             ["\xc0\x80"; "\xed\xa0\x80"; "\xf4\x90\x80\x80"] );
         ( "line continuations" >:: fun _ ->
           assert_decoded ~encoded:"a\\\nb" ~expected:"ab";
           assert_decoded ~encoded:"a\\\rb" ~expected:"ab";
           assert_decoded ~encoded:"a\\\r\nb" ~expected:"ab";
           List.iter
             (fun separator ->
               let encoded = "a\\" ^ separator ^ "b" in
               assert_decoded ~encoded ~expected:"ab";
               assert_template_decoded ~encoded ~expected:"ab")
             ["\u{2028}"; "\u{2029}"] );
         ( "template line endings use JavaScript normalization" >:: fun _ ->
           assert_decoded ~encoded:"a\r\nb" ~expected:"a\r\nb";
           assert_template_decoded ~encoded:"a\rb" ~expected:"a\nb";
           assert_template_decoded ~encoded:"a\r\nb" ~expected:"a\nb";
           assert_template_decoded ~encoded:"a\\r\\nb" ~expected:"a\r\nb" );
         ( "templates reject legacy octal and decimal escapes" >:: fun _ ->
           assert_template_decoded ~encoded:{|a\0b|} ~expected:"a\000b";
           List.iter
             (fun encoded ->
               OUnit.assert_equal ~printer:Ext_obj.dump None
                 (String_literal.decode_js_template_escapes encoded))
             [{|a\1b|}; {|a\01b|}; {|a\8b|}] );
         ( "template segments reject interpolation openers" >:: fun _ ->
           assert_invalid_template "${value}";
           assert_template_decoded ~encoded:"\\${value}" ~expected:"${value}" );
         ( "raw templates decode only their surrounding syntax escapes"
         >:: fun _ ->
           OUnit.assert_equal ~printer:(Printf.sprintf "%S")
             {e|`${"hello"}` with \n and \t|e}
             (String_literal.decode_raw_template_source
                {e|\`\${"hello"}\` with \n and \t|e});
           OUnit.assert_equal ~printer:(Printf.sprintf "%S") "continued"
             (String_literal.decode_raw_template_source "con\\\r\ntinued") );
         ( "raw templates map decoded offsets to written ones" >:: fun _ ->
           let decoded, written_offset =
             String_literal.decode_raw_template_source_with_offsets
               {|\`a\\n\
b|}
           in
           OUnit.assert_equal ~printer:(Printf.sprintf "%S") "`a\\nb" decoded;
           OUnit.assert_equal
             ~printer:(fun offsets ->
               String.concat "," (List.map string_of_int offsets))
             [0; 2; 3; 5; 8; 9]
             (List.init (String.length decoded + 1) written_offset) );
         ( "ordinary literals become semantic strings" >:: fun _ ->
           assert_parsed_string ~source:{|\x61\n\uD83D\uDE00|}
             ~expected_semantic:"a\n😀" );
         ( "template expressions preserve source spelling" >:: fun _ ->
           let encoded = {|\x61|} in
           assert_parsed_template_literal ~source:encoded;
           assert_parsed_template_pattern ~source:encoded ~expected_semantic:"a";
           let expression =
             Ast_helper.Exp.template [located_string encoded] []
           in
           match
             (Bs_builtin_ppx.mapper.expr Bs_builtin_ppx.mapper expression)
               .pexp_desc
           with
           | Pexp_template {source_segments = [actual]; values = []} ->
             OUnit.assert_equal ~printer:(Printf.sprintf "%S") encoded
               actual.txt
           | _ -> OUnit.assert_failure "expected a template expression" );
         ( "tagged templates are rejected in patterns" >:: fun _ ->
           assert_invalid_tagged_template_pattern "json";
           assert_invalid_tagged_template_pattern "js" );
         ( "interpolated templates have an explicit parser representation"
         >:: fun _ ->
           assert_parsed_template ();
           assert_tagged_template_location ();
           assert_json_interpolation_is_a_tagged_template () );
         ( "template expression escapes are parser diagnostics" >:: fun _ ->
           List.iter assert_invalid_template_expression
             [{|bad \xZZ escape|}; {|a\1b|}; {|a\01b|}; {|a\8b|}] );
         ( "interpolated templates have an explicit typed representation"
         >:: fun _ ->
           assert_typed_template ~source_segments:[{|head\n|}; {|\u0061|}]
             ~expected_semantics:["head\n"; "a"];
           assert_typed_template ~source_segments:["head\r\n"; "tail\r"]
             ~expected_semantics:["head\n"; "tail\n"] );
         ( "constant templates remain nonexpansive" >:: fun _ ->
           let expression =
             Ast_helper.Exp.template [located_string "literal"] []
           in
           let typed =
             Typecore.type_exp
               (Env.initial_safe_string ())
               expression ~context:None
           in
           OUnit.assert_bool
             "an interpolation-free template should generalize like a string \
              constant"
             (Typecore.is_nonexpansive typed) );
         ( "invalid encoded values are rejected" >:: fun _ ->
           List.iter
             (fun encoded ->
               OUnit.assert_equal ~printer:Ext_obj.dump None
                 (String_literal.decode_js_escapes encoded))
             [
               {|trailing\|};
               {|\x6|};
               {|\xGG|};
               {|\u061|};
               {|\u{}|};
               {|\u{110000}|};
               {|\uD800|};
               {|\uDC00|};
               {|\uD800\u0041|};
               {|\uDC00\uD800|};
               "\128";
               "\195";
               "\195A";
               "\\\195";
             ] );
         ( "invalid UTF-8 is reported after an earlier diagnostic" >:: fun _ ->
           assert_invalid_utf8_after_diagnostic () );
         ( "scanner rejects invalid braced Unicode escapes" >:: fun _ ->
           assert_invalid_string {|\u{}|};
           assert_invalid_string {|\u{110000}|} );
         ( "backquoted patterns reject lone surrogate escapes" >:: fun _ ->
           assert_invalid_backquoted_pattern {|\uD800|};
           assert_invalid_backquoted_pattern {|\uDC00|} );
         ( "invalid backquoted pattern after an earlier diagnostic" >:: fun _ ->
           assert_invalid_backquoted_pattern_after_diagnostic () );
         ( "character literals retain source and semantic forms" >:: fun _ ->
           assert_parsed_char ~source:{|\u{61}|} ~expected_semantic:0x61;
           OUnit.assert_equal ~printer:(Printf.sprintf "%S") {e|\x00|e}
             (String_literal.encode_char_source 0x00);
           OUnit.assert_equal ~printer:(Printf.sprintf "%S") "😀"
             (String_literal.encode_char_source 0x1f600);
           OUnit.assert_equal ~printer:(Printf.sprintf "%S") {|\u{D800}|}
             (String_literal.encode_char_source 0xd800) );
         ( "character patterns are not tagged templates" >:: fun _ ->
           let pattern =
             Ast_helper.Pat.constant
               (Parsetree.Pconst_char {source = "a"; semantic = 0x61})
           in
           let transformed =
             Bs_builtin_ppx.mapper.pat Bs_builtin_ppx.mapper pattern
           in
           OUnit.assert_equal ~printer:Ext_obj.dump pattern.ppat_desc
             transformed.ppat_desc );
         ( "typed constants contain only semantic strings" >:: fun _ ->
           let semantic = typed_string "a\n😀" in
           OUnit.assert_equal ~printer:Ext_obj.dump
             (Asttypes.Const_string "a\n😀") semantic;
           OUnit.assert_equal ~printer:Ext_obj.dump
             (Ast_helper.Const.string "a\n😀")
             (Untypeast.constant semantic) );
         ( "constant backquoted attribute strings become semantic" >:: fun _ ->
           OUnit.assert_equal ~printer:Ext_obj.dump (Some "a\n😀")
             (Ast_payload.semantic_string_of_payload
                (template_payload {|\x61\n\uD83D\uDE00|}));
           OUnit.assert_equal ~printer:Ext_obj.dump (Some "a\n😀")
             (Builtin_attributes.deprecated_of_attrs
                [
                  ( Location.mkloc "deprecated" Location.none,
                    template_payload {|\x61\n\uD83D\uDE00|} );
                ]);
           OUnit.assert_equal ~printer:Ext_obj.dump None
             (Ast_payload.semantic_string_of_payload
                (tagged_payload "json" {|{"answer":42}|}));
           match
             Ast_payload.semantic_string_of_payload
               (template_payload {|\uD800|})
           with
           | _ -> OUnit.assert_failure "expected an invalid string escape"
           | exception Loc_report.Error _ -> () );
         ( "error extensions accept backquoted messages" >:: fun _ ->
           let extension =
             ( Location.mknoloc "error",
               template_payload {|message\nwith context|} )
           in
           let error = Builtin_attributes.error_of_extension extension in
           OUnit.assert_equal ~printer:(Printf.sprintf "%S")
             "message\nwith context" error.msg;
           let extension_with_highlight =
             ( Location.mknoloc "error",
               Parsetree.PStr
                 [
                   Ast_helper.Str.eval
                     (Ast_helper.Exp.template
                        [located_string {|plain\nmessage|}]
                        []);
                   Ast_helper.Str.eval
                     (Ast_helper.Exp.template
                        [located_string {|highlighted\nmessage|}]
                        []);
                 ] )
           in
           let error =
             Builtin_attributes.error_of_extension extension_with_highlight
           in
           OUnit.assert_equal ~printer:(Printf.sprintf "%S")
             "highlighted\nmessage" error.if_highlight );
         ( "external string constants have explicit representations" >:: fun _ ->
           OUnit.assert_equal ~printer:Ext_obj.dump
             (External_ffi_types.Const_string "a\n😀") (inline_string "a\n😀");
           assert_external_js_string ~expected:{|\x61|}
             (External_arg_spec.cst_string {|\x61|});
           assert_external_json_literal ~expected:{|{"answer":42}|}
             (External_arg_spec.cst_json {|{"answer":42}|});
           let json = Js_exp_make.json_literal {| {answer: 42} |} in
           OUnit.assert_bool "expected JSON literals to be side-effect free"
             (Js_analyzer.no_side_effect_expression json);
           OUnit.assert_bool
             "expected allocating JSON literals not to duplicate"
             (not (Js_analyzer.is_okay_to_duplicate json));
           OUnit.assert_bool "expected JSON literals not to compare as strings"
             (not
                (Js_analyzer.eq_expression json
                   (Js_exp_make.json_literal {| {answer: 42} |})));
           (match (Js_exp_make.typeof json).expression_desc with
           | Typeof argument ->
             OUnit.assert_bool "expected typeof to preserve the JSON expression"
               (json == argument)
           | _ -> OUnit.assert_failure "expected a runtime typeof expression");
           OUnit.assert_equal ~printer:(Printf.sprintf "%S") {| {answer: 42} |}
             (Js_dump.string_of_expression json) );
         ( "Lambda constants contain semantic strings" >:: fun _ ->
           let semantic =
             convert_typed_constant (Asttypes.Const_string "a\n😀")
           in
           OUnit.assert_equal ~printer:Ext_obj.dump (Lambda.Const_string "a\n😀")
             semantic );
         ( "JavaScript IR distinguishes strings and template literals"
         >:: fun _ ->
           assert_js_string ~expected:"a\n😀" (Lambda.Const_string "a\n😀");
           let semantic = Js_exp_make.str "a" in
           let template = template_literal {|\x61|} in
           OUnit.assert_equal ~printer:(Printf.sprintf "%S") {|`\x61`|}
             (Js_dump.string_of_expression template);
           (match (Js_exp_make.string_length template).expression_desc with
           | Number (Int {i = 1l}) -> ()
           | _ ->
             OUnit.assert_failure
               "expected template literal length to use its semantic value");
           (match
              (Js_exp_make.string_append semantic template).expression_desc
            with
           | Str "aa" -> ()
           | _ -> OUnit.assert_failure "expected string literals to fold");
           (match
              (Js_exp_make.string_append template (template_literal "b"))
                .expression_desc
            with
           | Str "ab" -> ()
           | _ -> OUnit.assert_failure "expected template literals to fold");
           let tagged =
             Js_exp_make.tagged_template
               (Js_exp_make.js_global "tag")
               [{|a\n|}; " b"]
               [Js_exp_make.small_int 1]
           in
           (match tagged.expression_desc with
           | Tagged_template (_, segments, [_]) ->
             OUnit.assert_equal ~printer:Ext_obj.dump [{|a\n|}; " b"] segments
           | _ ->
             OUnit.assert_failure
               "expected tagged templates to own their encoded segments");
           OUnit.assert_equal ~printer:(Printf.sprintf "%S") {|tag`a\n${1} b`|}
             (Js_dump.string_of_expression tagged) );
         ( "template line-ending semantics drive constant folding" >:: fun _ ->
           let source = "a\r\nb" in
           let template = template_literal source in
           OUnit.assert_equal ~printer:(Printf.sprintf "%S") "`a\r\nb`"
             (Js_dump.string_of_expression template);
           (match (Js_exp_make.string_length template).expression_desc with
           | Number (Int {i = 3l}) -> ()
           | _ ->
             OUnit.assert_failure
               "expected template length to use normalized line endings");
           match
             (Js_exp_make.string_equal template (Js_exp_make.str "a\nb"))
               .expression_desc
           with
           | Bool true -> ()
           | _ ->
             OUnit.assert_failure
               "expected template equality to use normalized line endings" );
         ( "interpolated templates remain explicit in JavaScript IR" >:: fun _ ->
           let segments =
             [template_segment {|head\n\${literal}\`|}; template_segment "tail"]
           in
           let value =
             Js_exp_make.string_append
               (Js_exp_make.js_global "left")
               (Js_exp_make.js_global "right")
           in
           let template = Js_exp_make.interpolated_template segments [value] in
           (match template.expression_desc with
           | Interpolated_template {segments = actual_segments; values = [_]} ->
             OUnit.assert_equal ~printer:Ext_obj.dump segments actual_segments
           | _ ->
             OUnit.assert_failure
               "expected an explicit JavaScript IR interpolation");
           OUnit.assert_equal ~printer:(Printf.sprintf "%S")
             {|`head\n\${literal}\`${left + right}tail`|}
             (Js_dump.string_of_expression template);
           let nested_literal = template_literal {e|\${nested}\`|e} in
           let flattened =
             Js_exp_make.interpolated_template
               [template_segment "head"; template_segment "tail"]
               [nested_literal]
           in
           OUnit.assert_equal ~printer:(Printf.sprintf "%S")
             {e|`head\${nested}\`tail`|e}
             (Js_dump.string_of_expression flattened);
           let escaped_literal = template_literal {e|\x61|e} in
           let canonicalized =
             Js_exp_make.interpolated_template
               [template_segment "head"; template_segment "tail"]
               [escaped_literal]
           in
           OUnit.assert_equal ~printer:(Printf.sprintf "%S")
             {e|`head\x61tail`|e}
             (Js_dump.string_of_expression canonicalized);
           let boundary =
             Js_exp_make.interpolated_template
               [template_segment "$"; template_segment ""]
               [template_literal "{x}"]
           in
           OUnit.assert_equal ~printer:(Printf.sprintf "%S") {e|`\${x}`|e}
             (Js_dump.string_of_expression boundary);
           let already_escaped_boundary =
             Js_exp_make.interpolated_template
               [template_segment "\\$"; template_segment ""]
               [template_literal "{x}"]
           in
           OUnit.assert_equal ~printer:(Printf.sprintf "%S") {e|`\${x}`|e}
             (Js_dump.string_of_expression already_escaped_boundary);
           let null_digit_boundary =
             Js_exp_make.interpolated_template
               [template_segment "\\0"; template_segment ""]
               [template_literal "1"]
           in
           OUnit.assert_equal ~printer:(Printf.sprintf "%S") {e|`\x001`|e}
             (Js_dump.string_of_expression null_digit_boundary);
           let escaped_slash_null_boundary =
             Js_exp_make.interpolated_template
               [template_segment "\\\\0"; template_segment ""]
               [template_literal "1"]
           in
           OUnit.assert_equal ~printer:(Printf.sprintf "%S") {e|`\\01`|e}
             (Js_dump.string_of_expression escaped_slash_null_boundary);
           let line_ending_boundary =
             Js_exp_make.interpolated_template
               [template_segment "a\r"; template_segment "\nb"]
               [template_literal ""]
           in
           OUnit.assert_equal ~printer:(Printf.sprintf "%S") {e|`a\n\nb`|e}
             (Js_dump.string_of_expression line_ending_boundary) );
         ( "JavaScript references are not encoded as strings" >:: fun _ ->
           let value = Js_exp_make.var (Ext_ident.create "value") in
           (match (Js_exp_make.is_array value).expression_desc with
           | Call
               ( {expression_desc = Static_index (array, "isArray", None)},
                 [argument],
                 _ ) ->
             assert_js_global ~expected:"Array" array;
             OUnit.assert_bool "expected the original argument"
               (Js_analyzer.eq_expression value argument)
           | _ -> OUnit.assert_failure "expected an Array.isArray call");
           (match
              Js_exp_make.and_
                (Js_exp_make.is_array value)
                (Js_exp_make.triple_equal value (Js_exp_make.str "literal"))
            with
           | {expression_desc = Bool false} -> ()
           | _ ->
             OUnit.assert_failure
               "expected Array.isArray simplification to remain active");
           let date =
             Lam_compile_external_call.class_constructor ~loc:Location.none
               (Variant_runtime.Instance.global "Date")
           in
           (match Js_exp_make.instanceof value date with
           | {expression_desc = Bin (InstanceOf, argument, constructor)} ->
             OUnit.assert_bool "expected the original argument"
               (Js_analyzer.eq_expression value argument);
             assert_js_global ~expected:"Date" constructor
           | _ -> OUnit.assert_failure "expected an instanceof expression");
           match
             (Lam_compile_external_call.class_constructor ~loc:Location.none
                (Variant_runtime.Instance.global "Intl.Locale"))
               .expression_desc
           with
           | Static_index (intl, "Locale", None) ->
             assert_js_global ~expected:"Intl" intl
           | _ -> OUnit.assert_failure "expected Intl.Locale" );
         ( "semantic string equality folds directly" >:: fun _ ->
           let assert_equal_result expected left right =
             match (Js_exp_make.string_equal left right).expression_desc with
             | Bool actual -> OUnit.assert_equal expected actual
             | _ -> OUnit.assert_failure "expected folded string equality"
           in
           assert_equal_result true
             (Js_exp_make.str "a\n😀")
             (Js_exp_make.str "a\n😀");
           assert_equal_result false (Js_exp_make.str "a") (Js_exp_make.str "é");
           assert_equal_result true (Js_exp_make.str "a")
             (template_literal {|\x61|}) );
         ( "UTF-16 length" >:: fun _ ->
           assert_int_equal 0 (String_literal.utf16_length "");
           assert_int_equal 3 (String_literal.utf16_length "abc");
           assert_int_equal 1 (String_literal.utf16_length "é");
           assert_int_equal 2 (String_literal.utf16_length "😀");
           assert_int_equal 4 (String_literal.utf16_length "a😀b") );
         ( "codePointAt with UTF-16 indices" >:: fun _ ->
           assert_code_point_at "a😀b" (-1) None;
           assert_code_point_at "a😀b" 0 (Some 0x61);
           assert_code_point_at "a😀b" 1 (Some 0x1f600);
           assert_code_point_at "a😀b" 2 (Some 0xde00);
           assert_code_point_at "a😀b" 3 (Some 0x62);
           assert_code_point_at "a😀b" 4 None );
         ( "byte offsets of UTF-16 indices" >:: fun _ ->
           let offset = String_literal.utf8_offset_of_utf16_index "aé😀b" in
           assert_int_equal 0 (offset 0);
           assert_int_equal 1 (offset 1);
           assert_int_equal 3 (offset 2);
           assert_int_equal 7 (offset 3);
           assert_int_equal 7 (offset 4);
           assert_int_equal 8 (offset 5);
           assert_int_equal 8 (offset 9);
           assert_int_equal 1
             (String_literal.utf8_offset_of_utf16_index "\xffa" 1) );
         ( "UTF-16 lengths between byte offsets" >:: fun _ ->
           let length = String_literal.utf16_length_between "aé😀b" in
           assert_int_equal 0 (length 0 0);
           assert_int_equal 1 (length 0 1);
           assert_int_equal 2 (length 0 3);
           assert_int_equal 4 (length 0 7);
           assert_int_equal 5 (length 0 8);
           assert_int_equal 5 (length 0 99);
           assert_int_equal 3 (length 1 7);
           assert_int_equal 1 (String_literal.utf16_length_between "\xffa" 0 1)
         );
         ( "Lambda string length uses UTF-16 units" >:: fun _ ->
           Lambda.prim ~primitive:Lambda.Pstringlength
             ~args:[semantic_string "a😀b"]
             Location.none
           |> assert_lam_int 4 );
         ( "Lambda string indexing uses codePointAt semantics" >:: fun _ ->
           Lambda.prim ~primitive:Lambda.Pstringrefs
             ~args:[semantic_string "a😀b"; lam_int 1]
             Location.none
           |> assert_lam_char 0x1f600;
           Lambda.prim ~primitive:Lambda.Pstringrefu
             ~args:[semantic_string "a😀b"; lam_int 2]
             Location.none
           |> assert_lam_char 0xde00 );
         ( "JS string length uses UTF-16 units" >:: fun _ ->
           match
             (Js_exp_make.string_length (Js_exp_make.str "a😀b")).expression_desc
           with
           | J.Number (Js_op.Int {i}) ->
             OUnit.assert_equal ~printer:Int32.to_string 4l i
           | _ -> OUnit.assert_failure "expected a folded JavaScript integer" );
       ]
