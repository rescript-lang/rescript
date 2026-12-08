open OUnit

let ( =~ ) = OUnit.assert_equal

let runtime name : Variant_runtime.tagged_block =
  {tag = {name; literal = String name}; tag_name = None}

let constructor name =
  Lambda.Blk_constructor {name; num_nonconst = 1; runtime = runtime name}

let literal name value : Variant_runtime.constructor_case =
  Constant {name; literal = value}

let block name shape : Variant_runtime.constructor_case =
  Block (Untagged {tag = {name; literal = String name}; block_type = shape})

let action s = Lambda.const (Const_string s)

let variant_switch ~constructors ~cases ~default : Lambda.lambda_switch =
  let layout =
    Variant_runtime.make_layout
      ~configuration:{unboxed = true; tag_name = None}
      (Array.of_list constructors)
  in
  let consts, blocks =
    List.partition
      (fun (case, _) ->
        match case with
        | Variant_runtime.Constant _ -> true
        | Block _ -> false)
      cases
  in
  let keys =
    List.map (fun (case, result) ->
        (Lambda.Switch_constructor case, action result, Lambda.no_branch_loc))
  in
  {
    sw_consts_full = List.length consts = Variant_runtime.num_constants layout;
    sw_consts = keys consts;
    sw_blocks_full = List.length blocks = Variant_runtime.num_blocks layout;
    sw_blocks = keys blocks;
    sw_failaction =
      Option.map (fun d -> (action d, Lambda.no_branch_loc)) default;
    sw_dispatch = Switch_variant (Variant_runtime.matching_facts layout);
    sw_loc = Location.none;
  }

let assert_fold sw value expected =
  action expected =~ Lambda.switch (Lambda.const value) sw

let assert_deferred sw value =
  match Lambda.switch (Lambda.const value) sw with
  | Lswitch _ -> ()
  | _ -> assert_failure "unknown runtime representation must retain dispatch"

let switch_tests =
  let primary = literal "Primary" (String "primary") in
  let color = block "Color" StringType in
  let color_switch =
    variant_switch ~constructors:[primary; color]
      ~cases:[(primary, "literal"); (color, "payload")]
      ~default:None
  in
  [
    ( "inline records remain objects" >:: fun _ ->
      let record = block "Record" ObjectType in
      let runtime =
        match record with
        | Block runtime -> runtime
        | Constant _ -> assert false
      in
      let tag =
        Lambda.blk_record_inlined
          [|("x", false)|]
          "Record" 1 ~runtime Asttypes.Immutable
      in
      let sw =
        variant_switch ~constructors:[primary; record]
          ~cases:[(primary, "literal"); (record, "record")]
          ~default:None
      in
      assert_fold sw (Const_block (tag, [Const_int 1l])) "record" );
    ( "literal values precede payload shapes" >:: fun _ ->
      assert_fold color_switch (Const_string "primary") "literal";
      assert_fold color_switch (Const_string "blue") "payload";
      assert_fold color_switch
        (Const_constructor {name = "Alias"; literal = String "primary"})
        "literal" );
    ( "declaration literals missing from match select default" >:: fun _ ->
      let sw =
        variant_switch ~constructors:[primary; color]
          ~cases:[(color, "payload")]
          ~default:(Some "default")
      in
      assert_fold sw (Const_string "primary") "default";
      assert_fold sw (Const_string "blue") "payload" );
    ( "absent payload arm selects default" >:: fun _ ->
      let sw =
        variant_switch ~constructors:[primary; color]
          ~cases:[(primary, "literal")]
          ~default:(Some "default")
      in
      assert_fold sw (Const_string "blue") "default" );
    ( "ints and floats use JavaScript numeric equality" >:: fun _ ->
      let one = literal "One" (Int 1) in
      let number = block "Number" NumberType in
      let sw =
        variant_switch ~constructors:[one; number]
          ~cases:[(one, "literal"); (number, "number")]
          ~default:None
      in
      assert_fold sw (Const_float "1.") "literal";
      assert_fold sw (Const_int 1l) "literal";
      assert_fold sw (Const_float "2.5") "number" );
    ( "integer tag emission truncates to 32 bits" >:: fun _ ->
      let one = literal "One" (Int 4294967297) in
      let number = block "Number" NumberType in
      let sw =
        variant_switch ~constructors:[one; number]
          ~cases:[(one, "literal"); (number, "number")]
          ~default:None
      in
      assert_fold sw (Const_int 1l) "literal";
      assert_fold sw (Const_float "1.") "literal" );
    ( "array and object constants have distinct runtime shapes" >:: fun _ ->
      let array = block "Array" (InstanceType Array) in
      let obj = block "Object" ObjectType in
      let sw =
        variant_switch ~constructors:[array; obj]
          ~cases:[(array, "array"); (obj, "object")]
          ~default:None
      in
      assert_fold sw (Const_block (Blk_tuple, [Const_int 1l])) "array";
      assert_fold sw
        (Const_block
           ( Lambda.blk_record [|("0", false)|] Asttypes.Immutable ~array:true,
             [Const_int 1l] ))
        "array";
      assert_fold sw
        (Const_block
           ( Lambda.blk_record [|("x", false)|] Asttypes.Immutable ~array:false,
             [Const_int 1l] ))
        "object" );
    ( "null without a null case is an object" >:: fun _ ->
      let record = block "Record" ObjectType in
      let text = block "Text" StringType in
      let sw =
        variant_switch ~constructors:[record; text]
          ~cases:[(record, "record"); (text, "text")]
          ~default:None
      in
      assert_fold sw Const_js_null "record" );
    ( "empty list is zero at runtime" >:: fun _ ->
      let zero = literal "Zero" (Int 0) in
      let values = block "Values" UnknownType in
      let sw =
        variant_switch ~constructors:[zero; values]
          ~cases:[(zero, "zero"); (values, "values")]
          ~default:None
      in
      assert_fold sw (Const_constructor {name = "[]"; literal = Int 0}) "zero"
    );
    ( "unknown values do not select default" >:: fun _ ->
      let one = literal "One" (BigInt "1") in
      let value = block "Value" UnknownType in
      let sw =
        variant_switch ~constructors:[one; value]
          ~cases:[(one, "one")]
          ~default:(Some "default")
      in
      List.iter (assert_deferred sw) [Const_char 65; Const_some (Const_int 1l)]
    );
    ( "bigints compare by value" >:: fun _ ->
      let one = literal "One" (BigInt "1") in
      let value = block "Value" UnknownType in
      let sw =
        variant_switch ~constructors:[one; value]
          ~cases:[(one, "one")]
          ~default:(Some "default")
      in
      assert_fold sw (Const_bigint (true, "1")) "one";
      assert_fold sw (Const_bigint (true, "01")) "one";
      assert_fold sw (Const_bigint (false, "1")) "default";
      assert_fold sw
        (Const_constructor {name = "DecimalTen"; literal = BigInt "1_0"})
        "default" );
    ( "tagged switch still folds by constructor" >:: fun _ ->
      let runtime = runtime "Color" in
      let case = Variant_runtime.Block (Tagged runtime) in
      let sw =
        variant_switch ~constructors:[primary; case]
          ~cases:[(primary, "literal"); (case, "payload")]
          ~default:None
      in
      assert_fold sw
        (Const_block (constructor "Color", [Const_string "primary"]))
        "payload";
      let sw =
        {
          sw with
          sw_blocks = [];
          sw_blocks_full = false;
          sw_failaction = Some (action "default", Lambda.no_branch_loc);
        }
      in
      assert_fold sw
        (Const_block (constructor "Color", [Const_string "primary"]))
        "default" );
  ]

let suites =
  __FILE__
  >::: switch_tests
       @ [
           ( "constant constructors compare by runtime value" >:: fun _ ->
             let compare op a b =
               Lambda.prim ~primitive:(Pintcomp op)
                 ~args:[Lambda.const a; Lambda.const b]
                 Location.none
             in
             let named =
               Lambda.Const_constructor {name = "A"; literal = String "A"}
             and declared =
               Lambda.Const_constructor {name = "B"; literal = String "A"}
             and other =
               Lambda.Const_constructor {name = "C"; literal = String "C"}
             and number =
               Lambda.Const_constructor {name = "D"; literal = Float "1.0"}
             and same_number =
               Lambda.Const_constructor {name = "E"; literal = Float "1"}
             in
             Lambda.const Const_js_true =~ compare Ceq named declared;
             Lambda.const Const_js_false =~ compare Ceq named other;
             Lambda.const Const_js_true =~ compare Cneq named other;
             Lambda.const Const_js_true =~ compare Ceq number same_number );
           ( "integer pattern constants agree with Lambda" >:: fun _ ->
             List.iter
               (fun (literal, expected) ->
                 match Typecore.constant (Pconst_integer (literal, None)) with
                 | Ok (Asttypes.Const_int value as typed) ->
                   expected =~ value;
                   Lambda.Const_int (Int32.of_int expected)
                   =~ Lambda.const_of_typed typed
                 | _ ->
                   assert_failure ("integer literal was rejected: " ^ literal))
               [
                 ("-0xFFFF_FFFF", 1);
                 ("0xFFFF_FFFF", -1);
                 ("2147483647", 2147483647);
                 ("-2147483648", -2147483648);
               ] );
           ( "overflow parsing keeps its existing host limits" >:: fun _ ->
             let result =
               Typecore.constant (Pconst_integer ("2147483649", None))
             in
             if Sys.int_size > 32 then
               Ok (Asttypes.Const_int (-2147483647)) =~ result
             else Error (Typecore.Literal_overflow "int") =~ result;
             Error (Typecore.Literal_overflow "int")
             =~ Typecore.constant
                  (Pconst_integer ("999999999999999999999999999", None)) );
           ( "record array layout" >:: fun _ ->
             (* a field [name], renamed to [runtime] by [@as] if given *)
             let field (name, runtime) : Types.label_declaration =
               {
                 ld_id = Ident.create name;
                 ld_runtime_name = runtime;
                 ld_mutable = Asttypes.Immutable;
                 ld_optional = false;
                 ld_type = Ctype.newvar ();
                 ld_loc = Location.none;
                 ld_attributes = [];
               }
             in
             List.iter
               (fun (fields, expected) ->
                 OUnit.assert_equal expected
                   (Record_runtime.is_array (List.map field fields)))
               [
                 ([], false);
                 ([("a", Some "0")], true);
                 ([("a", Some "0"); ("b", Some "1")], true);
                 ([("a", Some "1")], false);
                 ([("a", Some "1"); ("b", Some "0")], false);
                 ([("a", Some "0"); ("b", Some "2")], false);
                 ([("a", Some "0"); ("b", None)], false);
                 ([("a", Some "00")], false);
                 ([("name", None)], false);
               ] );
           ( "regexp literals lower to raw JavaScript" >:: fun _ ->
             let expression = Ast_helper.Exp.regexp {|a\/b\d|} "ig" in
             let wire =
               Ast_mapper_to0.default_mapper.expr Ast_mapper_to0.default_mapper
                 expression
             in
             let payload_loc = {Location.none with loc_ghost = false} in
             let payload_attr =
               (Location.mknoloc "test.payload", Parsetree0.PStr [])
             in
             let legacy ?(delimiter = Some "js") ?(attrs = []) () =
               Ast_helper0.Exp.extension
                 ( Location.mknoloc "re",
                   Parsetree0.PStr
                     [
                       Ast_helper0.Str.eval
                         (Ast_helper0.Exp.constant ~loc:payload_loc ~attrs
                            (Parsetree0.Pconst_string ({|/a\/b\d/ig|}, delimiter)));
                     ] )
             in
             List.iter
               (fun wire ->
                 let expression =
                   Ast_mapper_from0.default_mapper.expr
                     Ast_mapper_from0.default_mapper wire
                 in
                 (match expression.Parsetree.pexp_desc with
                 | Pexp_regexp {pattern; flags} ->
                   OUnit.assert_equal {|a\/b\d|} pattern;
                   OUnit.assert_equal "ig" flags
                 | _ ->
                   OUnit.assert_failure
                     "AST0 regexp must leave the bridge as a literal");
                 let lowered =
                   Bs_builtin_ppx.mapper.expr Bs_builtin_ppx.mapper expression
                 in
                 let raw =
                   match lowered.Parsetree.pexp_desc with
                   | Pexp_constraint
                       ( raw,
                         {
                           ptyp_desc =
                             Ptyp_constr
                               ( {
                                   txt =
                                     Longident.Ldot (Lident "Stdlib_RegExp", "t");
                                 },
                                 [] );
                         } ) ->
                     raw
                   | _ ->
                     OUnit.assert_failure "expected the regexp type constraint"
                 in
                 let structure =
                   [
                     Ast_helper.Str.value Asttypes.Nonrecursive
                       [
                         Ast_helper.Vb.mk
                           (Ast_helper.Pat.var (Location.mknoloc "regexp"))
                           raw;
                       ];
                   ]
                 in
                 let typed, signature, env =
                   Typemod.type_structure (Env.initial_safe_string ()) structure
                 in
                 let implementation =
                   Translmod.transl_implementation "RegexpTest" env signature
                     (typed, Typedtree.Tcoerce_none)
                 in
                 let sources = ref [] in
                 let rec collect lambda =
                   (match lambda with
                   | Lambda.Lprim {primitive = Praw_js_code {code}; args = []}
                     ->
                     sources := code :: !sources
                   | _ -> ());
                   Lambda_traverse.iter collect lambda
                 in
                 collect implementation.lambda;
                 OUnit.assert_equal ~printer:Ext_obj.dump [{|/a\/b\d/ig|}]
                   !sources)
               [
                 wire;
                 legacy ();
                 legacy ~attrs:[payload_attr] ();
                 legacy ~delimiter:None ();
               ] );
           ( "typed string constants" >:: fun _ ->
             Lambda.const_string "value" =~ Lambda.Const_string "value" );
           ( "compiler-generated strings normalize malformed bytes" >:: fun _ ->
             let constant = Lambda.const_string "a\xffé" in
             constant =~ Lambda.Const_string "aÿé";
             match
               Lambda.prim ~primitive:Lambda.Pstringlength
                 ~args:[Lambda.const constant]
                 Location.none
             with
             | Lambda.Lconst (Lambda.Const_int length) -> 3l =~ length
             | _ -> OUnit.assert_failure "expected a folded string length" );
           ( "a nested None is an allocating constant" >:: fun _ ->
             let none = Lambda.Const_js_undefined {is_unit = false} in
             let some x = Lambda.Const_some x in
             let int = Lambda.Const_int 1l in
             List.iter
               (fun (constant, expected) ->
                 OUnit.assert_equal ~printer:string_of_bool expected
                   (Lambda.const_is_allocating constant))
               [
                 (some none, true);
                 (some (some none), true);
                 (some int, false);
                 (some (some int), false);
                 (none, false);
               ] );
         ]
