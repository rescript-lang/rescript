let ( >:: ), ( >::: ) = OUnit.(( >:: ), ( >::: ))

let binding_lambda = Ounit_lambda_source.binding ~module_name:"ExternalValue"

let unexpected lam =
  OUnit.assert_failure ("unexpected Lambda: " ^ Printlambda.lambda_to_string lam)

let suites =
  __FILE__
  >::: [
         ( "an external with a named function type is read, not called"
         >:: fun _ ->
           match
             binding_lambda ~name:"f"
               "type callback = int => unit\n\
                @val external log: callback = \"log\"\n\
                let f = log\n"
           with
           | Lprim {primitive = Pjs_call {prim_name = "log"}; args = []} -> ()
           | lam -> unexpected lam );
         ( "calling it replaces the result with unit" >:: fun _ ->
           match
             binding_lambda ~name:"result"
               "type callback = int => unit\n\
                @val external log: callback = \"log\"\n\
                let result = log(1)\n"
           with
           | Lsequence
               ( Lprim {primitive = Pjs_call {prim_name = "log"}; args = [_]},
                 Lconst (Const_js_undefined {is_unit = true}) ) ->
             ()
           | lam -> unexpected lam );
         ( "an external of type unit is replaced with unit" >:: fun _ ->
           match
             binding_lambda ~name:"u"
               "@val external value: unit = \"value\"\nlet u = value\n"
           with
           | Lsequence
               ( Lprim {primitive = Pjs_call {prim_name = "value"}; args = []},
                 Lconst (Const_js_undefined {is_unit = true}) ) ->
             ()
           | lam -> unexpected lam );
       ]
