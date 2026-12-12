let ( >:: ), ( >::: ) = OUnit.(( >:: ), ( >::: ))

module E = Js_exp_make

let statement desc : J.statement =
  {statement_desc = desc; comment = None; source_loc = None}

let case body : J.case_clause =
  {switch_body = body; should_break = true; comment = None; source_loc = None}

(* [switch (g) { case 1: let g = 1; f(g, <global g>) }] *)
let switch_on_global () =
  let local = Ident.create "g" in
  let read_global =
    statement
      (Exp
         (E.call ~info:Js_call_info.na_full_call (E.js_global "f")
            [E.var local; E.js_global "g"]))
  in
  let body =
    [
      Js_stmt_make.define_variable ~kind:Lambda.Strict local (E.small_int 1);
      read_global;
    ]
  in
  let program : J.program =
    {
      block = [statement (Int_switch (E.js_global "g", [(1, case body)], None))];
      exports = [];
      export_set = Set_ident.empty;
      assignable = Set_ident.empty;
    }
  in
  Js_pass_external_shadow.program ~imports:[] program

(* [f(<global g>)] in a module that imports a module printed as [g], with
   [dynamic_import] as given, which no expression names. *)
let read_global_with_import ~dynamic_import =
  let program : J.program =
    {
      block =
        [
          statement
            (Exp
               (E.call ~info:Js_call_info.na_full_call (E.js_global "f")
                  [E.js_global "g"]));
        ];
      exports = [];
      export_set = Set_ident.empty;
      assignable = Set_ident.empty;
    }
  in
  let import =
    Lam_module_ident.of_ml ~dynamic_import (Ident.create_persistent "g")
  in
  match Js_pass_external_shadow.program ~imports:[import] program with
  | {block = [{statement_desc = Exp {expression_desc = Call (_, [arg], _)}}]} ->
    arg
  | _ -> OUnit.assert_failure "unexpected program shape"

let is_global_read (e : J.expression) =
  match e.expression_desc with
  | Var (Id id) -> Ext_ident.is_js id && id.name = "g"
  | _ -> false

let is_global_this_read (e : J.expression) =
  match e.expression_desc with
  | Static_index ({expression_desc = Var (Id gt)}, "g", _) ->
    Ext_ident.is_js gt && gt.name = "globalThis"
  | _ -> false

let suites =
  __FILE__
  >::: [
         ( "new on a global path needs no parentheses, unlike a call's field"
         >:: fun _ ->
           let construct obj =
             Js_dump.string_of_expression (E.new_ (E.dot obj "Box") [])
           in
           OUnit.assert_equal ~printer:Fun.id "new ns.Box()"
             (construct (E.js_global "ns"));
           let call =
             E.call ~info:Js_call_info.na_full_call (E.js_global "f") []
           in
           OUnit.assert_equal ~printer:Fun.id "new (f().Box)()" (construct call)
         );
         ( "switch discriminant is read outside the scope of the cases"
         >:: fun _ ->
           match switch_on_global () with
           | {block = [{statement_desc = Int_switch (discr, [(_, c)], None)}]}
             -> (
             OUnit.assert_bool "discriminant reads the global directly"
               (is_global_read discr);
             match c.switch_body with
             | [_; {statement_desc = Exp {expression_desc = Call (_, args, _)}}]
               ->
               OUnit.assert_bool "read in the case goes through globalThis"
                 (List.exists is_global_this_read args)
             | _ -> OUnit.assert_failure "unexpected case body")
           | _ -> OUnit.assert_failure "unexpected program shape" );
         ( "a module imported only for its side effects is a binding in scope"
         >:: fun _ ->
           OUnit.assert_bool "the read goes through globalThis"
             (is_global_this_read
                (read_global_with_import ~dynamic_import:false));
           OUnit.assert_bool "a dynamic import declares no binding"
             (is_global_read (read_global_with_import ~dynamic_import:true)) );
       ]
