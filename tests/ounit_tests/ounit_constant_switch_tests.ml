let ( >:: ), ( >::: ) = OUnit.(( >:: ), ( >::: ))

module E = Js_exp_make
module S = Js_stmt_make

let result = Ident.create "result"

let clause ?(should_break = true) body : J.case_clause =
  {switch_body = body; should_break; comment = None; source_loc = None}

(* A case with the same action as the case after it, as [Lam_compile] groups
   them: an empty body that falls through. *)
let shared = clause ~should_break:false []

let assign s = clause [S.assign result (E.str s)]

let default = [S.assign result (E.str "other")]

(* The string a block assigns to [result], when that is all it does. *)
let assigned (s : J.statement) =
  match s.statement_desc with
  | Block [{statement_desc = Exp {expression_desc = Bin (Eq, _, value)}}]
  | Exp {expression_desc = Bin (Eq, _, value)}
  | Variable {value = Some value} -> (
    match value.expression_desc with
    | Str txt -> txt
    | _ -> OUnit.assert_failure "assigns something other than a string")
  | _ -> OUnit.assert_failure "does more than assign the result"

(* [switch (n) { case 1: case 2: case 3: result = "1-3"; break; case 4:
   result = "4"; break; default: result = "other" }] *)
let int_switch ?declaration n =
  S.int_switch ?declaration ~default (E.small_int n)
    [(1, shared); (2, shared); (3, assign "1-3"); (4, assign "4")]

let string_switch s =
  S.string_switch ~default (E.str s)
    [
      (Literal (String "a"), shared);
      (Literal (String "b"), assign "a-b");
      (Literal (String "c"), assign "c");
    ]

let suites =
  __FILE__
  >::: [
         ( "a switch on a constant runs the body its case falls through to"
         >:: fun _ ->
           OUnit.assert_equal "1-3" (assigned (int_switch 1));
           OUnit.assert_equal "1-3" (assigned (int_switch 2));
           OUnit.assert_equal "1-3" (assigned (int_switch 3));
           OUnit.assert_equal "4" (assigned (int_switch 4));
           OUnit.assert_equal "other" (assigned (int_switch 5)) );
         ( "a declared result is defined by the body the case falls through to"
         >:: fun _ ->
           OUnit.assert_equal "1-3"
             (assigned (int_switch ~declaration:(Lambda.Strict, result) 2)) );
         ( "a string switch on a constant falls through the same way"
         >:: fun _ ->
           OUnit.assert_equal "a-b" (assigned (string_switch "a"));
           OUnit.assert_equal "c" (assigned (string_switch "c"));
           OUnit.assert_equal "other" (assigned (string_switch "z")) );
       ]
