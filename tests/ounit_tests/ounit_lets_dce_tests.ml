open OUnit
open Lambda

(* An immediately applied function in source is normally inlined before
   simplify_lets. Here beta reduction puts the write before the use of x,
   so the field must stay bound outside the call. *)
let reordered_arguments _ =
  let loc = Location.none in
  let op primitive args = prim ~primitive ~args loc in
  let cell = var (Ident.create "cell") in
  let read = op (Pfield (0, Fld_record {name = "n"})) [cell] in
  let zero = const (const_int 0) in
  let write = op (Psetfield (0, Fld_record_set "n")) [cell; zero] in
  let x = Ident.create "x" in
  let bind body = let_ Alias x read body in
  let a = Ident.create "a" and b = Ident.create "b" in
  let swap =
    function_ ~loc ~attr:default_function_attribute ~params:[a; b]
      ~body:(op Psubint [var b; var a])
  in
  let arg = seq write zero in
  let input = bind (apply swap [var x; arg] loc) in
  assert_equal ~printer:Printlambda.lambda_to_string
    (bind (op Psubint [arg; var x]))
    (Lam_pass_lets_dce.simplify_lets input)

let suites =
  __FILE__
  >::: [
         "count uses after beta reduction reorders arguments"
         >:: reordered_arguments;
       ]
