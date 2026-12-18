open OUnit
open Lambda

let loc = Location.none
let cell = var (Ident.create "cell")
let key = var (Ident.create "key")
let zero = const (const_int 0)
let op primitive args = prim ~primitive ~args loc
let read = op (Pfield (0, Fld_record {name = "n"})) [cell]
let set value = op (Psetfield (0, Fld_record_set "n")) [cell; value]
let write = set zero
let x = Ident.create "snapshot"
let bind body = let_ Alias x read body

let fn params body =
  function_ ~loc ~attr:default_function_attribute ~params ~body

let js_call kind args =
  let ffi : External_ffi_types.external_decl =
    {
      kind;
      module_ = None;
      scopes = [];
      variadic = false;
      effective_arity = List.length args;
    }
  in
  let arg_types = List.map (fun _ -> External_arg_spec.dummy) args in
  op (Pjs_call {prim_name = "f"; arg_types; ffi}) args

(* Only constants can miss, so the default is emitted exactly once. *)
let switch arg arm default =
  Lambda.switch arg
    {
      sw_consts_full = false;
      sw_consts = [(Switch_int 1, arm, no_branch_loc)];
      sw_blocks_full = true;
      sw_blocks = [];
      sw_failaction = Some (default, no_branch_loc);
      sw_dispatch = Switch_direct;
      sw_loc = loc;
    }

let check input expected =
  assert_equal ~printer:Printlambda.lambda_to_string expected
    (Lam_pass_lets_dce.simplify_lets input)

let keep body = check (bind body) (bind body)
let inline use = check (bind (use (var x))) (use read)

let suites =
  __FILE__
  >::: [
         ( "a variable alias chain inherits the final use after a write"
         >:: fun _ ->
           let a = Ident.create "a" and b = Ident.create "b" in
           let aliases =
             let_ Alias a (var x) (let_ Alias b (var a) (seq write (var b)))
           in
           check (bind aliases) (bind (seq write (var x))) );
         ( "substitution exposes a read inside a pure wrapper" >:: fun _ ->
           let y = Ident.create "y" in
           let wrap value = op Pnegint [value] in
           let body = seq write (var y) in
           check
             (bind (let_ Alias y (wrap (var x)) body))
             (let_ Alias y (wrap read) body) );
         ( "a stable expression can still cross a write" >:: fun _ ->
           let stable = op Pnegint [key] in
           check (let_ Alias x stable (seq write (var x))) (seq write stable) );
         ( "count uses after an immediate application swaps arguments"
         >:: fun _ ->
           let a = Ident.create "a" and b = Ident.create "b" in
           let sub left right = op Psubint [left; right] in
           let swap = fn [a; b] (sub (var b) (var a)) in
           let arg = seq write zero in
           check (bind (apply swap [var x; arg] loc)) (bind (sub arg (var x)))
         );
         ( "an external lookup precedes its arguments" >:: fun _ ->
           keep (js_call (Decl_val {name = "f"}) [var x]) );
         ( "a method lookup follows its receiver but precedes its arguments"
         >:: fun _ ->
           let send receiver arg =
             js_call (Decl_send {name = "f"}) [receiver; arg]
           in
           inline (fun value -> send value zero);
           keep (send cell (var x)) );
         ( "a record copy can run getters before the read" >:: fun _ ->
           keep (seq (op Pduprecord [cell]) (var x));
           keep (seq (op (Precord_rest ["other"]) [cell]) (var x)) );
         ( "a dead closure does not capture the read" >:: fun _ ->
           let dead = Ident.create "dead" in
           check (bind (let_ StrictOpt dead (fn [] (var x)) (var x))) read );
         ( "a dead variable alias inside a live closure does not capture"
         >:: fun _ ->
           let dead = Ident.create "dead" in
           let pair a b = op (Pmakeblock Blk_tuple) [a; b] in
           check
             (bind (pair (fn [] (let_ Alias dead (var x) zero)) (var x)))
             (pair (fn [] zero) read) );
         ( "only retained right-hand sides count as effects" >:: fun _ ->
           let dead = Ident.create "dead" in
           let term kind = bind (let_ kind dead write (var x)) in
           check (term StrictOpt) read;
           check (term Alias) read;
           check (term Strict) (bind (seq write (var x))) );
         ( "an effect in a sibling switch arm does not precede a read"
         >:: fun _ ->
           let other = seq write zero in
           inline (fun value -> switch key value other);
           inline (fun value -> switch key other value) );
         ( "an effect in one arm precedes the switch continuation" >:: fun _ ->
           keep (seq (switch key write lambda_unit) (var x)) );
         ( "a write in the scrutinee precedes the selected arm" >:: fun _ ->
           keep (switch (seq write key) (var x) zero) );
         ( "a read cannot move into a closure or loop" >:: fun _ ->
           keep (fn [] (var x));
           keep (while_ (var (Ident.create "running")) (set (var x))) );
         ( "a read in an exception handler stays outside the try" >:: fun _ ->
           keep (try_ read (Ident.create "exn") (var x)) );
       ]
