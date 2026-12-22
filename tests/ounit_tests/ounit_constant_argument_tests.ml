let ( >:: ), ( >::: ) = OUnit.(( >:: ), ( >::: ))

let loc = Location.none

let meta () =
  Lam_stats.make ~export_idents:[] ~export_ident_sets:Set_ident.empty

(* A tuple constant: it compiles to an array literal, a new object *)
let block = Lambda.Const_block (Blk_tuple, [Const_int 1l; Const_int 2l])

(* [Some(None)]: it compiles to a [Primitive_option.some] call *)
let nested_none = Lambda.Const_some (Const_js_undefined {is_unit = false})

(* [b === b] *)
let same b =
  Lambda.prim ~primitive:(Pjscomp Ceq) ~args:[Lambda.var b; Lambda.var b] loc

let rec count_constants (lam : Lambda.t) =
  match lam with
  | Lconst _ -> 1
  | _ ->
    let count = ref 0 in
    ignore
      (Lambda_traverse.shallow_exists
         (fun child ->
           count := !count + count_constants child;
           false)
         lam);
    !count

(* [switch v { | 1 => 1 }], with [fail] as the default action *)
let switch_on v ~fail =
  Lambda.switch (Lambda.var v)
    {
      sw_consts_full = false;
      sw_consts =
        [(Switch_int 1, Lambda.const (Const_int 1l), Lambda.no_branch_loc)];
      sw_blocks_full = false;
      sw_blocks = [];
      sw_failaction = Option.map (fun lam -> (lam, Lambda.no_branch_loc)) fail;
      sw_dispatch = Switch_direct;
      sw_loc = loc;
    }

(* [let v = <block> in switch v { ... }], after the alias pass *)
let simplify_switch_on_block ~fail =
  let v = Ident.create "v" in
  let lam = Lambda.let_ Strict v (Lambda.const block) (switch_on v ~fail) in
  let meta = meta () in
  ignore (Lam_pass_collect.collect_info meta lam : bool);
  Lam_pass_remove_alias.simplify_alias meta lam

let suites =
  __FILE__
  >::: [
         ( "an argument with an identity is bound once, not copied" >:: fun _ ->
           let b = Ident.create "b" in
           let lam =
             Lam_beta_reduce.propagate_beta_reduce ~result_not_nested:false
               (meta ()) [b] (same b)
               [Lambda.const block]
           in
           OUnit.assert_equal ~printer:string_of_int 1 (count_constants lam);
           match lam with
           | Llet (_, id, Lconst _, Lprim {args = [Lvar x; Lvar y]}) ->
             OUnit.assert_bool "both uses read the binding"
               (Ident.same id x && Ident.same id y)
           | _ -> OUnit.assert_failure "expected a let around the comparison" );
         ( "a nested none argument is repeated" >:: fun _ ->
           let b = Ident.create "b" in
           let lam =
             Lam_beta_reduce.propagate_beta_reduce ~result_not_nested:false
               (meta ()) [b] (same b)
               [Lambda.const nested_none]
           in
           match lam with
           | Lprim {args = [Lconst _; Lconst _]} -> ()
           | _ -> OUnit.assert_failure "expected the constant at both uses" );
         ( "a switch on a variable bound to a constant takes its case"
         >:: fun _ ->
           match
             simplify_switch_on_block ~fail:(Some (Lambda.const (Const_int 0l)))
           with
           | Llet (_, _, _, Lconst (Const_int 0l)) -> ()
           | _ -> OUnit.assert_failure "expected the failure action" );
         ( "a switch that takes no case keeps the variable" >:: fun _ ->
           match simplify_switch_on_block ~fail:None with
           | Llet (_, id, _, Lswitch (Lvar x, _)) ->
             OUnit.assert_bool "the switch reads the binding" (Ident.same id x)
           | _ -> OUnit.assert_failure "expected the switch on the variable" );
       ]
