open OUnit

let loc = Location.none

let make_loc line col_start col_end =
  let pos c =
    {Lexing.pos_fname = "Test.res"; pos_lnum = line; pos_bol = 0; pos_cnum = c}
  in
  {Location.loc_start = pos col_start; loc_end = pos col_end; loc_ghost = false}

let debugger = Lambda.prim ~primitive:Pdebugger ~args:[] loc

let suites =
  __FILE__
  >::: [
         ( "shares an unresolved raise with unchanged arguments" >:: fun _ ->
           let lam = Lambda.staticraise 1 [Lambda.const (Lambda.const_int 1)] in
           assert_bool "the raise is physically unchanged"
             (Lam_pass_exits.simplify_exits lam == lam) );
         (* A negative exit is never inlined into its raise, and a handler that
            is neither a variable nor a constant is not substituted, so this
            catch survives the pass and must survive it unrebuilt. *)
         ( "shares a retained catch" >:: fun _ ->
           let lam =
             Lambda.staticcatch
               (Lambda.staticraise (-1) [])
               (-1, [])
               (Lambda.seq debugger Lambda.lambda_unit)
           in
           assert_bool "the catch is physically unchanged"
             (Lam_pass_exits.simplify_exits lam == lam) );
         ( "removes a catch whose exit is unused" >:: fun _ ->
           let body = Lambda.const (Lambda.const_int 1) in
           let lam = Lambda.staticcatch body (1, []) debugger in
           assert_bool "the unused handler is removed"
             (Lam_pass_exits.simplify_exits lam == body) );
         ( "propagates handler branch_loc when inlining staticcatch into if"
         >:: fun _ ->
           let if_loc = make_loc 1 0 20 in
           let then_loc =
             Lambda.branch_loc ~pat_loc:(make_loc 2 2 6) (make_loc 2 10 15)
           in
           let handler_loc =
             Lambda.branch_loc ~pat_loc:(make_loc 3 2 6) (make_loc 3 10 15)
           in
           let x = Ident.create "x" in
           let lam =
             Lambda.staticcatch ~loc:handler_loc
               (Lambda.if_ ~loc:if_loc ~then_loc (Lambda.var x)
                  (Lambda.const (Lambda.const_int 1))
                  (Lambda.staticraise 7 []))
               (7, [])
               (Lambda.const (Lambda.const_int 2))
           in
           match Lam_pass_exits.simplify_exits lam with
           | Lifthenelse (_, _, _, If_locs locs) ->
             assert_equal locs.if_loc if_loc;
             assert_equal locs.then_loc then_loc;
             assert_equal locs.else_loc handler_loc
           | _ -> assert_failure "expected Lifthenelse with If_locs" );
         ( "propagates handler branch_loc when inlining staticcatch into switch"
         >:: fun _ ->
           let sw_loc = make_loc 10 0 30 in
           let arm0_loc =
             Lambda.branch_loc ~pat_loc:(make_loc 11 2 5) (make_loc 11 9 12)
           in
           let handler_loc =
             Lambda.branch_loc ~pat_loc:(make_loc 12 2 5) (make_loc 12 9 14)
           in
           let x = Ident.create "x" in
           let lam =
             Lambda.staticcatch ~loc:handler_loc
               (Lambda.switch (Lambda.var x)
                  {
                    sw_consts_full = false;
                    sw_consts =
                      [
                        ( Switch_int 0,
                          Lambda.const (Lambda.const_int 0),
                          arm0_loc );
                        ( Switch_int 1,
                          Lambda.staticraise 9 [],
                          Lambda.no_branch_loc );
                      ];
                    sw_blocks_full = true;
                    sw_blocks = [];
                    sw_failaction =
                      Some (Lambda.staticraise 9 [], Lambda.no_branch_loc);
                    sw_dispatch = Switch_direct;
                    sw_loc;
                  })
               (9, [])
               (Lambda.const (Lambda.const_int 99))
           in
           match Lam_pass_exits.simplify_exits lam with
           | Lswitch (_, sw) -> (
             assert_equal sw.sw_loc sw_loc;
             (match sw.sw_consts with
             | [(_, _, loc0); (_, _, loc1)] ->
               assert_equal loc0 arm0_loc;
               assert_equal loc1 handler_loc
             | _ -> assert_failure "expected 2 const cases");
             match sw.sw_failaction with
             | Some (_, fail_loc) -> assert_equal fail_loc handler_loc
             | None -> assert_failure "expected failaction")
           | _ -> assert_failure "expected Lswitch" );
         ( "merges sub-pattern pat_loc with inlined handler body_loc"
         >:: fun _ ->
           let sw_loc = make_loc 20 0 30 in
           let sub_pat_loc = make_loc 21 4 10 in
           let combined_pat_loc = make_loc 21 4 22 in
           let handler_body_loc = make_loc 22 14 20 in
           let branch_pat_only =
             Lambda.branch_loc ~pat_loc:sub_pat_loc Location.none
           in
           let handler_loc =
             Lambda.branch_loc ~pat_loc:combined_pat_loc handler_body_loc
           in
           let x = Ident.create "x" in
           let lam =
             Lambda.staticcatch ~loc:handler_loc
               (Lambda.switch (Lambda.var x)
                  {
                    sw_consts_full = false;
                    sw_consts =
                      [
                        (Switch_int 0, Lambda.staticraise 11 [], branch_pat_only);
                      ];
                    sw_blocks_full = true;
                    sw_blocks = [];
                    sw_failaction = None;
                    sw_dispatch = Switch_direct;
                    sw_loc;
                  })
               (11, [])
               (Lambda.const (Lambda.const_int 1))
           in
           match Lam_pass_exits.simplify_exits lam with
           | Lswitch (_, {sw_consts = [(_, _, merged_loc)]}) ->
             assert_equal merged_loc
               (Lambda.branch_loc ~pat_loc:sub_pat_loc handler_body_loc)
           | _ -> assert_failure "expected Lswitch with merged branch_loc" );
       ]
