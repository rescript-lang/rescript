open OUnit

let loc = Location.none
let x = Ident.create "x"
let y = Ident.create "y"
let debugger = Lambda.prim ~primitive:Pdebugger ~args:[] loc
let var = Lambda.var x

(* One node per constructor that has children. A leaf shares trivially, so it
   would pass either check below without exercising anything. *)
let nodes : (string * Lambda.t) list =
  [
    ("apply", Lambda.apply var [var] loc);
    ( "function",
      Lambda.function_ ~loc ~attr:Lambda.default_function_attribute ~params:[x]
        ~body:debugger );
    ("let", Lambda.let_ Strict y debugger var);
    ("letrec", Lambda.letrec [(y, debugger)] var);
    ("prim", Lambda.prim ~primitive:Pdebugger ~args:[var] loc);
    ( "switch",
      Lambda.switch var
        {
          sw_consts_full = false;
          sw_consts = [(Switch_int 0, debugger, Lambda.no_branch_loc)];
          sw_blocks_full = false;
          sw_blocks = [];
          sw_failaction = Some (debugger, Lambda.no_branch_loc);
          sw_dispatch = Switch_direct;
          sw_loc = loc;
        } );
    ( "stringswitch",
      Lambda.stringswitch var
        [("a", debugger, Lambda.no_branch_loc)]
        (Some (debugger, Lambda.no_branch_loc)) );
    ("staticraise", Lambda.staticraise 1 [var]);
    ( "staticcatch",
      Lambda.staticcatch (Lambda.staticraise 1 []) (1, []) debugger );
    ("trywith", Lambda.try_ debugger y var);
    ("ifthenelse", Lambda.if_ var debugger debugger);
    ("sequence", Lambda.seq debugger var);
    ("while", Lambda.while_ var debugger);
    ("for", Lambda.for_ y var var Upto debugger);
    ("for_of", Lambda.for_of y var debugger);
    ("for_await_of", Lambda.for_await_of y var debugger);
    ("assign", Lambda.assign x debugger);
  ]

(* Every optimization pass routes its "nothing to do here" case through
   [shallow_map_sharing], so an arm of it that stops sharing silently costs the
   property in all of them. That is invisible to generated output: breaking the
   [Lapply] and [Lswitch] arms leaves every fixture in the repository byte for
   byte identical. Add a node above when adding a Lambda constructor. *)
let rec has_location (lam : Lambda.t) =
  let has_branch_loc = function
    | Lambda.No_branch_loc -> false
    | Branch_loc {pat_loc; body_loc} ->
      pat_loc <> Location.none || body_loc <> Location.none
  in
  (match lam with
    | Lapply {ap_loc = loc} | Lfunction {loc} | Lprim {loc} ->
      loc <> Location.none
    | Lifthenelse (_, _, _, No_if_locs) -> false
    | Lifthenelse (_, _, _, If_locs {if_loc; then_loc; else_loc}) ->
      if_loc <> Location.none || has_branch_loc then_loc
      || has_branch_loc else_loc
    | Lswitch (_, {sw_consts; sw_blocks; sw_failaction; sw_loc}) -> (
      sw_loc <> Location.none
      || List.exists (fun (_, _, loc) -> has_branch_loc loc) sw_consts
      || List.exists (fun (_, _, loc) -> has_branch_loc loc) sw_blocks
      ||
      match sw_failaction with
      | Some (_, loc) -> has_branch_loc loc
      | None -> false)
    | Lstringswitch (_, cases, default, loc) -> (
      loc <> Location.none
      || List.exists (fun (_, _, loc) -> has_branch_loc loc) cases
      ||
      match default with
      | Some (_, loc) -> has_branch_loc loc
      | None -> false)
    | Lstaticcatch (_, _, _, loc) -> has_branch_loc loc
    | _ -> false)
  || Lambda_traverse.shallow_exists has_location lam

let suites =
  __FILE__
  >::: [
         ( "drop_locations leaves no location" >:: fun _ ->
           (* Each node that holds a location, nested under nodes that don't,
              so the walk has to go through both kinds. *)
           let source = Location.in_file "/project/src/A.res" in
           let branch = Lambda.branch_loc ~pat_loc:source source in
           let call =
             Lambda.apply (Lambda.var y)
               [Lambda.prim ~primitive:Pdebugger ~args:[] source]
               source
           in
           let sw =
             Lambda.switch var
               {
                 sw_consts_full = false;
                 sw_consts = [(Switch_int 0, call, branch)];
                 sw_blocks_full = false;
                 sw_blocks = [];
                 sw_failaction = Some (var, branch);
                 sw_dispatch = Switch_direct;
                 sw_loc = source;
               }
           in
           let ssw =
             Lambda.stringswitch ~loc:source var
               [("a", sw, branch)]
               (Some (call, branch))
           in
           let catch =
             Lambda.staticcatch ~loc:branch (Lambda.staticraise 1 []) (1, [])
               ssw
           in
           let term =
             Lambda.function_ ~loc:source
               ~attr:Lambda.default_function_attribute ~params:[x]
               ~body:
                 (Lambda.if_ ~loc:source ~then_loc:branch ~else_loc:branch var
                    catch (Lambda.seq debugger call))
           in
           assert_bool "the fixture has locations" (has_location term);
           assert_bool "every location is dropped"
             (not (has_location (Lambda_traverse.drop_locations term))) );
         ( "drop_locations hands back a term without locations" >:: fun _ ->
           let term = Lambda.if_ var (Lambda.var y) var in
           assert_bool "an unchanged term is not rebuilt"
             (Lambda_traverse.drop_locations term == term) );
         ( "an unchanged child is not rebuilt" >:: fun _ ->
           List.iter
             (fun (name, node) ->
               assert_bool
                 (name ^ " should be handed back when nothing changed")
                 (Lambda_traverse.shallow_map_sharing (fun lam -> lam) node
                 == node))
             nodes );
         ( "a changed child is rebuilt" >:: fun _ ->
           (* Without this, a node whose children were never visited would pass
              the check above by doing nothing at all. *)
           List.iter
             (fun (name, node) ->
               assert_bool
                 (name ^ " should be rebuilt when a child changed")
                 (Lambda_traverse.shallow_map_sharing
                    (fun _ -> Lambda.const Lambda.const_unit)
                    node
                 != node))
             nodes );
         ( "branch locations do not affect make_key or eq_approx" >:: fun _ ->
           let mk_loc line =
             let pos c =
               {
                 Lexing.pos_fname = "Loc.res";
                 pos_lnum = line;
                 pos_bol = 0;
                 pos_cnum = c;
               }
             in
             {Location.loc_start = pos 0; loc_end = pos 10; loc_ghost = false}
           in
           let bl1 = Lambda.branch_loc ~pat_loc:(mk_loc 1) (mk_loc 2) in
           let bl2 = Lambda.branch_loc ~pat_loc:(mk_loc 10) (mk_loc 20) in
           let pairs =
             [
               ( "ifthenelse",
                 true,
                 Lambda.if_ ~loc:(mk_loc 1) ~then_loc:bl1 ~else_loc:bl2 var
                   debugger var,
                 Lambda.if_ var debugger var );
               ( "switch",
                 false,
                 Lambda.switch var
                   {
                     sw_consts_full = false;
                     sw_consts = [(Switch_int 0, debugger, bl1)];
                     sw_blocks_full = false;
                     sw_blocks = [];
                     sw_failaction = Some (var, bl2);
                     sw_dispatch = Switch_direct;
                     sw_loc = mk_loc 3;
                   },
                 Lambda.switch var
                   {
                     sw_consts_full = false;
                     sw_consts =
                       [(Switch_int 0, debugger, Lambda.no_branch_loc)];
                     sw_blocks_full = false;
                     sw_blocks = [];
                     sw_failaction = Some (var, Lambda.no_branch_loc);
                     sw_dispatch = Switch_direct;
                     sw_loc = Location.none;
                   } );
               ( "stringswitch",
                 true,
                 Lambda.stringswitch ~loc:(mk_loc 4) var
                   [("a", debugger, bl1)]
                   (Some (var, bl2)),
                 Lambda.stringswitch var
                   [("a", debugger, Lambda.no_branch_loc)]
                   (Some (var, Lambda.no_branch_loc)) );
               ( "staticcatch",
                 false,
                 Lambda.staticcatch ~loc:bl1 (Lambda.staticraise 1 []) (1, [])
                   debugger,
                 Lambda.staticcatch (Lambda.staticraise 1 []) (1, []) debugger
               );
             ]
           in
           List.iter
             (fun (name, check_eq_approx, a, b) ->
               assert_equal
                 ~msg:(name ^ " make_key should ignore locations")
                 (Lambda_traverse.make_key a)
                 (Lambda_traverse.make_key b);
               assert_equal
                 ~msg:(name ^ " drop_locations should drop branch locations")
                 (Lambda_traverse.drop_locations a)
                 b;
               assert_bool
                 (name ^ " drop_locations should share clean terms")
                 (Lambda_traverse.drop_locations b == b);
               if check_eq_approx then
                 assert_bool
                   (name ^ " eq_approx should ignore locations")
                   (Lambda.eq_approx a b))
             pairs );
       ]
