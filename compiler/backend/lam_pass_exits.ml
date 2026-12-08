(***********************************************************************)
(*                                                                     *)
(*                                OCaml                                *)
(*                                                                     *)
(*            Xavier Leroy, projet Cristal, INRIA Rocquencourt         *)
(*                                                                     *)
(*  Copyright 1996 Institut National de Recherche en Informatique et   *)
(*  en Automatique.  All rights reserved.  This file is distributed    *)
(*  under the terms of the Q Public License version 1.0.               *)
(*                                                                     *)
(***********************************************************************)
(* Adapted for Javascript backend: Hongbo Zhang                        *)

(**
        [no_bounded_variables lambda]
        checks if [lambda] contains bounded variable, for
        example [Llet (str,id,arg,body) ] will fail such check.
        This is used to indicate such lambda expression if it is okay
        to inline directly since if it contains bounded variables it
        must be rebounded before inlining
*)
let rec no_list args = List.for_all no_bounded_variables args

and no_list_cases : 'a. ('a * Lambda.t * Lambda.branch_loc) list -> bool =
 fun args -> List.for_all (fun (_, l, _) -> no_bounded_variables l) args

and no_opt_branch x =
  match x with
  | None -> true
  | Some (a, _) -> no_bounded_variables a

and no_bounded_variables (l : Lambda.t) =
  match l with
  | Lvar _ -> true
  | Lconst _ -> true
  | Lassign (_id, e) -> no_bounded_variables e
  | Lapply {ap_func; ap_args; _} ->
    no_bounded_variables ap_func && no_list ap_args
  | Lglobal_module _ -> true
  | Lprim {args; primitive = _} -> no_list args
  | Lswitch (arg, sw) ->
    no_bounded_variables arg && no_list_cases sw.sw_consts
    && no_list_cases sw.sw_blocks
    && no_opt_branch sw.sw_failaction
  | Lstringswitch (arg, cases, default, _) ->
    no_bounded_variables arg && no_list_cases cases && no_opt_branch default
  | Lstaticraise (_, args) -> no_list args
  | Lifthenelse (e1, e2, e3, _) ->
    no_bounded_variables e1 && no_bounded_variables e2
    && no_bounded_variables e3
  | Lsequence (e1, e2) -> no_bounded_variables e1 && no_bounded_variables e2
  | Lbreak | Lcontinue -> true
  | Lwhile (e1, e2) -> no_bounded_variables e1 && no_bounded_variables e2
  | Lstaticcatch (e1, (_, vars), e2, _) ->
    vars = [] && no_bounded_variables e1 && no_bounded_variables e2
  | Lfunction {body; params} -> params = [] && no_bounded_variables body
  | Lfor _ -> false
  | Lfor_of _ | Lfor_await_of _ -> false
  | Ltrywith _ | Ltryfinally _ -> false
  | Llet _ -> false
  | Lletrec (decl, body) -> decl = [] && no_bounded_variables body

(*
   TODO: 
   we should have a pass called, always inlinable
   as long as its length is smaller than [exit=exit_id], for example

   {[
     switch(box_name)
       {case "":exit=178;break;
        case "b":exit=178;break;
        case "h":box_type=/* Pp_hbox */0;break;
        case "hov":box_type=/* Pp_hovbox */3;break;
        case "hv":box_type=/* Pp_hvbox */2;break;
        case "v":box_type=/* Pp_vbox */1;break;
        default:box_type=invalid_box(/* () */0);}

       switch(exit){case 178:box_type=/* Pp_box */4;break}
   ]}
*)

type subst_tbl = (Ident.t list * Lambda.t * Lambda.branch_loc) Hash_int.t

let pick_branch_loc (existing : Lambda.branch_loc) (inlined : Lambda.branch_loc)
    =
  match (existing, inlined) with
  | _, No_branch_loc -> existing
  | No_branch_loc, _ -> inlined
  | Branch_loc e, Branch_loc i ->
    let has_e_pat = Lambda.has_loc e.pat_loc in
    let has_e_body = Lambda.has_loc e.body_loc in
    if has_e_pat && has_e_body then existing
    else
      let pat_loc = if has_e_pat then e.pat_loc else i.pat_loc in
      let body_loc = if has_e_body then e.body_loc else i.body_loc in
      if pat_loc == e.pat_loc && body_loc == e.body_loc then existing
      else if pat_loc == i.pat_loc && body_loc == i.body_loc then inlined
      else Lambda.branch_loc ~pat_loc body_loc

(**
   Simplify  ``catch body with (i ...) handler''
   - if (exit i ...) does not occur in body, suppress catch
   - if (exit i ...) occurs exactly once in body,
        substitute it with handler
   - If handler is a single variable, replace (exit i ..) with it


   Note:
    In ``catch body with (i x1 .. xn) handler''
     Substituted expression is
      let y1 = x1 and ... yn = xn in
      handler[x1 <- y1 ; ... ; xn <- yn]
     For the sake of preserving the uniqueness  of bound variables.
   ASKS: This documentation seems outdated
     (No alpha conversion of ``handler'' is presently needed, since
     substitution of several ``(exit i ...)''
     occurs only when ``handler'' is a variable.)
   Note that 
           for [query] result = 2, 
           the non-inline cost is 
   {[
     var exit ;

     exit = 11;
     exit = 11;

     switch(exit){
       case exit = 11 : body ; break
     }

   ]}
           the inline cost is 

   {[
     body;
     body;
   ]}

           when [i] is negative, we can not inline in general, 
           since the outer is a traditional [try .. catch] body, 
           if it is guaranteed to be non throw, then we can inline
*)

(** TODO: better heuristics, also if we can group same exit code [j] 
       in a very early stage -- maybe we can define our enhanced [Lambda] 
       representation and counter can be more precise, for example [apply] 
       does not need patch from the compiler

       FIXME:   when inlining, need refresh local bound identifiers
       #1438 when the action containes bounded variable 
         to keep the invariant, everytime, we do an inlining,
         we need refresh, just refreshing once is not enough
    We need to decide whether inline or not based on post-simplification
       code, since when we do the substitution 
       we use the post-simplified expression, it is more consistent
       TODO: when we do the case merging on the js side, 
       the j is not very indicative                
*)

let subst_helper (subst : subst_tbl) (query : int -> int) (lam : Lambda.t) :
    Lambda.t =
  let inlined_loc = ref Lambda.no_branch_loc in
  let rec simplif_cases :
      'a.
      ('a * Lambda.t * Lambda.branch_loc) list ->
      ('a * Lambda.t * Lambda.branch_loc) list =
   fun cases ->
    match cases with
    | [] -> cases
    | (k, arm, loc) :: tl ->
      inlined_loc := Lambda.no_branch_loc;
      let arm' = simplif arm in
      let loc' = pick_branch_loc loc !inlined_loc in
      let tl' = simplif_cases tl in
      if arm' == arm && loc' == loc && tl' == tl then cases
      else (k, arm', loc') :: tl'
  and simplif_opt_branch = function
    | None -> None
    | Some (arm, loc) as opt ->
      inlined_loc := Lambda.no_branch_loc;
      let arm' = simplif arm in
      let loc' = pick_branch_loc loc !inlined_loc in
      if arm' == arm && loc' == loc then opt else Some (arm', loc')
  and simplif (lam : Lambda.t) : Lambda.t =
    match lam with
    | Lstaticcatch (l1, (i, xs), l2, handler_loc) -> (
      let i_occur = query i in
      match (i_occur, l2) with
      | 0, _ -> simplif l1
      | _, Lvar _ | _, Lconst _ (* when i >= 0  # 2316 *) ->
        inlined_loc := Lambda.no_branch_loc;
        let l2' = simplif l2 in
        let loc = pick_branch_loc handler_loc !inlined_loc in
        Hash_int.add subst i (xs, l2', loc);
        inlined_loc := Lambda.no_branch_loc;
        simplif l1 (* l1 will inline *)
      | 1, _ when i >= 0 ->
        (* Ask: Note that we have predicate i >=0 *)
        inlined_loc := Lambda.no_branch_loc;
        let l2' = simplif l2 in
        let loc = pick_branch_loc handler_loc !inlined_loc in
        Hash_int.add subst i (xs, l2', loc);
        inlined_loc := Lambda.no_branch_loc;
        simplif l1 (* l1 will inline *)
      | _ ->
        inlined_loc := Lambda.no_branch_loc;
        let l2' = simplif l2 in
        let handler_loc' = pick_branch_loc handler_loc !inlined_loc in
        (* we only inline when [l2] does not contain bound variables
           no need to refresh
        *)
        let ok_to_inline =
          i >= 0 && no_bounded_variables l2'
          &&
          let lam_size =
            Lam_analysis.size_upto ~limit:Lam_analysis.exit_inline_size l2'
          in
          (i_occur <= 2 && lam_size < Lam_analysis.exit_inline_size)
          || lam_size < 5
        in
        if ok_to_inline then (
          Hash_int.add subst i (xs, l2', handler_loc');
          inlined_loc := Lambda.no_branch_loc;
          simplif l1)
        else (
          inlined_loc := Lambda.no_branch_loc;
          let l1' = simplif l1 in
          if l1' == l1 && l2' == l2 && handler_loc' == handler_loc then lam
          else Lambda.staticcatch ~loc:handler_loc' l1' (i, xs) l2'))
    | Lstaticraise (i, []) -> (
      match Hash_int.find_opt subst i with
      | Some (_, handler, loc) ->
        inlined_loc := loc;
        handler
      | None ->
        inlined_loc := Lambda.no_branch_loc;
        lam)
    | Lstaticraise (i, ls) -> (
      let ls' = Ext_list.map_sharing ls simplif_sub in
      match Hash_int.find_opt subst i with
      | Some (xs, handler, loc) ->
        let ys = List.map Ident.rename xs in
        let env =
          List.fold_right2
            (fun x y t -> Ident.add x (Lambda.var y) t)
            xs ys Ident.empty
        in
        inlined_loc := loc;
        List.fold_right2
          (fun y l r -> Lambda.let_ Strict y l r)
          ys ls'
          (Lambda_traverse.subst_lambda env handler)
      | None ->
        inlined_loc := Lambda.no_branch_loc;
        if ls' == ls then lam else Lambda.staticraise i ls')
    | Llet (kind, id, e, body) ->
      let e' = simplif_sub e in
      inlined_loc := Lambda.no_branch_loc;
      let body' = simplif body in
      if e' == e && body' == body then lam else Lambda.let_ kind id e' body'
    | Lifthenelse (a, b, c, locs) ->
      let if_loc, then_loc, else_loc =
        match locs with
        | No_if_locs ->
          (Location.none, Lambda.no_branch_loc, Lambda.no_branch_loc)
        | If_locs {if_loc; then_loc; else_loc} -> (if_loc, then_loc, else_loc)
      in
      let a' = simplif_sub a in
      inlined_loc := Lambda.no_branch_loc;
      let b' = simplif b in
      let then_loc' = pick_branch_loc then_loc !inlined_loc in
      inlined_loc := Lambda.no_branch_loc;
      let c' = simplif c in
      let else_loc' = pick_branch_loc else_loc !inlined_loc in
      inlined_loc := Lambda.no_branch_loc;
      if
        a' == a && b' == b && c' == c && then_loc' == then_loc
        && else_loc' == else_loc
      then lam
      else
        Lambda.if_ ~loc:if_loc ~then_loc:then_loc' ~else_loc:else_loc' a' b' c'
    | Lswitch (arg, sw) ->
      let arg' = simplif_sub arg in
      let sw_consts = simplif_cases sw.sw_consts in
      let sw_blocks = simplif_cases sw.sw_blocks in
      let sw_failaction = simplif_opt_branch sw.sw_failaction in
      inlined_loc := Lambda.no_branch_loc;
      if
        arg' == arg && sw_consts == sw.sw_consts && sw_blocks == sw.sw_blocks
        && sw_failaction == sw.sw_failaction
      then lam
      else Lambda.switch arg' {sw with sw_consts; sw_blocks; sw_failaction}
    | Lstringswitch (arg, cases, default, loc) ->
      let arg' = simplif_sub arg in
      let cases' = simplif_cases cases in
      let default' = simplif_opt_branch default in
      inlined_loc := Lambda.no_branch_loc;
      if arg' == arg && cases' == cases && default' == default then lam
      else Lambda.stringswitch ~loc arg' cases' default'
    | _ ->
      let res = Lambda_traverse.shallow_map_sharing simplif_sub lam in
      inlined_loc := Lambda.no_branch_loc;
      res
  and simplif_sub (lam : Lambda.t) : Lambda.t =
    let res = simplif lam in
    inlined_loc := Lambda.no_branch_loc;
    res
  in
  simplif lam

let simplify_exits (lam : Lambda.t) =
  match Lam_exit_count.count_helper lam with
  | None -> lam
  | Some exits ->
    subst_helper (Hash_int.create 17) (Lam_exit_count.count_exit exits) lam

(* Compile-time beta-reduction of functions immediately applied:
      Lapply(Lfunction(Curried, params, body), args, loc) ->
        let paramN = argN in ... let param1 = arg1 in body
      Lapply(Lfunction(Tupled, params, body), [Lprim(Pmakeblock(args))], loc) ->
        let paramN = argN in ... let param1 = arg1 in body
   Assumes |args| = |params|.
*)
