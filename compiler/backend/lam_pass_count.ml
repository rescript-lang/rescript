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
(* Adapted for Javascript backend : Hongbo Zhang,  *)

type read = Pending | Before_effects | After_effects

type used_info = {
  mutable times: int;
  mutable captured: bool;
  mutable read: read;
}

type occ_tbl = used_info Hash_ident.t

let dummy_info () = {times = 0; captured = false; read = Pending}

(* Count backwards, so that we know whether a binding is live before
   counting its right-hand side. A single use can move a read of the store
   to that use only if we reach its binding before crossing an effect.
   Each local use goes on a pending list at most once. A branch transfers
   its pending uses to the join in constant time, without walking them. *)
type path = {pending: used_info Queue.t; mutable effects: bool}

let path () = {pending = Queue.create (); effects = false}

let cross_effect path =
  path.effects <- true;
  Queue.iter
    (fun r -> if r.read = Pending then r.read <- After_effects)
    path.pending;
  Queue.clear path.pending

let collect_occurs lam : occ_tbl =
  let occ = Hash_ident.create 16 in
  let use path bv id times captured read =
    if times > 0 then
      match Map_ident.find_opt id bv with
      | Some r ->
        if r.times = 0 then
          if read = After_effects then r.read <- After_effects
          else Queue.add r path.pending;
        r.times <- r.times + times;
        if captured then r.captured <- true
      | None -> (
        (* A function or loop cleared [bv]. Its uses of outer bindings are
           captured; their evaluation cannot be moved under it. *)
        match Hash_ident.find_opt occ id with
        | Some r ->
          r.times <- r.times + times;
          r.captured <- true
        | None -> ())
  in
  let rec count path bv (lam : Lambda.t) =
    match lam with
    | Lvar v -> use path bv v 1 false Pending
    | Lconst _ | Lglobal_module _ -> ()
    | Llet (kind, v, rhs, body) -> (
      let r = dummy_info () in
      Hash_ident.add occ v r;
      count path (Map_ident.add v r bv) body;
      if r.read = Pending then r.read <- Before_effects;
      match (kind, rhs) with
      | (Strict | Alias | StrictOpt), Lvar w ->
        (* [v] will be replaced by [w]. Inherit the position of the real
           use as well as its count, not the position of the alias. *)
        use path bv w r.times r.captured r.read
      | (Strict | Variable), _ -> count path bv rhs
      | (Alias | StrictOpt), _ -> if r.times > 0 then count path bv rhs)
    | Lsequence (a, b) | Lstaticcatch (a, _, b, _) | Ltryfinally (a, b) ->
      count path bv b;
      count path bv a
    | Ltrywith (body, _, handler) ->
      count path bv handler;
      cross_effect path;
      count path bv body
    | Lfunction {body} -> count_local body
    | Lwhile (cond, body) ->
      cross_effect path;
      count_local body;
      count_local cond
    | Lfor (_, lo, hi, _, body) ->
      cross_effect path;
      count_local body;
      count path bv hi;
      count path bv lo
    | Lfor_of (_, source, body) | Lfor_await_of (_, source, body) ->
      cross_effect path;
      count_local body;
      count path bv source
    | Lassign (_, arg) ->
      cross_effect path;
      count path bv arg
    | Lbreak | Lcontinue -> cross_effect path
    | Lprim {primitive; args} -> (
      if Lam_analysis.prim_barrier primitive args then cross_effect path;
      (* Reading an external method or function can itself invoke a getter.
         In JS that read precedes the arguments, but follows the receiver. *)
      match (Lam_analysis.callee_read primitive, args) with
      | Some (0, Effects), _ ->
        Ext_list.rev_iter args (count path bv);
        cross_effect path
      | Some (1, Effects), receiver :: rest ->
        Ext_list.rev_iter rest (count path bv);
        cross_effect path;
        count path bv receiver
      | _ -> Ext_list.rev_iter args (count path bv))
    | Lletrec (bindings, body) ->
      count path bv body;
      Ext_list.rev_iter bindings (fun (_, rhs) -> count path bv rhs)
    | Lapply
        {ap_func = Lfunction ({params; body} as lfunction); ap_args = args; _}
      when List.compare_lengths params args = 0
           && Lambda.lfunction_can_be_inlined lfunction ->
      count path bv (Lam_beta_reduce.no_names_beta_reduce params body args)
    | Lapply {ap_func; ap_args} ->
      cross_effect path;
      Ext_list.rev_iter ap_args (count path bv);
      count path bv ap_func
    | Lstaticraise (_, args) -> Ext_list.rev_iter args (count path bv)
    | Lifthenelse (cond, yes, no, _) ->
      branches path bv cond (fun arm ->
          arm yes;
          arm no)
    | Lswitch (arg, sw) ->
      branches path bv arg (fun arm ->
          List.iter (fun (_, body, _) -> arm body) sw.sw_consts;
          List.iter (fun (_, body, _) -> arm body) sw.sw_blocks;
          Option.iter
            (fun (body, _) ->
              (* A default shared by the constants and blocks is emitted twice. *)
              arm body;
              if (not sw.sw_consts_full) && not sw.sw_blocks_full then arm body)
            sw.sw_failaction)
    | Lstringswitch (arg, cases, default, _) ->
      branches path bv arg (fun arm ->
          List.iter (fun (_, body, _) -> arm body) cases;
          Option.iter (fun (body, _) -> arm body) default)
  and count_local body = count (path ()) Map_ident.empty body
  and branches suffix bv arg iter =
    (* An effect in one arm precedes the continuation, not the other arms. *)
    let arms = Queue.create () and branch = path () in
    iter (fun body ->
        count branch bv body;
        Queue.transfer branch.pending arms);
    if branch.effects then cross_effect suffix;
    Queue.transfer arms suffix.pending;
    count suffix bv arg
  in
  count_local lam;
  occ
