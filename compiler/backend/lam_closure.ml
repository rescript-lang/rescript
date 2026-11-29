(* Copyright (C) 2017 - Hongbo Zhang, Authors of ReScript
 * 
 * This program is free software: you can redistribute it and/or modify
 * it under the terms of the GNU Lesser General Public License as published by
 * the Free Software Foundation, either version 3 of the License, or
 * (at your option) any later version.
 *
 * In addition to the permissions granted to you by the LGPL, you may combine
 * or link a "work that uses the Library" with a publicly distributed version
 * of this file to produce a combined library or application, then distribute
 * that combined work under the terms of your choosing, with no requirement
 * to comply with the obligations normally placed on you by section 4 of the
 * LGPL version 3 (or the corresponding section of a later version of the LGPL
 * should you choose to use a later version).
 *
 * This program is distributed in the hope that it will be useful,
 * but WITHOUT ANY WARRANTY; without even the implied warranty of
 * MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
 * GNU Lesser General Public License for more details.
 * 
 * You should have received a copy of the GNU Lesser General Public License
 * along with this program; if not, write to the Free Software
 * Foundation, Inc., 59 Temple Place - Suite 330, Boston, MA 02111-1307, USA. *)

type position = Lam_var_stats.position

type stats = Lam_var_stats.stats

let adjust (fv : stats Map_ident.t) (pos : position) (v : Ident.t) :
    stats Map_ident.t =
  Map_ident.update v
    (fun v ->
      let stat =
        match v with
        | None -> Lam_var_stats.fresh_stats
        | Some v -> v
      in
      Some (Lam_var_stats.update stat pos))
    fv

let param_map_of_list lst : stats Map_ident.t =
  List.fold_left
    (fun acc l -> Map_ident.add l Lam_var_stats.fresh_stats acc)
    Map_ident.empty lst

(** Sanity check, remove all varaibles in [local_set] in the last pass *)
let sink_pos = Lam_var_stats.sink

(**
   [param_stats = free_variables exports param_stats lam] 
   This function tries to do more than detect free variable of [lam],  
   given [param_stats] it tries to return a new stats with updated usage of 
   recorded params and unbound parameters

   An enriched version of [free_varaibles] in {!Lam_free_variables}
*)
let free_variables (export_idents : Set_ident.t) (params : stats Map_ident.t)
    (lam : Lambda.t) : stats Map_ident.t =
  let fv = ref params in
  let local_set = ref export_idents in
  let local_add k = local_set := Set_ident.add k !local_set in
  let local_add_list ks =
    local_set := List.fold_left (fun acc k -> Set_ident.add k acc) !local_set ks
    (* base don the envrionmet, recoring the use cases of arguments
     relies on [identifier] uniquely bound *)
  in
  let used (cur_pos : position) (v : Ident.t) =
    if not (Set_ident.mem v !local_set) then fv := adjust !fv cur_pos v
  in

  let rec iter_cases :
      'a. position -> ('a * Lambda.t * Lambda.branch_loc) list -> unit =
   fun top cases ->
    match cases with
    | [] -> ()
    | (_, case, _) :: tl ->
      iter top case;
      iter_cases top tl
  and iter (top : position) (lam : Lambda.t) =
    match lam with
    | Lvar v -> used top v
    | Lconst _ -> ()
    | Lapply {ap_func; ap_args; _} ->
      iter top ap_func;
      let top = Lam_var_stats.new_position_after_lam ap_func top in
      List.iter (fun lam -> iter top lam) ap_args
    | Lprim {args; _} ->
      (* Check: can top be propoaged for all primitives *)
      List.iter (iter top) args
    | Lglobal_module _ -> ()
    | Lfunction {params; body} ->
      local_add_list params;
      iter sink_pos body (* Do we need continue *)
    | Llet (_, id, arg, body) ->
      iter top arg;
      local_add id;
      iter sink_pos body
    | Lletrec (decl, body) ->
      local_set :=
        List.fold_left (fun acc (id, _) -> Set_ident.add id acc) !local_set decl;
      List.iter (fun (_, exp) -> iter sink_pos exp) decl;
      iter sink_pos body
    | Lswitch
        ( arg,
          {sw_consts; sw_blocks; sw_failaction; sw_consts_full; sw_blocks_full}
        ) -> (
      iter top arg;
      let top = Lam_var_stats.new_position_after_lam arg top in
      iter_cases top sw_consts;
      iter_cases top sw_blocks;
      match sw_failaction with
      | None -> ()
      | Some (x, _) ->
        if sw_consts_full || sw_blocks_full then iter top x else iter sink_pos x
      )
    | Lstringswitch (arg, cases, default, _) -> (
      iter top arg;
      let top = Lam_var_stats.new_position_after_lam arg top in
      iter_cases top cases;
      match default with
      | None -> ()
      | Some (x, _) -> iter top x)
    | Lstaticraise (_, args) -> List.iter (iter sink_pos) args
    | Lstaticcatch (e1, (_, vars), e2, _) ->
      iter sink_pos e1;
      local_add_list vars;
      iter sink_pos e2
    | Ltrywith (e1, exn, e2) ->
      iter top e1;
      (* The handler binds the exception. *)
      local_add exn;
      iter sink_pos e2
    | Ltryfinally (e1, e2) ->
      iter top e1;
      iter sink_pos e2
    | Lifthenelse (e1, e2, e3, _) ->
      iter top e1;
      let top = Lam_var_stats.new_position_after_lam e1 top in
      iter top e2;
      iter top e3
    | Lsequence (e1, e2) ->
      iter top e1;
      iter sink_pos e2
    | Lbreak | Lcontinue -> ()
    | Lwhile (e1, e2) ->
      iter sink_pos e1;
      iter sink_pos e2 (* in the loop, no substitution any way *)
    | Lfor (v, e1, e2, _dir, e3) ->
      local_add v;
      iter sink_pos e1;
      iter sink_pos e2;
      iter sink_pos e3
    | Lfor_of (v, e1, e2) ->
      local_add v;
      iter sink_pos e1;
      iter sink_pos e2
    | Lfor_await_of (v, e1, e2) ->
      local_add v;
      iter sink_pos e1;
      iter sink_pos e2
    | Lassign (id, e) ->
      used top id;
      iter top e
  in
  iter Lam_var_stats.fresh_env lam;
  !fv

(** A bit consverative , it should be empty *)
let is_closed lam =
  Map_ident.for_all
    (fun k _ -> Ident.global k)
    (free_variables Set_ident.empty Map_ident.empty lam)

let is_closed_with_map (exports : Set_ident.t) (params : Ident.t list)
    (body : Lambda.t) : bool * stats Map_ident.t =
  let param_map = free_variables exports (param_map_of_list params) body in
  let old_count = List.length params in
  let new_count = Map_ident.cardinal param_map in
  (old_count = new_count, param_map)
