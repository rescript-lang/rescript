(* Copyright (C) 2015 - 2016 Bloomberg Finance L.P.
 * Copyright (C) 2017 - Hongbo Zhang, Authors of ReScript 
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

(* Check, it is shared across ident_tbl,
    Only [Lassign] will break such invariant,
    how about guarantee that [Lassign] only check the local ref
    and we track which ids are [Lassign]ed
*)
(* Whether two entries say the same about a variable. The terms in them are
   parts of the term the entries were collected from, so they are compared
   physically: on a term that did not change, they are the same. *)
let same_kind (a : Lam_id_kind.t) (b : Lam_id_kind.t) =
  match (a, b) with
  | ( Normal_optional {payload; not_nested},
      Normal_optional {payload = payload'; not_nested = not_nested'} ) ->
    payload == payload' && not_nested = not_nested'
  | OptionalBlock (l, n), OptionalBlock (l', n') -> l == l' && n = n'
  | ImmutableBlock elements, ImmutableBlock elements' ->
    Array.length elements = Array.length elements'
    && Array.for_all2
         (fun (e : Lam_id_kind.element) (e' : Lam_id_kind.element) ->
           match (e, e') with
           | NA, NA -> true
           | SimpleForm l, SimpleForm l' -> l == l'
           | (NA | SimpleForm _), _ -> false)
         elements elements'
  | Constant c, Constant c' -> c == c'
  | Module id, Module id' -> Ident.same id id'
  | FunctionId {arity; lambda}, FunctionId {arity = arity'; lambda = lambda'}
    -> (
    arity = arity'
    &&
    match (lambda, lambda') with
    | Some (l, flag), Some (l', flag') -> l == l' && flag = flag'
    | None, None -> true
    | (Some _ | None), _ -> false)
  | ( ( Normal_optional _ | OptionalBlock _ | ImmutableBlock _ | Constant _
      | Module _ | FunctionId _ ),
      _ ) ->
    false

let collect_info (meta : Lam_stats.t) (lam : Lambda.t) =
  let changed = ref false in
  (* An update, not a new binding: the arity is refined on each collect round,
     and the recorded lambda has to be replaced because an older one may
     mention identifiers that later passes removed (see #3609). [add] would
     leave the stale row underneath - invisible to [find_opt], which reads the
     newest, but never reclaimed, since nothing removes from this table. *)
  let set (id : Ident.t) (kind : Lam_id_kind.t) =
    match Hash_ident.find_opt meta.ident_tbl id with
    | Some old when same_kind old kind -> ()
    | Some _ | None ->
      changed := true;
      Hash_ident.replace meta.ident_tbl id kind
  in
  let annotate rec_flag (k : Ident.t) (arity : Lam_arity.t) lambda =
    set k (FunctionId {arity; lambda = Some (lambda, rec_flag)})
  in
  let rec collect_bind rec_flag (ident : Ident.t) (lam : Lambda.t) =
    match lam with
    | Lconst v -> set ident (Constant v)
    | Lprim {primitive = Pmakeblock info; args = ls}
      when Lambda.is_immutable_block info ->
      set ident (Lam_util.kind_of_lambda_block ls);
      List.iter collect ls
    | Lprim {primitive = (Psome | Psome_not_nest) as primitive; args = [v]} ->
      set ident
        (Normal_optional {payload = v; not_nested = primitive = Psome_not_nest});
      collect v
    | Lprim {primitive = Pnull_to_opt; args = [(Lvar _ as l)]; _} ->
      set ident (OptionalBlock (l, Null))
    | Lprim {primitive = Pnull_undefined_to_opt; args = [(Lvar _ as l)]} ->
      set ident (OptionalBlock (l, Null_undefined))
    | Lglobal_module v -> set ident (Module v)
    | Lvar v -> (
      match Hash_ident.find_opt meta.ident_tbl v with
      | Some kind -> set ident kind
      | None -> ())
    | Lfunction {body} ->
      let arity = Lam_arity_analysis.get_arity meta lam in
      annotate rec_flag ident arity lam;
      collect body
    | x ->
      collect x;
      if Set_ident.mem ident meta.export_idents then
        annotate rec_flag ident (Lam_arity_analysis.get_arity meta x) lam
  and collect_cases : 'a. ('a * Lambda.t * Lambda.branch_loc) list -> unit =
    function
    | [] -> ()
    | (_, e, _) :: tl ->
      collect e;
      collect_cases tl
  and collect (lam : Lambda.t) =
    match lam with
    | Lconst _ -> ()
    | Lvar _ -> ()
    | Lapply {ap_func = l1; ap_args = ll; _} ->
      collect l1;
      List.iter collect ll
    | Lfunction {body = l} -> collect l
    | Llet ((Strict | Alias | StrictOpt), ident, arg, body) ->
      (* No [Lassign] changes a variable yet: only [Lam_pass_sroa], which
         runs later, makes them (checked by [Lam_check.check]) *)
      collect_bind Lam_non_rec ident arg;
      collect body
    | Lletrec (bindings, body) ->
      (match bindings with
      | [(ident, arg)] -> collect_bind Lam_self_rec ident arg
      | _ ->
        List.iter (fun (ident, arg) -> collect_bind Lam_rec ident arg) bindings);
      collect body
    | Lglobal_module _ -> ()
    | Lprim {args; _} -> List.iter collect args
    | Lswitch (l, {sw_failaction; sw_consts; sw_blocks}) -> (
      collect l;
      collect_cases sw_consts;
      collect_cases sw_blocks;
      match sw_failaction with
      | None -> ()
      | Some (e, _) -> collect e)
    | Lstringswitch (l, sw, d, _) -> (
      collect l;
      collect_cases sw;
      match d with
      | None -> ()
      | Some (e, _) -> collect e)
    | Lstaticraise (_code, ls) -> List.iter collect ls
    | Lstaticcatch (l1, (_, _), l2, _) ->
      collect l1;
      collect l2
    | Ltrywith (l1, _, l2) | Ltryfinally (l1, l2) ->
      collect l1;
      collect l2
    | Lifthenelse (l1, l2, l3, _) ->
      collect l1;
      collect l2;
      collect l3
    | Lsequence (l1, l2)
    (* No [Variable] let exists yet: [Lam_pass_sroa] makes them, after this
       pass. Record nothing about one, as it can be assigned. *)
    | Llet (Variable, _, l1, l2) ->
      collect l1;
      collect l2
    | Lbreak | Lcontinue -> ()
    | Lwhile (l1, l2) ->
      collect l1;
      collect l2
    | Lfor (_, l1, l2, _dir, l3) ->
      collect l1;
      collect l2;
      collect l3
    | Lfor_of (_, l1, l2) ->
      collect l1;
      collect l2
    | Lfor_await_of (_, l1, l2) ->
      collect l1;
      collect l2
    | Lassign (_v, l) ->
      (* Lalias-bound variables are never assigned, so don't increase
         v's refcollect *)
      collect l
  in
  collect lam;
  !changed
