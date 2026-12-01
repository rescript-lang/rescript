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
(* An update, not a new binding: the arity is refined on each collect round,
   and the recorded lambda has to be replaced because an older one may mention
   identifiers that later passes removed (see #3609). [add] would leave the
   stale row underneath - invisible to [find_opt], which reads the newest, but
   never reclaimed, since nothing removes from this table. *)
let annotate (meta : Lam_stats.t) rec_flag (k : Ident.t) (arity : Lam_arity.t)
    lambda =
  Hash_ident.replace meta.ident_tbl k
    (FunctionId {arity; lambda = Some (lambda, rec_flag)})
(* TODO -- avoid exception *)

(** it only make senses recording arities for 
    function definition,
    alias propgation - and toplevel identifiers, this needs to be exported
*)
let collect_info (meta : Lam_stats.t) (lam : Lambda.t) =
  let rec collect_bind rec_flag (ident : Ident.t) (lam : Lambda.t) =
    match lam with
    | Lconst v -> Hash_ident.replace meta.ident_tbl ident (Constant v)
    | Lprim {primitive = Pmakeblock info; args = ls}
      when Lambda.is_immutable_block info ->
      Hash_ident.replace meta.ident_tbl ident (Lam_util.kind_of_lambda_block ls);
      List.iter collect ls
    | Lprim {primitive = Psome | Psome_not_nest; args = [v]} ->
      Hash_ident.replace meta.ident_tbl ident (Normal_optional v);
      collect v
    | Lprim {primitive = Pnull_to_opt; args = [(Lvar _ as l)]; _} ->
      Hash_ident.replace meta.ident_tbl ident (OptionalBlock (l, Null))
    | Lprim {primitive = Pnull_undefined_to_opt; args = [(Lvar _ as l)]} ->
      Hash_ident.replace meta.ident_tbl ident
        (OptionalBlock (l, Null_undefined))
    | Lglobal_module v -> Lam_util.alias_ident_or_global meta ident v (Module v)
    | Lvar v ->
      (* if Ident.global v then  *)
      Lam_util.alias_ident_or_global meta ident v NA
      (* enven for not subsitution, it still propogate some properties *)
      (* else () *)
    | Lfunction {params; body}
    (* TODO record parameters ident ?, but it will be broken after inlining *)
      ->
      (* TODO could be optimized in one pass?
          -- since collect would iter everywhere,
          so -- it would still iterate internally
      *)
      List.iter (fun p -> Hash_ident.replace meta.ident_tbl p Parameter) params;
      let arity = Lam_arity_analysis.get_arity meta lam in
      annotate meta rec_flag ident arity lam;
      collect body
    | x ->
      collect x;
      if Set_ident.mem ident meta.export_idents then
        annotate meta rec_flag ident (Lam_arity_analysis.get_arity meta x) lam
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
    | Lfunction {params; body = l} ->
      (* functor ? *)
      List.iter (fun p -> Hash_ident.replace meta.ident_tbl p Parameter) params;
      collect l
    | Llet (Variable, _, arg, body) ->
      (* An [Lassign] may change the variable, so what it is bound to says
         nothing about its value later. *)
      collect arg;
      collect body
    | Llet ((Strict | Alias | StrictOpt), ident, arg, body) ->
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
    | Lsequence (l1, l2) ->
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
  collect lam
