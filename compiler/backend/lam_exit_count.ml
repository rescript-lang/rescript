(* Copyright (C) 2018 Hongbo Zhang, Authors of ReScript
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

type collection = int Hash_int.t

(* Count occurrences of (exit n ...) statements *)
let count_exit (exits : collection) i =
  match Hash_int.find_opt exits i with
  | Some n -> n
  | None -> 0

let incr_exit (exits : collection) i =
  Hash_int.replace exits i (count_exit exits i + 1)

(* Whether [Lam_pass_exits] could rewrite anything here. It names the two
   nodes that pass touches, so a new case there that rewrites something else
   has to be added here too, or the pass will silently stop firing. *)
let rec has_static_exit (lam : Lambda.t) =
  match lam with
  | Lstaticraise _ | Lstaticcatch _ -> true
  | _ -> Lambda_traverse.shallow_exists has_static_exit lam

(** 
   This funcition counts how each [exit] is used, it will affect how the following optimizations performed.

   Some smart cases (this requires the following optimizations follow it): 

   {[
     Lstaticcatch(l1, (i,_), l2) 
   ]}
   If [l1] does not contain [(exit i)],
   [l2] will be removed, so don't count it.

   About Switch default branch handling, it maybe backend-specific
   See https://github.com/ocaml/ocaml/commit/fcf3571123e2c914768e34f1bd17e4cbaaa7d212#diff-704f66c0fa0fc9339230b39ce7d90919 
   For Lstringswitch ^

   For Lswitch, if it is not exhuastive pattern match, default will be counted twice.
   Since for pattern match,  we will  test whether it is  an integer or block, both have default cases predicate: [sw_consts_full] vs nconsts
*)
let count_helper (lam : Lambda.t) : collection option =
  if not (has_static_exit lam) then None
  else
    let exits : collection = Hash_int.create 17 in
    let rec count_cases : 'a. ('a * Lambda.t * Lambda.branch_loc) list -> unit =
      function
      | [] -> ()
      | (_, e, _) :: tl ->
        count e;
        count_cases tl
    and count (lam : Lambda.t) =
      match lam with
      | Lstaticraise (i, ls) ->
        incr_exit exits i;
        List.iter count ls
      | Lstaticcatch (l1, (i, _), l2, _) ->
        count l1;
        if count_exit exits i > 0 then count l2
      | Lstringswitch (l, sw, d, _) -> (
        count l;
        count_cases sw;
        match d with
        | None -> ()
        | Some (e, _) -> count e)
      | Lglobal_module _ | Lvar _ | Lconst _ -> ()
      | Lapply {ap_func; ap_args; _} ->
        count ap_func;
        List.iter count ap_args
      | Lfunction {body} -> count body
      | Llet (_, _, l1, l2) ->
        count l2;
        count l1
      | Lletrec (bindings, body) ->
        Ext_list.iter_snd bindings count;
        count body
      | Lprim {args; _} -> List.iter count args
      | Lswitch (l, sw) ->
        count_default sw;
        count l;
        count_cases sw.sw_consts;
        count_cases sw.sw_blocks
      | Ltrywith (l1, _, l2) | Ltryfinally (l1, l2) ->
        count l1;
        count l2
      | Lifthenelse (l1, l2, l3, _) ->
        count l1;
        count l2;
        count l3
      | Lsequence (l1, l2) ->
        count l1;
        count l2
      | Lbreak | Lcontinue -> ()
      | Lwhile (l1, l2) ->
        count l1;
        count l2
      | Lfor (_, l1, l2, _dir, l3) ->
        count l1;
        count l2;
        count l3
      | Lfor_of (_, l1, l2) ->
        count l1;
        count l2
      | Lfor_await_of (_, l1, l2) ->
        count l1;
        count l2
      | Lassign (_, l) -> count l
    and count_default sw =
      match sw.sw_failaction with
      | None -> ()
      | Some (al, _) ->
        if (not sw.sw_consts_full) && not sw.sw_blocks_full then (
          count al;
          count al)
        else count al
    in
    count lam;
    Some exits
