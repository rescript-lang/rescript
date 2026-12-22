(* Copyright (C) 2015 - Hongbo Zhang, Authors of ReScript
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

type t = Lambda.t

let hit_variables (fv : Set_ident.t) (l : t) : bool =
  let rec hit_var (id : Ident.t) = Set_ident.mem id fv
  and hit_list_snd : 'a. ('a * t) list -> bool =
   fun x -> Ext_list.exists_snd x hit
  and hit_cases : 'a. ('a * t * Lambda.branch_loc) list -> bool = function
    | [] -> false
    | (_, e, _) :: tl -> hit e || hit_cases tl
  and hit_opt = function
    | None -> false
    | Some (e, _) -> hit e
  and hit_list xs = List.exists hit xs
  and hit (l : t) =
    match (l : t) with
    | Lvar id -> hit_var id
    | Lassign (id, e) -> hit_var id || hit e
    | Lstaticcatch (e1, (_, _vars), e2, _) -> hit e1 || hit e2
    | Ltrywith (e1, _, e2) | Ltryfinally (e1, e2) -> hit e1 || hit e2
    | Lfunction {body; params = _} -> hit body
    | Llet (_str, _id, arg, body) -> hit arg || hit body
    | Lletrec (decl, body) -> hit body || hit_list_snd decl
    | Lfor (_v, e1, e2, _dir, e3) -> hit e1 || hit e2 || hit e3
    | Lfor_of (_v, e1, e2) | Lfor_await_of (_v, e1, e2) -> hit e1 || hit e2
    | Lconst _ -> false
    | Lapply {ap_func; ap_args; _} -> hit ap_func || hit_list ap_args
    | Lglobal_module _ (* global persistent module, play safe *) -> false
    | Lprim {args; _} -> hit_list args
    | Lswitch (arg, sw) ->
      hit arg || hit_cases sw.sw_consts || hit_cases sw.sw_blocks
      || hit_opt sw.sw_failaction
    | Lstringswitch (arg, cases, default, _) ->
      hit arg || hit_cases cases || hit_opt default
    | Lstaticraise (_, args) -> hit_list args
    | Lifthenelse (e1, e2, e3, _) -> hit e1 || hit e2 || hit e3
    | Lsequence (e1, e2) -> hit e1 || hit e2
    | Lbreak | Lcontinue -> false
    | Lwhile (e1, e2) -> hit e1 || hit e2
  in
  hit l

let hit_variable (fv : Ident.t) (l : t) : bool =
  let rec hit_var (id : Ident.t) = Ident.same id fv
  and hit_list_snd : 'a. ('a * t) list -> bool =
   fun x -> Ext_list.exists_snd x hit
  and hit_cases : 'a. ('a * t * Lambda.branch_loc) list -> bool = function
    | [] -> false
    | (_, e, _) :: tl -> hit e || hit_cases tl
  and hit_opt = function
    | None -> false
    | Some (e, _) -> hit e
  and hit_list xs = List.exists hit xs
  and hit (l : t) =
    match (l : t) with
    | Lvar id -> hit_var id
    | Lassign (id, e) -> hit_var id || hit e
    | Lstaticcatch (e1, (_, _vars), e2, _) -> hit e1 || hit e2
    | Ltrywith (e1, _, e2) | Ltryfinally (e1, e2) -> hit e1 || hit e2
    | Lfunction {body; params = _} -> hit body
    | Llet (_str, _id, arg, body) -> hit arg || hit body
    | Lletrec (decl, body) -> hit body || hit_list_snd decl
    | Lfor (_v, e1, e2, _dir, e3) -> hit e1 || hit e2 || hit e3
    | Lfor_of (_v, e1, e2) | Lfor_await_of (_v, e1, e2) -> hit e1 || hit e2
    | Lconst _ -> false
    | Lapply {ap_func; ap_args; _} -> hit ap_func || hit_list ap_args
    | Lglobal_module _ (* global persistent module, play safe *) -> false
    | Lprim {args; _} -> hit_list args
    | Lswitch (arg, sw) ->
      hit arg || hit_cases sw.sw_consts || hit_cases sw.sw_blocks
      || hit_opt sw.sw_failaction
    | Lstringswitch (arg, cases, default, _) ->
      hit arg || hit_cases cases || hit_opt default
    | Lstaticraise (_, args) -> hit_list args
    | Lifthenelse (e1, e2, e3, _) -> hit e1 || hit e2 || hit e3
    | Lsequence (e1, e2) -> hit e1 || hit e2
    | Lbreak | Lcontinue -> false
    | Lwhile (e1, e2) -> hit e1 || hit e2
  in
  hit l
