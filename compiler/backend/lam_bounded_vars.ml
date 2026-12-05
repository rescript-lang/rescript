(* Copyright (C) 2015-2016 Bloomberg Finance L.P.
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

(*
   Given an [map], rewrite all let bound variables into new variables, 
   note that the [map] is changed.
   The static exits caught in the term are given new ids as well, taken from
   the counters of [Lambda_exits]; raises to exits caught outside it keep theirs.
   example    
   {[
     let a/112 = 3 in a/112      
   ]}
   would be converted into 
   {[
     let a/113 = 3 in a/113     
   ]}   

   ATTENTION: [let] bound idents have to be renamed, 
   Note we rely on an invariant that parameter could not be rebound 
*)

(*
   Small function inline heuristics:
   Even if a function is small, it does not mean it is good for inlining,
   for example, in list.ml
    {[
      let rec length_aux len = function
          [] -> len
        | a::l -> length_aux (len + 1) l

      let length l = length_aux 0 l
    ]}
    if we inline [length], it will expose [length_aux] to the user, first, it make
    the code not very friendly, also since [length_aux] is used everywhere now, it
    may affect that we will not do the inlining of [length_aux] in [length]

    Criteior for sure to inline
    1. small size, does not introduce extra symbols, non-exported and non-recursive
       non-recursive is required if we re-apply the strategy

    Other Factors:
    2. number of invoked times
    3. arguments are const or not
*)
let rewrite (map : _ Hash_ident.t) (lam : Lambda.t) : Lambda.t =
  let rebind i =
    let i' = Ident.rename i in
    Hash_ident.add map i (Lambda.var i');
    i'
  in
  (* Static exits caught inside [lam] are renamed as well: once [lam] is
     inlined more than once, the copies must not share an exit id, or
     [Lam_pass_exits] substitutes one copy's handler into the other. Negative
     ids keep their sign, which marks the exception cases of matching. *)
  let exits = ref Map_int.empty in
  let find_exit i =
    match Map_int.find_opt i !exits with
    | Some i' -> i'
    | None -> i
  in
  (* order matters, especially for let bindings *)
  let rec option_map op =
    match op with
    | None -> None
    | Some x -> Some (aux x)
  and aux (lam : Lambda.t) : Lambda.t =
    match lam with
    | Lvar v -> (
      match Hash_ident.find_opt map v with
      | Some lam -> lam
      | None -> lam)
    | Llet (str, v, l1, l2) ->
      let v = rebind v in
      let l1 = aux l1 in
      let l2 = aux l2 in
      Lambda.let_ str v l1 l2
    | Lletrec (bindings, body) ->
      (*order matters see GPR #405*)
      let vars = List.map (fun (k, _) -> rebind k) bindings in
      let bindings = List.map2 (fun var (_, l) -> (var, aux l)) vars bindings in
      let body = aux body in
      Lambda.letrec bindings body
    | Lfunction {params; body; attr; loc} ->
      let params = List.map rebind params in
      let body = aux body in
      Lambda.function_ ~loc ~params ~body ~attr
    | Lstaticcatch (l1, (i, xs), l2) ->
      let i' =
        if i < 0 then Lambda_exits.next_negative_raise_count ()
        else Lambda_exits.next_raise_count ()
      in
      let outer = !exits in
      exits := Map_int.add i i' outer;
      let l1 = aux l1 in
      exits := outer;
      let xs = List.map rebind xs in
      let l2 = aux l2 in
      Lambda.staticcatch l1 (i', xs) l2
    | Lfor (ident, l1, l2, dir, l3) ->
      let ident = rebind ident in
      let l1 = aux l1 in
      let l2 = aux l2 in
      let l3 = aux l3 in
      Lambda.for_ ident l1 l2 dir l3
    | Lfor_of (ident, l1, l2) ->
      let ident = rebind ident in
      let l1 = aux l1 in
      let l2 = aux l2 in
      Lambda.for_of ident l1 l2
    | Lfor_await_of (ident, l1, l2) ->
      let ident = rebind ident in
      let l1 = aux l1 in
      let l2 = aux l2 in
      Lambda.for_await_of ident l1 l2
    | Lconst _ -> lam
    | Lprim {primitive; args; loc} ->
      (* here it makes sure that global vars are not rebound *)
      Lambda.prim ~primitive ~args:(List.map aux args) loc
    | Lglobal_module _ -> lam
    | Lapply {ap_func; ap_args; ap_loc; ap_result_not_nested} ->
      let fn = aux ap_func in
      let args = List.map aux ap_args in
      Lambda.apply ~result_not_nested:ap_result_not_nested fn args ap_loc
    | Lswitch
        ( l,
          {
            sw_failaction;
            sw_consts;
            sw_blocks;
            sw_blocks_full;
            sw_consts_full;
            sw_dispatch;
          } ) ->
      let l = aux l in
      Lambda.switch l
        {
          sw_consts = Ext_list.map_snd sw_consts aux;
          sw_blocks = Ext_list.map_snd sw_blocks aux;
          sw_consts_full;
          sw_blocks_full;
          sw_failaction = option_map sw_failaction;
          sw_dispatch;
        }
    | Lstringswitch (l, sw, d) ->
      let l = aux l in
      Lambda.stringswitch l (Ext_list.map_snd sw aux) (option_map d)
    | Lstaticraise (i, ls) -> Lambda.staticraise (find_exit i) (List.map aux ls)
    | Ltrywith (l1, v, l2) ->
      let l1 = aux l1 in
      let v = rebind v in
      let l2 = aux l2 in
      Lambda.try_ l1 v l2
    | Ltryfinally (l1, l2) ->
      let l1 = aux l1 in
      let l2 = aux l2 in
      Lambda.try_finally l1 l2
    | Lifthenelse (l1, l2, l3) ->
      let l1 = aux l1 in
      let l2 = aux l2 in
      let l3 = aux l3 in
      Lambda.if_ l1 l2 l3
    | Lsequence (l1, l2) ->
      let l1 = aux l1 in
      let l2 = aux l2 in
      Lambda.seq l1 l2
    | Lbreak -> Lambda.break
    | Lcontinue -> Lambda.continue
    | Lwhile (l1, l2) ->
      let l1 = aux l1 in
      let l2 = aux l2 in
      Lambda.while_ l1 l2
    | Lassign (v, l) ->
      let v =
        match Hash_ident.find_opt map v with
        | Some (Lvar v) -> v
        | Some _ ->
          (* Only let-bound variables are assigned, never the parameters [map]
             may replace with another term. *)
          Ext_fmt.failwithf ~loc:__LOC__
            "%s/%d is assigned, but inlining replaces it with a term that is \
             not a variable"
            (Ident.name v) v.stamp
        | None -> v
      in
      Lambda.assign v (aux l)
  in
  aux lam

(* let refresh lam = rewrite (Hash_ident.create 17 : Lambda.t Hash_ident.t ) lam *)
