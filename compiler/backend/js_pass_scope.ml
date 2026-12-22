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

(* The identifiers a walk has seen defined, and those it has seen used before
   their definition or without one. The free variables of a function are the
   used ones minus those defined anywhere in its body and its parameters. *)
type state = {defined_idents: Set_ident.t; used_idents: Set_ident.t}

let empty = {defined_idents = Set_ident.empty; used_idents = Set_ident.empty}

let add_defined_ident (st : state) id =
  {st with defined_idents = Set_ident.add id st.defined_idents}

let add_used_ident (st : state) id =
  {st with used_idents = Set_ident.add id st.used_idents}

let super = Js_record_fold.super

let record_scope_pass =
  {
    super with
    expression =
      (fun self state x ->
        match x.expression_desc with
        | Fun {params; body; env} ->
          let {defined_idents; used_idents} = self.block self empty body in
          params
          |> List.iteri (fun i v ->
              if not (Set_ident.mem v used_idents) then
                Js_fun_env.mark_unused env i);
          let free_idents =
            Set_ident.(diff used_idents (union defined_idents (of_list params)))
          in
          Js_fun_env.set_unbounded env free_idents;
          {
            state with
            used_idents = Set_ident.union state.used_idents free_idents;
          }
        | _ -> (
          let state = super.expression self state x in
          match Js_block_runtime.check_additional_id x with
          | None -> state
          | Some id -> add_used_ident state id));
    variable_declaration =
      (fun self state {ident; value} ->
        let state = add_defined_ident state ident in
        match value with
        | None -> state
        | Some x ->
          let state =
            match x.expression_desc with
            | Record_rest (fields, _) ->
              List.fold_left add_defined_ident state
                (J.record_rest_field_idents fields)
            | _ -> state
          in
          self.expression self state x);
    exception_ident = (fun _ state x -> add_defined_ident state x);
    for_ident = (fun _ state x -> add_defined_ident state x);
    ident =
      (fun _ state x ->
        if Set_ident.mem x state.defined_idents then state
        else add_used_ident state x);
  }

let program js = ignore (record_scope_pass.program record_scope_pass empty js)
