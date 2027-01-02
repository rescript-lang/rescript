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
   used ones minus those defined anywhere in its body and its parameters.

   [declared_idents] are those declared without a value, as in [let u;]. A
   branch or a [try] body assigns them later. The walk does not track where, so
   they never count as defined while the scope is walked, only at its end.

   [forwards] are the functions created in this scope that only call a variable
   not defined so far. That variable is either defined later in the scope or
   comes from outside it, which is known once the whole scope is walked. *)
type state = {
  defined_idents: Set_ident.t;
  used_idents: Set_ident.t;
  declared_idents: Set_ident.t;
  forwards: (Js_fun_env.t * Ident.t) list;
}

let empty =
  {
    defined_idents = Set_ident.empty;
    used_idents = Set_ident.empty;
    declared_idents = Set_ident.empty;
    forwards = [];
  }

let add_defined_ident (st : state) id =
  {st with defined_idents = Set_ident.add id st.defined_idents}

let add_used_ident (st : state) id =
  {st with used_idents = Set_ident.add id st.used_idents}

let add_forward (st : state) env (body : J.block) =
  match body with
  | [
   {
     statement_desc =
       Return {expression_desc = Call ({expression_desc = Var (Id id)}, _, _)};
   };
  ]
    when not (Set_ident.mem id st.defined_idents) ->
    {st with forwards = (env, id) :: st.forwards}
  | _ -> st

(* To be called with the state at the end of a scope *)
let mark_forwards ({defined_idents; declared_idents; forwards} : state) =
  List.iter
    (fun (env, id) ->
      if Set_ident.mem id defined_idents || Set_ident.mem id declared_idents
      then Js_fun_env.mark_forwards_to_uninitialized env)
    forwards

let super = Js_record_fold.super

let record_scope_pass =
  {
    super with
    expression =
      (fun self state x ->
        match x.expression_desc with
        | Fun {params; body; env} ->
          let ({defined_idents; declared_idents; used_idents} as body_state) =
            self.block self empty body
          in
          mark_forwards body_state;
          params
          |> List.iteri (fun i v ->
              if not (Set_ident.mem v used_idents) then
                Js_fun_env.mark_unused env i);
          let free_idents =
            Set_ident.(
              diff used_idents
                (union defined_idents (union declared_idents (of_list params))))
          in
          Js_fun_env.set_unbounded env free_idents;
          let state = add_forward state env body in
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
        match value with
        | None ->
          {
            state with
            declared_idents = Set_ident.add ident state.declared_idents;
          }
        | Some x ->
          let state =
            match x.expression_desc with
            | Record_rest (fields, _) ->
              List.fold_left add_defined_ident state
                (J.record_rest_field_idents fields)
            | _ -> state
          in
          (* [ident] is not defined yet in its own initializer *)
          add_defined_ident (self.expression self state x) ident);
    exception_ident = (fun _ state x -> add_defined_ident state x);
    for_ident = (fun _ state x -> add_defined_ident state x);
    ident =
      (fun _ state x ->
        if Set_ident.mem x state.defined_idents then state
        else add_used_ident state x);
  }

let program js =
  mark_forwards (record_scope_pass.program record_scope_pass empty js)
