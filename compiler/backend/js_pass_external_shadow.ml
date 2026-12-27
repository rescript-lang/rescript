(* Copyright (C) 2025 - Authors of ReScript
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

module E = Js_exp_make

let global_this = E.js_global "globalThis"

(* A reference to a JS global [x] is printed as [x]. If a binding printed as
   [x] is in scope there, that name refers to the binding instead, so the
   reference has to go through [globalThis.x]. *)

(* The name a binding is printed with. Bindings named like JS keywords or
   reserved globals are printed with a [$$] prefix, and a binding the compiler
   synthesizes is printed with a name that is no raw JS name, so they shadow
   nothing. *)
let add_binding (ident : Ident.t) names =
  if Ext_ident.is_js ident || Ext_ident.is_synthesized ident then names
  else Set_string.add (Ext_ident.convert ident.name) names

(* A JS [let], [const] or function declaration is in scope in its whole block,
   including before the declaration. A [Block] statement is printed without
   braces, so its declarations are in the enclosing block. *)
let rec add_declarations (block : J.block) names =
  List.fold_left
    (fun acc (st : J.statement) ->
      match st.statement_desc with
      | Variable
          {ident; value = Some {expression_desc = Record_rest (fields, _)}} ->
        List.fold_left
          (fun acc ident -> add_binding ident acc)
          (add_binding ident acc)
          (J.record_rest_field_idents fields)
      | Variable {ident} -> add_binding ident acc
      | Block block -> add_declarations block acc
      | _ -> acc)
    names block

(* The cases of a switch are printed without braces, so they share one scope. *)
let add_switch_declarations (clauses : (_ * J.case_clause) list)
    (default : J.block option) names =
  let names =
    List.fold_left
      (fun acc ((_, c) : _ * J.case_clause) ->
        add_declarations c.switch_body acc)
      names clauses
  in
  match default with
  | Some block -> add_declarations block names
  | None -> names

let raw_declared (block : J.block) =
  let names = ref Set_string.empty in
  let super = Js_record_iter.super in
  let self =
    {
      super with
      expression =
        (fun self expr ->
          match expr.expression_desc with
          | Raw_js_code {code_info = Stmt (Js_stmt_unknown {declared})} ->
            names :=
              List.fold_left
                (fun acc name -> Set_string.add name acc)
                !names declared
          | Fun _ -> ()
          | _ -> super.expression self expr);
    }
  in
  self.block self block;
  !names

(* Statically imported modules are toplevel bindings of the generated module
   ([import * as M from ...] or [let M = require(...)]). *)
let imported_modules (js : J.program) =
  let names = ref Set_string.empty in
  let super = Js_record_iter.super in
  let self =
    {
      super with
      module_id =
        (fun _ (m : J.module_id) ->
          if not m.dynamic_import then names := add_binding m.id !names);
    }
  in
  self.program self js;
  !names

let rewrite ~(imports : J.module_id list) (js : J.program) : J.program =
  (* printed names of the bindings in scope at the current point. [imports]
     are the modules imported for their side effects, which the program may
     name nowhere, as when every use of them was inlined. *)
  let in_scope =
    ref
      (List.fold_left
         (fun names (m : J.module_id) ->
           if m.dynamic_import then names else add_binding m.id names)
         (imported_modules js) imports)
  in
  (* The names that [%%raw] programs declare in the current function, the
     functions around it and the module. Such a name is read unchanged: no
     binding takes it (see {!Ext_pp_scope.add_ident}), and it is no property of
     [globalThis]. *)
  let raw_in_scope = ref (raw_declared js.block) in
  let with_bindings add f =
    let outer = !in_scope in
    in_scope := add outer;
    let result = f () in
    in_scope := outer;
    result
  in
  let super = Js_record_map.super in
  let map_cases (self : Js_record_map.iter) clauses default =
    with_bindings (add_switch_declarations clauses default) (fun () ->
        ( List.map
            (fun (key, (c : J.case_clause)) ->
              (key, {c with switch_body = self.block self c.switch_body}))
            clauses,
          match default with
          | None -> None
          | Some block -> Some (self.block self block) ))
  in
  let self =
    {
      super with
      block =
        (fun self block ->
          with_bindings (add_declarations block) (fun () ->
              super.block self block));
      expression =
        (fun self expr ->
          match expr.expression_desc with
          | Var (Id id)
            when Ext_ident.is_js id
                 && Set_string.mem id.name !in_scope
                 && not (Set_string.mem id.name !raw_in_scope) ->
            E.dot global_this id.name
          | Fun {params; body} ->
            let outer = !raw_in_scope in
            raw_in_scope := Set_string.union (raw_declared body) outer;
            let expr =
              with_bindings
                (fun names ->
                  List.fold_left (fun acc p -> add_binding p acc) names params)
                (fun () -> super.expression self expr)
            in
            raw_in_scope := outer;
            expr
          | _ -> super.expression self expr);
      statement =
        (fun self (st : J.statement) ->
          match st.statement_desc with
          | ForRange (_, _, _, ident, _, _)
          | ForOf (_, ident, _, _)
          | ForAwaitOf (_, ident, _, _) ->
            with_bindings (add_binding ident) (fun () ->
                super.statement self st)
          (* The cases of a switch are printed without braces, so they share
             one scope. The discriminant is evaluated before that scope is
             entered. *)
          | Int_switch (e, clauses, default) ->
            let e = self.expression self e in
            let clauses, default = map_cases self clauses default in
            {st with statement_desc = Int_switch (e, clauses, default)}
          | String_switch (e, clauses, default) ->
            let e = self.expression self e in
            let clauses, default = map_cases self clauses default in
            {st with statement_desc = String_switch (e, clauses, default)}
          (* The catch parameter is only in scope in the handler. *)
          | Try (body, catch, finally) ->
            let body = self.block self body in
            let catch =
              match catch with
              | None -> None
              | Some (ident, handler) ->
                Some
                  ( ident,
                    with_bindings (add_binding ident) (fun () ->
                        self.block self handler) )
            in
            let finally =
              match finally with
              | None -> None
              | Some block -> Some (self.block self block)
            in
            {st with statement_desc = Try (body, catch, finally)}
          | _ -> super.statement self st);
    }
  in
  self.program self js

(* Whether a JS global is read under a name that something in the program
   may bind: any identifier it names other than the globals, or a module.
   When none is, the program is left alone rather than rebuilt. *)
let may_shadow ~(imports : J.module_id list) (js : J.program) =
  let globals = ref Set_string.empty in
  let names =
    ref
      (List.fold_left
         (fun names (m : J.module_id) -> add_binding m.id names)
         Set_string.empty imports)
  in
  let super = Js_record_iter.super in
  let self =
    {
      super with
      ident =
        (fun _ id ->
          if Ext_ident.is_js id then globals := Set_string.add id.name !globals
          else names := add_binding id !names);
      expression =
        (fun self e ->
          (match e.expression_desc with
          | Record_rest (fields, _) ->
            List.iter
              (fun id -> names := add_binding id !names)
              (J.record_rest_field_idents fields)
          | _ -> ());
          super.expression self e);
    }
  in
  self.program self js;
  not (Set_string.disjoint !globals !names)

let program ~imports js =
  if may_shadow ~imports js then rewrite ~imports js else js
