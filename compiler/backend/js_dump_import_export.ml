(* Copyright (C) 2017 Hongbo Zhang, Authors of ReScript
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

module P = Ext_pp
module L = Js_dump_lit

let default_export = "default"

(* The emitted export name of an ML binding: JS identifier conversion, with
   the ES default export kept literal. Every site that emits, reads, or
   reconstructs an ML module's export name must agree with this - the
   qualified-access printer in [Js_dump] and the dynamic-import emitter in
   [Lam_compile_primitive] included. *)
let js_export_name name =
  if name = default_export then name else Ext_ident.convert name

let es_module = ("__esModule", "true")
(* Exports printer *)

let rev_iter_inter lst f inter =
  match lst with
  | [] -> ()
  | [a] -> f a
  | a :: rest ->
    Ext_list.rev_iter rest (fun x ->
        f x;
        inter ());
    f a

(* Print exports in Google module format, CommonJS format *)
let exports cxt f (idents : Ident.t list) =
  let outer_cxt, reversed_list =
    List.fold_left
      (fun (cxt, acc) (id : Ident.t) ->
        let id_name = id.name in
        let s = js_export_name id_name in
        let str, cxt = Ext_pp_scope.str_of_ident cxt id in
        ( cxt,
          if id_name = default_export then
            (* TODO check how it will affect AMDJS*)
            es_module :: (s, str) :: acc
          else (s, str) :: acc ))
      (cxt, []) idents
  in
  P.at_least_two_lines f;
  rev_iter_inter reversed_list
    (fun (s, export) ->
      P.group f 0 (fun _ ->
          P.string f L.exports;
          P.string f L.dot;
          P.string f s;
          P.space f;
          P.string f L.eq;
          P.space f;
          P.string f export;
          P.string f L.semi))
    (fun _ -> P.newline f);
  outer_cxt

(** Print module in ESModule format, it is ESModule, trailing comma is valid ES code *)
let esmodule_export cxt f (idents : Ident.t list) =
  P.at_least_two_lines f;
  (* [-bs-emit-ts]: functions printed as [export function] leave the list *)
  let idents =
    if Js_ts_annot.enabled () then
      List.filter (fun id -> not (Js_ts_annot.exported_inline id)) idents
    else idents
  in
  match idents with
  | [] -> cxt
  | _ ->
    let outer_cxt, reversed_list =
      List.fold_left
        (fun (cxt, acc) (id : Ident.t) ->
          let id_name = id.name in
          let s = js_export_name id_name in
          let str, cxt = Ext_pp_scope.str_of_ident cxt id in
          (cxt, (s, str) :: acc))
        (cxt, []) idents
    in
    P.string f L.export;
    P.space f;
    P.brace_vgroup f 1 (fun _ ->
        rev_iter_inter reversed_list
          (fun (s, export) ->
            P.group f 0 (fun _ ->
                P.string f export;
                if not @@ String.equal export s then (
                  P.space f;
                  P.string f L.as_;
                  P.space f;
                  P.string f s);
                P.string f L.comma))
          (fun _ -> P.newline f));
    outer_cxt

(** Node or Google module style imports *)
let requires require_lit cxt f (modules : (Ident.t * string * bool) list) =
  (* the context used to print the following program *)
  let outer_cxt, reversed_list =
    List.fold_left
      (fun (cxt, acc) (id, s, b) ->
        let str, cxt = Ext_pp_scope.str_of_ident cxt id in
        (cxt, (str, s, b) :: acc))
      (cxt, []) modules
  in
  P.at_least_two_lines f;
  Ext_list.rev_iter reversed_list (fun (s, file, default) ->
      P.string f L.let_;
      P.space f;
      P.string f s;
      P.space f;
      P.string f L.eq;
      P.space f;
      P.string f require_lit;
      P.paren_group f 0 (fun _ -> Js_dump_string.pp_string f file);
      if default then P.string f ".default";
      P.string f L.semi;
      P.newline f);
  outer_cxt

let dump_import_attributes f
    (import_attributes : External_ffi_types.import_attributes option) =
  match import_attributes with
  | None -> ()
  | Some import_attributes ->
    P.space f;
    P.string f "with";
    P.space f;
    let total = List.length import_attributes in
    P.brace_group f 0 (fun _ ->
        import_attributes
        |> List.iteri (fun idx (key, value) ->
            Js_dump_string.pp_string f key;
            P.string f L.colon_space;
            Js_dump_string.pp_string f value;
            if idx < total - 1 then (
              P.string f L.comma;
              P.space f)))

(** ES6 module style imports *)
let imports cxt f
    (modules :
      (Ident.t * string * bool * External_ffi_types.import_attributes option)
      list) =
  (* the context used to print the following program *)
  let outer_cxt, reversed_list =
    List.fold_left
      (fun (cxt, acc) (id, s, b, i) ->
        let str, cxt = Ext_pp_scope.str_of_ident cxt id in
        (cxt, (str, s, b, i) :: acc))
      (cxt, []) modules
  in
  P.at_least_two_lines f;
  Ext_list.rev_iter reversed_list (fun (s, file, default, import_attributes) ->
      P.string f L.import;
      P.space f;
      if default then (
        P.string f s;
        P.space f;
        P.string f L.from;
        P.space f;
        Js_dump_string.pp_string f file;
        dump_import_attributes f import_attributes)
      else (
        P.string f L.star;
        P.space f;
        (* import * as xx from 'xx'*)
        P.string f L.as_;
        P.space f;
        P.string f s;
        P.space f;
        P.string f L.from;
        P.space f;
        Js_dump_string.pp_string f file;
        dump_import_attributes f import_attributes);
      P.string f L.semi;
      P.newline f);
  outer_cxt
