(**************************************************************************)
(*                                                                        *)
(*                                 OCaml                                  *)
(*                                                                        *)
(*             Xavier Leroy, projet Cristal, INRIA Rocquencourt           *)
(*                                                                        *)
(*   Copyright 1996 Institut National de Recherche en Informatique et     *)
(*     en Automatique.                                                    *)
(*                                                                        *)
(*   All rights reserved.  This file is distributed under the terms of    *)
(*   the GNU Lesser General Public License version 2.1, with the          *)
(*   special exception on linking described in the file LICENSE.          *)
(*                                                                        *)
(**************************************************************************)

(* How a record field is named at run time. A field carries the name it was
   declared with unless an [@as("...")] attribute renames it, and that choice
   is made once here rather than re-derived wherever a field name is needed. *)

let declaration_name (lbl : Types.label_declaration) =
  match lbl.ld_runtime_name with
  | Some name -> name
  | None -> Ident.name lbl.ld_id

(* The name of a field's property in the generated JavaScript. An identifier
   that starts with an uppercase letter keeps its quotes, [\"Name"], which the
   property doesn't have. The name of an [@as] is a string, so it is taken as it
   is, even if it looks like such an identifier. *)
let property_name (lbl : Types.label_declaration) =
  match lbl.ld_runtime_name with
  | Some name -> name
  | None -> Ext_ident.unwrap_uppercase_exotic (Ident.name lbl.ld_id)

(* A record whose fields have the runtime names "0", "1", ... in declaration
   order is represented as a JavaScript array ([Record_array]). *)
let is_array (lbls : Types.label_declaration list) =
  let rec loop i = function
    | [] -> true
    | lbl :: rest -> declaration_name lbl = string_of_int i && loop (i + 1) rest
  in
  lbls <> [] && loop 0 lbls

(* Two fields collide when they end up with the same runtime name, which a
   rename can cause between fields whose declared names differ. *)
let rec check_duplicated_labels_aux (lbls : Parsetree.label_declaration list)
    (coll : Set_string.t) =
  match lbls with
  | [] -> None
  | {pld_name = {txt = "..."}} :: rest -> check_duplicated_labels_aux rest coll
  | {pld_name; pld_runtime_name} :: rest ->
    let runtime_name =
      match pld_runtime_name with
      | Some {txt; loc} ->
        {Asttypes.txt = String_literal.string_semantic txt; loc}
      | None ->
        (* [\"Foo"] keeps the quotes in its declared name, but not in
           JavaScript *)
        {pld_name with txt = Ext_ident.unwrap_uppercase_exotic pld_name.txt}
    in
    (* Both names are checked before either is added, so that [@as("x") x]
       renames a field to the name it already has. *)
    if Set_string.mem pld_name.txt coll then Some pld_name
    else if Set_string.mem runtime_name.txt coll then Some runtime_name
    else
      check_duplicated_labels_aux rest
        (coll |> Set_string.add pld_name.txt |> Set_string.add runtime_name.txt)

(* A field has one runtime name, so only the first [@as] naming it is taken
   out; a second one is left behind and reported here. *)
let extra_as_attribute (lbl : Parsetree.label_declaration) =
  lbl.pld_attributes
  |> List.find_map (fun (({txt; loc}, payload) : Parsetree.attribute) ->
      if txt = "as" && Ast_payload.string_literal_of_payload payload <> None
      then Some loc
      else None)

let check_duplicated_labels lbls =
  check_duplicated_labels_aux lbls Set_string.empty

let find_duplicated_label lbls =
  let rec find declared_names js_names = function
    | [] -> None
    | lbl :: rest ->
      let declared_name = Ident.name lbl.Types.ld_id in
      let js_name = property_name lbl in
      if Set_string.mem declared_name declared_names then Some declared_name
      else if Set_string.mem js_name js_names then Some js_name
      else
        find
          (Set_string.add declared_name declared_names)
          (Set_string.add js_name js_names)
          rest
  in
  find Set_string.empty Set_string.empty lbls
