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

(* Two fields collide when they have the same declared name, or the same name
   in JavaScript. A declared name and a JavaScript name can't collide, so
   [{@as("b") a: int, @as("a") b: int}] is fine. Takes the declared and the
   JavaScript name of each field. *)
let find_collision names =
  let rec find declared_names js_names = function
    | [] -> None
    | ((declared : string Asttypes.loc), (js : string Asttypes.loc)) :: rest ->
      if Set_string.mem declared.txt declared_names then Some declared
      else if Set_string.mem js.txt js_names then Some js
      else
        find
          (Set_string.add declared.txt declared_names)
          (Set_string.add js.txt js_names)
          rest
  in
  find Set_string.empty Set_string.empty names

(* A field has one runtime name, so only the first [@as] naming it is taken
   out; a second one is left behind and reported here. *)
let extra_as_attribute (lbl : Parsetree.label_declaration) =
  lbl.pld_attributes
  |> List.find_map (fun (({txt; loc}, payload) : Parsetree.attribute) ->
      if txt = "as" && Ast_payload.string_literal_of_payload payload <> None
      then Some loc
      else None)

let check_duplicated_labels (lbls : Parsetree.label_declaration list) =
  lbls
  |> List.filter_map
       (fun ({pld_name; pld_runtime_name} : Parsetree.label_declaration) ->
         if pld_name.txt = "..." then None
         else
           let js_name =
             match pld_runtime_name with
             | Some {txt; loc} ->
               {Asttypes.txt = String_literal.string_semantic txt; loc}
             | None -> pld_name
           in
           Some
             ( pld_name,
               {
                 js_name with
                 txt = Ext_ident.unwrap_uppercase_exotic js_name.txt;
               } ))
  |> find_collision

let find_duplicated_label (lbls : Types.label_declaration list) =
  lbls
  |> List.map (fun (lbl : Types.label_declaration) ->
      (Location.mknoloc (Ident.name lbl.ld_id), Location.mknoloc (property_name lbl)))
  |> find_collision
  |> Option.map (fun (name : string Asttypes.loc) -> name.txt)
