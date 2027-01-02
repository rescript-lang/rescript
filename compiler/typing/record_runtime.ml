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
let js_name ~runtime_name declared_name =
  match runtime_name with
  | Some name -> name
  | None -> Ext_ident.unwrap_uppercase_exotic declared_name

let property_name (lbl : Types.label_declaration) =
  js_name ~runtime_name:lbl.ld_runtime_name (Ident.name lbl.ld_id)

(* A record whose fields have the runtime names "0", "1", ... in declaration
   order is represented as a JavaScript array ([Record_array]). *)
let is_array (lbls : Types.label_declaration list) =
  let rec loop i = function
    | [] -> true
    | lbl :: rest -> declaration_name lbl = string_of_int i && loop (i + 1) rest
  in
  lbls <> [] && loop 0 lbls

let rec find_repeated ~name seen = function
  | [] -> None
  | lbl :: rest ->
    let lbl_name = name lbl in
    if Set_string.mem lbl_name seen then Some lbl
    else find_repeated ~name (Set_string.add lbl_name seen) rest

type 'a collision = Same_declared_name of 'a | Same_js_name of 'a

(* Two fields collide when they have the same declared name, or the same name
   in JavaScript. A declared name and a JavaScript name can't collide, so
   [{@as("b") a: int, @as("a") b: int}] is fine. In most records, every field
   has the same name in both, and then one pass over the names is enough. *)
let find_collision ~declared_name ~js_name lbls =
  match find_repeated ~name:declared_name Set_string.empty lbls with
  | Some lbl -> Some (Same_declared_name lbl)
  | None ->
    if
      List.for_all
        (fun lbl -> String.equal (declared_name lbl) (js_name lbl))
        lbls
    then None
    else
      find_repeated ~name:js_name Set_string.empty lbls
      |> Option.map (fun lbl -> Same_js_name lbl)

(* A field has one runtime name, so only the first [@as] naming it is taken
   out; a second one is left behind and reported here. *)
let extra_as_attribute (lbl : Parsetree.label_declaration) =
  lbl.pld_attributes
  |> List.find_map (fun (({txt; loc}, payload) : Parsetree.attribute) ->
      if txt = "as" && Ast_payload.string_literal_of_payload payload <> None
      then Some loc
      else None)

let check_duplicated_labels (lbls : Parsetree.label_declaration list) =
  let is_spread (lbl : Parsetree.label_declaration) =
    lbl.pld_name.txt = "..."
  in
  let lbls =
    if List.exists is_spread lbls then
      List.filter (fun lbl -> not (is_spread lbl)) lbls
    else lbls
  in
  let declared_name (lbl : Parsetree.label_declaration) = lbl.pld_name.txt in
  (* The same name as [property_name] gives after translation *)
  let js_name (lbl : Parsetree.label_declaration) =
    js_name
      ~runtime_name:
        (Option.map
           (fun {Asttypes.txt} -> String_literal.string_semantic txt)
           lbl.pld_runtime_name)
      lbl.pld_name.txt
  in
  match find_collision ~declared_name ~js_name lbls with
  | None -> None
  | Some (Same_declared_name lbl) -> Some lbl.pld_name
  | Some (Same_js_name lbl) ->
    let loc =
      match lbl.pld_runtime_name with
      | Some {loc} -> loc
      | None -> lbl.pld_name.loc
    in
    Some {txt = js_name lbl; loc}

let find_duplicated_label (lbls : Types.label_declaration list) =
  let declared_name (lbl : Types.label_declaration) = Ident.name lbl.ld_id in
  match find_collision ~declared_name ~js_name:property_name lbls with
  | None -> None
  | Some (Same_declared_name lbl) -> Some (declared_name lbl)
  | Some (Same_js_name lbl) -> Some (property_name lbl)
