(* Copyright (C) 2015-2016 Bloomberg Finance L.P.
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

type t = Parsetree.payload

let unwrap_braces = Ast_helper.Payload.unwrap_braces
let unwrap_payload_expression = Ast_helper.Payload.unwrap_expression

let semantic_string_of_expression (expression : Parsetree.expression) =
  match unwrap_braces expression with
  | {pexp_desc = Pexp_constant (Pconst_string payload); _} ->
    Some (String_literal.string_semantic payload)
  | {
   pexp_desc = Pexp_template {source_segments = [source]; values = []};
   pexp_loc;
  } -> (
    match String_literal.decode_js_template_escapes source.txt with
    | Some semantic -> Some semantic
    | None ->
      Loc_report.raise_errorf ~loc:pexp_loc "Invalid string escape sequence")
  | _ -> None

let record_fields_of_payload payload =
  match unwrap_payload_expression payload with
  | Parsetree.PStr
      ({
         pstr_desc =
           Pstr_eval ({pexp_desc = Pexp_record (record_fields, None)}, _);
       }
      :: _) ->
    record_fields
  | _ -> []

let jsx_config_string key payload =
  List.find_map
    (fun ({lid; x = expression} : Parsetree.expression Parsetree.record_element)
       ->
      match lid.txt with
      | Longident.Lident name when name = key ->
        Option.map
          (fun value -> Location.mkloc value expression.pexp_loc)
          (semantic_string_of_expression expression)
      | _ -> None)
    (record_fields_of_payload payload)

let jsx_config_module = jsx_config_string "module_"
let jsx_config_elements = jsx_config_string "elements"

let string_literal_of_expression (expression : Parsetree.expression) =
  match unwrap_braces expression with
  | {pexp_desc = Pexp_constant (Pconst_string payload); _} -> Some payload
  | {
   pexp_desc = Pexp_template {source_segments = [source]; values = []};
   pexp_loc;
  } -> (
    match String_literal.decode_js_template_escapes source.txt with
    | Some semantic -> Some (String_literal.string_from_semantic semantic)
    | None ->
      Loc_report.raise_errorf ~loc:pexp_loc "Invalid string escape sequence")
  | _ -> None

let string_literal_of_payload (x : t) =
  match x with
  | PStr [{pstr_desc = Pstr_eval (expression, _); _}] ->
    string_literal_of_expression expression
  | _ -> None

let semantic_string_of_payload (x : t) =
  match x with
  | PStr [{pstr_desc = Pstr_eval (expression, _); _}] ->
    semantic_string_of_expression expression
  | _ -> None

(* The string case reports an invalid escape; the other literals come from
   the non-raising reader that Ast_helper uses. *)
let constructor_tag_of_payload payload =
  match string_literal_of_payload payload with
  | Some s -> Some (Parsetree.Pct_string s)
  | None -> Ast_helper.Payload.constructor_tag payload

let is_single_int payload =
  match Ast_helper.Payload.constructor_tag payload with
  | Some (Pct_int i) -> Some (int_of_string i)
  | _ -> None

type lid = string Asttypes.loc

type action = lid * Parsetree.expression option
(** None means punning is hit 
    {[ { x } ]}
    otherwise it comes with a payload 
    {[ { x = exp }]}
*)

(** Report to the user, as a warning, that the bs-attribute parser is bailing out. (This is to allow
    external ppx, like ppx_deriving, to pick up where the builtin ppx leave off.) *)
let unrecognized_config_record loc text =
  Loc_report.prerr_warning loc (Warnings.Bs_derive_warning text)

let ident_or_record_as_config loc (x : t) :
    (string Location.loc * Parsetree.expression option) list =
  match unwrap_payload_expression x with
  | PStr
      [
        {
          pstr_desc =
            Pstr_eval
              ( {pexp_desc = Pexp_record (label_exprs, with_obj); pexp_loc = loc},
                _ );
          _;
        };
      ] -> (
    match with_obj with
    | None ->
      label_exprs
      |> List.map (fun (u : Parsetree.expression Parsetree.record_element) ->
          match u with
          | {
           lid = {txt = Lident name; loc};
           x = {Parsetree.pexp_desc = Pexp_ident {txt = Lident name2}};
          }
            when name2 = name ->
            ({Asttypes.txt = name; loc}, None)
          | {lid = {txt = Lident name; loc}; x = y} ->
            ({Asttypes.txt = name; loc}, Some y)
          | _ -> Loc_report.raise_errorf ~loc "Qualified label is not allowed")
    | Some _ ->
      unrecognized_config_record loc "`with` is not supported, discarding";
      [])
  | PStr
      [
        {
          pstr_desc =
            Pstr_eval
              ({pexp_desc = Pexp_ident {loc = lloc; txt = Lident txt}}, _);
        };
      ] ->
    [({Asttypes.txt; loc = lloc}, None)]
  | PStr [] -> []
  | _ ->
    unrecognized_config_record loc "invalid attribute config-record, ignoring";
    []

let assert_strings loc (x : t) : string list =
  let exception Not_str in
  let semantic_string expression =
    match semantic_string_of_expression expression with
    | Some semantic -> semantic
    | None -> raise Not_str
  in
  match unwrap_payload_expression x with
  | PStr
      [
        {
          pstr_desc = Pstr_eval ({pexp_desc = Pexp_tuple strs; _}, _);
          pstr_loc = loc;
          _;
        };
      ] -> (
    try List.map semantic_string strs
    with Not_str -> Loc_report.raise_errorf ~loc "expect string tuple list")
  | PStr [{pstr_desc = Pstr_eval (expression, _); _}] -> (
    try [semantic_string expression]
    with Not_str -> Loc_report.raise_errorf ~loc "expect string tuple list")
  | PStr [] -> []
  | PSig _ | PStr _ | PTyp _ | PPat _ ->
    Loc_report.raise_errorf ~loc "expect string tuple list"

type scope_error =
  | Scope_not_strings
  | Scope_global_not_identifier of {global: string; fix: string list}
  | Scope_global_keyword of {global: string; fix: string list}
  | Scope_path_not_identifiers of {path: string; fix: string list}

let scopes_of_payload (payload : t) =
  let strings expressions =
    let strings = List.filter_map semantic_string_of_expression expressions in
    if List.length strings = List.length expressions then Some strings else None
  in
  match unwrap_payload_expression payload with
  | PStr [{pstr_desc = Pstr_eval ({pexp_desc = Pexp_tuple expressions}, _)}] ->
    strings expressions
  | PStr [{pstr_desc = Pstr_eval (expression, _)}] -> strings [expression]
  | PStr _ | PSig _ | PTyp _ | PPat _ -> None

let global_scope_error ?next scopes =
  match scopes with
  | [] -> None
  | first :: rest -> (
    (* Like the name of an external, the first property may be a path, such
       as "window.location", starting at its global *)
    let path = String.split_on_char '.' first in
    (* The same properties, each its own string *)
    let properties = path @ rest in
    match properties with
    | [] -> None
    | global :: after ->
      let next =
        match after with
        | property :: _ -> Some property
        | [] -> next
      in
      (* These meta properties start with a keyword, and are valid JavaScript:
         [import.meta] in an ES module, [new.target] in a function *)
      let meta_property =
        match (global, next) with
        | "import", Some "meta" | "new", Some "target" -> true
        | _ -> false
      in
      if not (Js_reserved_map.is_js_identifier global) then
        Some
          (Scope_global_not_identifier
             {global; fix = "globalThis" :: properties})
      else if
        Js_reserved_map.is_js_keyword global
        && (not (Js_reserved_map.is_js_value_keyword global))
        && not meta_property
      then
        Some (Scope_global_keyword {global; fix = "globalThis" :: properties})
      else if not (List.for_all Js_reserved_map.is_js_identifier path) then
        Some (Scope_path_not_identifiers {path = first; fix = properties})
      else None)

let assert_bool_lit (e : Parsetree.expression) =
  match (unwrap_braces e).pexp_desc with
  | Pexp_construct ({txt = Lident "true"}, {txt = []}) -> true
  | Pexp_construct ({txt = Lident "false"}, {txt = []}) -> false
  | _ ->
    Loc_report.raise_errorf ~loc:e.pexp_loc
      "expect `true` or `false` in this field"

let empty : t = Parsetree.PStr []
