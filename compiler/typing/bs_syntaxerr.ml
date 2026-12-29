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

type error =
  | Duplicated_bs_deriving
  | Conflict_attributes of string list
  | Expect_int_literal
  | Expect_string_literal
  | Expect_int_or_string_or_json_literal
  | Invalid_underscore_type_in_external
  | Invalid_bs_string_type
  | Invalid_bs_int_type
  | Invalid_bs_unwrap_type
  | Conflict_ffi_attribute of string
  | Illegal_attribute
  | Invalid_scope of Ast_payload.scope_error
  | External_global_keyword of {
      global: string;
      scopes: string list;
      name: string;
    }
  (* we still rqeuire users to have explicit annotation to avoid
     {[ (((int -> int) -> int) -> int )]}
  *)
  | Not_supported_directive_in_bs_return
  | Expect_opt_in_bs_return_to_opt
  | Misplaced_label_syntax
  | Optional_in_uncurried_bs_attribute
  | Bs_this_simple_pattern
  | Experimental_feature_not_enabled of Experimental_features.feature
  | LetUnwrap_not_supported_in_position of [`Toplevel | `Unsupported_type]

(* A [@scope] attribute whose payload is [properties] *)
let scope_example properties =
  let quoted =
    List.map
      (fun property -> "\"" ^ String_literal.encode_js_string property ^ "\"")
      properties
  in
  Printf.sprintf
    (match quoted with
    | [_] -> "@scope(%s)"
    | _ -> "@scope((%s))")
    (String.concat ", " quoted)

let pp_error fmt err =
  Format.pp_print_string fmt
    (match err with
    | Misplaced_label_syntax -> "Label syntax is not supported in this position"
    (*
    let fn x = ((##) x ~hi)  ~lo:1 ~hi:2 
    *)
    | Optional_in_uncurried_bs_attribute ->
      "Uncurried function doesn't support optional arguments yet"
    | Expect_opt_in_bs_return_to_opt ->
      "This @return directive requires the external's return type to be an \
       option, e.g. `option<int>`."
    | Not_supported_directive_in_bs_return ->
      "Unsupported @return directive. Supported directives are `null_to_opt`, \
       `null_undefined_to_opt` (or `nullable`), and `identity`."
    | Illegal_attribute -> "Illegal attributes"
    | Invalid_scope Scope_not_strings ->
      "@scope on an external expects the properties its value is read through, \
       such as @scope(\"document\") or @scope((\"window\", \"location\"))."
    | Invalid_scope (Scope_global_not_identifier {global; fix}) ->
      Printf.sprintf
        "Without @module, the first property of @scope is a global, so it must \
         be an identifier, and \"%s\" is not one. To read a property of the \
         global object of that name, put \"globalThis\" first in @scope, as in \
         %s."
        (String_literal.encode_js_string global)
        (scope_example fix)
    | Invalid_scope (Scope_global_keyword {global; fix}) ->
      Printf.sprintf
        "Without @module, the first property of @scope is a global, which \
         cannot be named like the keyword \"%s\". To read a property of the \
         global object of that name, put \"globalThis\" first in @scope, as in \
         %s."
        global (scope_example fix)
    | Invalid_scope (Scope_path_not_identifiers {path; fix}) ->
      Printf.sprintf
        "Without @module, the first property of @scope is a global, so a path \
         in it must join identifiers with dots, such as \"window.location\", \
         and \"%s\" does not. Give each property its own string in @scope \
         instead, as in %s."
        (String_literal.encode_js_string path)
        (scope_example fix)
    | External_global_keyword {global; scopes; name} ->
      Printf.sprintf
        "Without @module and @scope, the name of this external is a global, \
         which cannot be named like the keyword \"%s\". To read a property of \
         the global object of that name, write %s external ... = \"%s\"."
        global (scope_example scopes) name
    | Duplicated_bs_deriving ->
      "Duplicate @deriving attribute; a type can only have one."
    | Conflict_attributes names ->
      Printf.sprintf
        "Conflicting attributes: %s cannot be combined; use only one."
        (String.concat ", " (List.map (fun n -> "@" ^ n) names))
    | Expect_string_literal -> "Expected a string literal."
    | Expect_int_literal ->
      "The @as payload on an @int variant must be an integer literal, e.g. \
       @as(42)."
    | Expect_int_or_string_or_json_literal ->
      "The @as payload must be an integer, string, or JSON literal."
    | Invalid_underscore_type_in_external ->
      "_ is not allowed in combination with external optional type"
    | Invalid_bs_string_type -> "Not a valid type for @string"
    | Invalid_bs_int_type -> "Not a valid type for @int"
    | Invalid_bs_unwrap_type ->
      "Not a valid type for @unwrap. Type must be an inline variant (closed), \
       and\n\
       each constructor must have an argument."
    | Conflict_ffi_attribute str -> "Conflicting attributes: " ^ str
    | Bs_this_simple_pattern ->
      "@this expects its first parameter to be a simple variable (or `_`)."
    | Experimental_feature_not_enabled feature ->
      Printf.sprintf
        "Experimental feature not enabled: %s. Enable it by setting \"%s\" to \
         true under \"experimental-features\" in rescript.json."
        (Experimental_features.to_string feature)
        (Experimental_features.to_string feature)
    | LetUnwrap_not_supported_in_position hint -> (
      match hint with
      | `Toplevel -> "`let?` is not allowed for top-level bindings."
      | `Unsupported_type ->
        "`let?` is only supported in let bindings targeting the `result` or \
         `option` type."))

type exn += Error of Location.t * error

let () =
  Loc_report.register_error_of_exn (function
    | Error (loc, err) -> Some (Loc_report.error_of_printer loc pp_error err)
    | _ -> None)

let err loc error = raise (Error (loc, error))

let optional_err loc (lbl : Asttypes.arg_label) =
  match lbl with
  | Optional _ -> raise (Error (loc, Optional_in_uncurried_bs_attribute))
  | _ -> ()

let err_if_label loc (lbl : Asttypes.arg_label) =
  if lbl <> Nolabel then raise (Error (loc, Misplaced_label_syntax))
