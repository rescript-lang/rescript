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

(** A utility module used when destructuring parsetree attributes, used for 
    compiling FFI attributes and built-in ppx  *)

type t = Parsetree.payload

type lid = string Asttypes.loc

type action = lid * Parsetree.expression option

val unwrap_braces : Parsetree.expression -> Parsetree.expression
(** Ignore explicit brace wrappers when interpreting an attribute payload. *)

val unwrap_payload_expression : t -> t
(** Unwrap the single expression in a payload while retaining its metadata. *)

val semantic_string_of_expression : Parsetree.expression -> string option
(** Return the decoded value when the expression is an ordinary string or a
    non-interpolated backquoted string. *)

val record_fields_of_payload :
  t -> Parsetree.expression Parsetree.record_element list
(** The fields of a payload that is a record without a spread, or [[]] *)

val jsx_config_module : t -> string Location.loc option
(** The [module_] of the payload of a [@jsxConfig] attribute *)

val jsx_config_elements : t -> string Location.loc option
(** The [elements] of the payload of a [@jsxConfig] attribute *)

val string_literal_of_payload : t -> String_literal.string_literal option
(** Return the string payload of an attribute that denotes a name, keeping its
    source spelling. A backquoted payload is given canonical quoted spelling,
    since it is the same name written differently. *)

val semantic_string_of_payload : t -> string option
(** Return the decoded value of an ordinary or non-interpolated backquoted string.
    Other prefixed literals, such as [json], are not semantic strings. *)

val is_single_int : t -> int option

val constructor_tag_of_payload : t -> Parsetree.constructor_tag option
(** The literal denoted by a valid variant-constructor [@as] payload. *)

val assert_strings : Location.t -> t -> string list

(** as a record or empty 
    it will accept 

    {[ [@@@config ]]}
    or 
    {[ [@@@config no_export ] ]}
    or 
    {[ [@@@config { property  .. } ]]}    
    Note that we only 
    {[
      { flat_property}
    ]}
    below  is not allowed 
    {[
      {M.flat_property}
    ]}
*)

val ident_or_record_as_config : Location.t -> t -> action list

(** Why the properties of a [@scope] cannot be read. [fix] is a [@scope] that
    JavaScript can read, through the same properties, each its own string. *)
type scope_error =
  | Scope_not_strings  (** not a string or a tuple of strings *)
  | Scope_global_not_identifier of {global: string; fix: string list}
      (** the global the properties start at is not an identifier *)
  | Scope_global_keyword of {global: string; fix: string list}
      (** the global the properties start at is named like a keyword *)
  | Scope_path_not_identifiers of {path: string; fix: string list}
      (** the first property is a path, such as "a.b", with a property that is
          not an identifier *)

val scopes_of_payload : t -> string list option
(** The properties of the payload of a [@scope], such as ["THREE"] or
    [("lib", "shapes")], that the value of an external or the class of an
    [@instanceOf] type is read through: a string or a tuple of strings. *)

val global_scope_error : ?next:string -> string list -> scope_error option
(** Why JavaScript cannot read [scopes], properties of a [@scope], when the
    first one is a global, which the JavaScript output names as is. It must be
    an identifier, or a path of identifiers such as ["window.location"], that
    does not start with a keyword unless that keyword is an expression, such
    as [this] or [null] (see {!Js_reserved_map.is_js_value_keyword}), or the
    keyword of [import.meta] or [new.target]. [next] is the property read
    after the last one, such as the name of an external. The other properties
    are read with a computed access where they need one, so they may be any
    string. *)

val assert_bool_lit : Parsetree.expression -> bool

val empty : t
