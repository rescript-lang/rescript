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

type iterator = Ast_iterator.iterator

val leading_attributes_of_structure :
  Parsetree.structure -> Parsetree.attributes
(** The floating attributes at the start of a structure, in source order *)

val leading_attributes_of_signature :
  Parsetree.signature -> Parsetree.attributes
(** The floating attributes at the start of a signature, in source order *)

(** Run [Ast_checks.iterator] over a file after its PPXes. It skips FFI
    externals, which the type checker checks in their resolved form. *)

val emit_external_warnings_on_structure : Parsetree.structure -> unit

val emit_external_warnings_on_signature : Parsetree.signature -> unit

val check_removed_ocaml_spellings_on_structure : Parsetree.structure -> unit
(** Reject the [ocaml.]-prefixed builtin attributes and extensions that are no
    longer supported. Run on source before external PPXs see it. *)

val check_removed_ocaml_spellings_on_signature : Parsetree.signature -> unit
