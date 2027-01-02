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

(* How a record field is named at run time. *)

val declaration_name : Types.label_declaration -> string

val property_name : Types.label_declaration -> string
(** The name of the field's property in the generated JavaScript:
    {!declaration_name}, but without the quotes that an identifier that starts
    with an uppercase letter keeps, as in [\"Name"] *)

val is_array : Types.label_declaration list -> bool
(** Whether the fields have the runtime names ["0"], ["1"], ... in declaration
    order, so the record is represented as a JavaScript array. *)

val extra_as_attribute : Parsetree.label_declaration -> Location.t option
(** The location of a second [@as] naming the field, which is one too many. *)

val check_duplicated_labels :
  Parsetree.label_declaration list -> string Asttypes.loc option
(** The first field with the declared name of an earlier one. If there is none,
    the first field with the JavaScript name of an earlier one. Skips type
    spreads, whose fields aren't known yet. *)

val find_duplicated_label : Types.label_declaration list -> string option
(** The same check for the fields a record has after its type spreads are
    expanded. Gives the name that two fields share. *)
