(**************************************************************************)
(*                                                                        *)
(*                                 OCaml                                  *)
(*                                                                        *)
(*                         Alain Frisch, LexiFi                           *)
(*                                                                        *)
(*   Copyright 2012 Institut National de Recherche en Informatique et     *)
(*     en Automatique.                                                    *)
(*                                                                        *)
(*   All rights reserved.  This file is distributed under the terms of    *)
(*   the GNU Lesser General Public License version 2.1, with the          *)
(*   special exception on linking described in the file LICENSE.          *)
(*                                                                        *)
(**************************************************************************)

(* Support for some of the builtin attributes:

   deprecated
   error
   ppwarning
   warning
   warnerror
   warn_on_literal_pattern
   immediate
   unboxed
*)

val check_deprecated :
  ?deprecated_context:Cmt_utils.deprecated_used_context ->
  Location.t ->
  Parsetree.attributes ->
  string ->
  unit
val check_deprecated_inclusion :
  def:Location.t ->
  use:Location.t ->
  Location.t ->
  Parsetree.attributes ->
  Parsetree.attributes ->
  string ->
  unit
val deprecated_of_attrs : Parsetree.attributes -> string option

val deprecated_of_attrs_with_migrate :
  Parsetree.attributes ->
  (string * Parsetree.expression option * Parsetree.expression option) option
(** The message and migration templates of a [@deprecated] attribute *)

val deprecated_attributes : Parsetree.attributes -> Parsetree.attributes
(** The [deprecated] attributes in a list *)

val deprecated_of_sig : Parsetree.signature -> string option
val deprecated_of_str : Parsetree.structure -> string option

val error_of_extension : Parsetree.extension -> Loc_report.error

val uninterpreted_extension : loc:Location.t -> string -> Loc_report.error
(** The error for an extension that nothing interpreted. *)

val warning_attribute : Parsetree.attribute -> unit
(** Apply the warning settings of a [@warning] or [@warnerror] attribute, and
    report a malformed payload and a [@ppwarning]. Other attributes are
    ignored. Each attribute is reported once, by the type checker; other
    passes over it use [replay_warning_attribute]. *)

val replay_warning_attribute : Parsetree.attribute -> unit
(** Apply the warning settings of an attribute that has been or will be
    reported elsewhere, without reporting anything. *)

val warning_scope : Parsetree.attributes -> (unit -> 'a) -> 'a
(** Run a function in a new scope for warning settings: the warning state is
    restored when it returns. The attributes are applied with
    [warning_attribute] first. The list is applied from its end. *)

val replay_warning_scope : Parsetree.attributes -> (unit -> 'a) -> 'a
(** Like [warning_scope], but applies the attributes with
    [replay_warning_attribute]: for a scope entered again for attributes that
    another scope reports, such as a later pass over the same node. *)

val warn_on_literal_pattern : Parsetree.attributes -> bool

val immediate : Parsetree.attributes -> bool

val has_unboxed : Parsetree.attributes -> bool
