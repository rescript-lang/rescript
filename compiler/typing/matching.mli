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

(* Compilation of pattern-matching *)

open Typedtree

(* A case's right-hand side. The guard is kept apart from the body until the
   match compiler knows what it falls through to; it is not encoded as a term
   to be recognized by shape later. *)
type action

val unguarded :
  ?loc:Lambda.branch_loc ->
  ?inline_const_units:Ident.t list ->
  Lambda.t ->
  action
(** [inline_const_units] is what {!Inline_const_units.collect} returned for
    the right-hand side, and for the guard of a {!guarded} one. The match
    compiler adds them if it keeps the case. *)

val guarded :
  ?loc:Lambda.branch_loc ->
  ?inline_const_units:Ident.t list ->
  guard:Lambda.t ->
  ?guard_loc:Location.t ->
  Lambda.t ->
  action

(* Entry points to match compiler *)
val for_function :
  Location.t ->
  int ref option ->
  Lambda.t ->
  (pattern * action) list ->
  partial ->
  Lambda.t
val for_trywith : Location.t -> Lambda.t -> (pattern * action) list -> Lambda.t
val for_let : Location.t -> Lambda.t -> pattern -> Lambda.t -> Lambda.t
val for_multiple_match :
  Location.t -> Lambda.t list -> (pattern * action) list -> partial -> Lambda.t

exception Cannot_flatten
