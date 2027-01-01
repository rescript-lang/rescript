(* Copyright (C) 2015-2016 Bloomberg Finance L.P.
 * Copyright (C) 2017 - Hongbo Zhang, Authors of ReScript 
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

(** A module which provides some basic analysis over lambda expression *)

val no_side_effects : Lambda.t -> bool
(** No side effect, but it might depend on data store *)

val delay_safe : ?var:(Ident.t -> bool) -> Lambda.t -> bool
(** No side effect, and does not depend on data store: evaluating it later,
    after other code, gives the same value. No variable is assigned yet
    where it is used (checked by [Lam_check.check]). [var] supplies the
    safety of substitutions for variables, which otherwise are stable. *)

val prim_barrier : Lambda.primitive -> Lambda.t list -> bool
(** Whether a read must stay before the operation itself, excluding its arguments. *)

(** How the evaluation of a term may move with respect to other code *)
type motion =
  | Anywhere  (** no side effects, and depends on no state that may change *)
  | Reads  (** no side effects, but reads state that may change *)
  | Effects

val callee_read : Lambda.primitive -> (int * motion) option
(** Operand position and motion of an external lookup in JavaScript:
    before operand 0 for [@val]/[@new], after the receiver for [@send]
    or a scoped property/index access. *)

val motion : Lambda.t -> motion

val conflict : motion -> motion -> bool
(** Whether code of the two motions can give other results when it runs in
    the other order *)

val size_upto : limit:int -> Lambda.t -> int
(** The size of a lambda for inlining decisions if it is below [limit],
    [limit] otherwise. [limit] must be at most 1000. *)

val raw_declared : Lambda.t -> Set_string.t
(** The names that the [%%raw] programs in the term declare *)

val find_raw_declared : Set_string.t -> Lambda.t -> string option
(** [find_raw_declared declared lam] is a name in [declared], the names that the
    [%%raw] programs of a module declare, that an external called in [lam]
    reads. An external without [@module] reads a JavaScript global, or what the
    [%%raw] code of the module it is printed in declares under that name. So
    [lam] means something else in that module than in others. *)

val has_raw_code_reading_variables : Lambda.t -> bool
(** Whether the term contains raw JavaScript code that may read variables by
    name (see {!Js_raw_info.may_read_variables}). *)

val can_inline_body : Lambda.lfunction -> bool
(** Whether a call of the function can be replaced by its body, which raw code
    reading its variables by name rules out, as do [async] and directives. *)

val ok_to_inline_fun_when_app : Lambda.lfunction -> Lambda.t list -> bool

val small_inline_size : int

val exit_inline_size : int
