(**************************************************************************)
(*                                                                        *)
(*                                 OCaml                                  *)
(*                                                                        *)
(*             Xavier Leroy, projet Cristal, INRIA Rocquencourt           *)
(*                                                                        *)
(*   Copyright 1998 Institut National de Recherche en Informatique et     *)
(*     en Automatique.                                                    *)
(*                                                                        *)
(*   All rights reserved.  This file is distributed under the terms of    *)
(*   the GNU Lesser General Public License version 2.1, with the          *)
(*   special exception on linking described in the file LICENSE.          *)
(*                                                                        *)
(**************************************************************************)

(* Auxiliaries for type-based optimizations, e.g. array kinds *)

val is_function_type :
  Env.t -> Types.type_expr -> (Types.type_expr * Types.type_expr) option
val is_base_type : Env.t -> Types.type_expr -> Path.t -> bool

val maybe_pointer_type : Env.t -> Types.type_expr -> Lambda.immediate_or_pointer

val js_operators_order_constants : Env.t -> Types.type_expr -> bool
(** Whether [<] and [>] of JavaScript order any two different values of a type
    whose values are all constants. They order strings among themselves, and
    numbers, bigints, [null] (as 0) and booleans (as 0 and 1) by their numeric
    values. So they don't order [undefined] and [1], ["a"] and [1], or [null]
    and [0]: neither is less than the other. False for strings mixed with other
    constants, even for ["1"] and [2], which JavaScript orders as numbers, and
    for an abstract type, whose constants are not known. *)

val type_cannot_contain_undefined : Types.type_expr -> Env.t -> bool

(** Whether a type is an abstract type whose representation the compiler
    does not see, one that stands for another type (a functor parameter's or
    a locally abstract type), or neither *)
type abstractness = Opaque | Stands_for_another | Not_abstract

val abstractness : Env.t -> Types.type_expr -> abstractness

(** Whether a type can hold [undefined]: it cannot, the compiler does not see
    its representation, it stands for another type (a functor parameter's or
    a locally abstract type), or it can *)
type undefinedness =
  | Cannot_be_undefined
  | Unseen
  | Stands_for_another
  | Can_be_undefined

val undefinedness : Env.t -> Types.type_expr -> undefinedness
