(* Copyright (C) 2015 - 2016 Bloomberg Finance L.P.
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

(** Compiles the labelled arguments of an object-creating external to a JS
    object literal. *)

val hold_obj_args :
  order_matters:(J.expression -> J.expression -> bool) ->
  External_arg_spec.obj_params ->
  (J.block * J.expression) list ->
  (J.block * J.expression) list
(** {!Lam_compile_external_call.hold_arg} for the compiled arguments of an
    object-creating external. An optional argument whose presence is not
    known is also bound to a temporary when evaluating it after the object
    literal, as {!assemble_obj_args} does, could change a value or the order
    of effects. [order_matters a b] tells whether evaluating [a] and [b] in
    the other order can change a value or the order of effects. *)

val assemble_obj_args :
  External_arg_spec.obj_params -> J.expression list -> J.block * J.expression
(* It returns a block in cases we need set the property dynamically: we need
   create a place holder assignment first and then set it accordingly
*)
