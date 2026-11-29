(* Copyright (C) 2015 - 2016 Bloomberg Finance L.P.
 * Copyright (C) 2017 -  Hongbo Zhang, Authors of ReScript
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

val local_external_apply :
  Location.t ->
  pval_prim:string ->
  pval_type:Parsetree.core_type ->
  Parsetree.expression list ->
  Parsetree.expression_desc
(**
   [local_module loc ~pval_prim ~pval_type args]
   generate such code 
   {[
     let module J = struct 
       external unsafe_expr : pval_type = pval_prim 
     end in 
     J.unsafe_expr args
   ]}
*)

val inline_const_of_expression :
  Parsetree.expression -> External_ffi_types.inline_const option
(** The constant an [@inline] literal denotes, if it is one an [@inline]
    value can carry *)

val inline_const_of_attributes :
  Parsetree.attributes ->
  (Parsetree.attribute * External_ffi_types.inline_const) option
(** The [@inline] attribute and constant of a signature's
    [@inline(constant) let x: t] *)

val inline_const_literal :
  Asttypes.rec_flag ->
  Parsetree.value_binding list ->
  Parsetree.expression option
(** The right-hand side of a structure item shaped like an [@inline] constant,
    [@inline let x = e] or [@inline let x: t = e], whether or not [e] is a
    constant. A recursive binding, a pattern, or a [type a.] or ['a.]
    annotation is an ordinary [let]. *)

val inline_const_of_binding :
  Asttypes.rec_flag ->
  Parsetree.value_binding list ->
  (Parsetree.value_description
  * (Parsetree.attribute * External_ffi_types.inline_const))
  option
(** For a structure's [@inline let x = constant] or
    [@inline let x: t = constant], the declaration to type, with the
    annotation or else the literal's type, and the [@inline] attribute and
    constant. A recursive binding, a [type a.] or ['a.] annotation, or one
    with a pattern or a value that is not a constant, is an ordinary [let]. *)
