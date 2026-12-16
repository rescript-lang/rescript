(**************************************************************************)
(*                                                                        *)
(*                                 OCaml                                  *)
(*                                                                        *)
(*                      Pierre Chambart, OCamlPro                         *)
(*                                                                        *)
(*   Copyright 2015 Institut National de Recherche en Informatique et     *)
(*     en Automatique.                                                    *)
(*                                                                        *)
(*   All rights reserved.  This file is distributed under the terms of    *)
(*   the GNU Lesser General Public License version 2.1, with the          *)
(*   special exception on linking described in the file LICENSE.          *)
(*                                                                        *)
(**************************************************************************)

val check_attribute : Typedtree.expression -> Parsetree.attribute -> unit

val get_tailcall : Typedtree.expression -> Tailcall_check.t option

val check_attribute_on_module :
  Typedtree.module_expr -> Parsetree.attribute -> unit

val add_inline_attribute :
  Lambda.t -> Location.t -> Parsetree.attributes -> Lambda.t

val get_inline_attribute : Parsetree.attributes -> Lambda.inline_attribute
