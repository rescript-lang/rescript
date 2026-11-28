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

(** Scope type to improve identifier name printing
    Defines scope type [t], so that the pretty printer would 
    print more beautiful code:     
    print [identifer] instead of [identifier$1234] 
    when it can
*)

type t

val empty : t

val reserve : t -> Set_string.t -> t
(** [reserve cxt names] keeps generated [$N] suffixes from producing any of
    [names], the raw JS names (globals, externals) the program refers to. *)

val print : Format.formatter -> t -> unit

val sub_scope : t -> Set_ident.t -> t

val merge : t -> Set_ident.t -> t

val str_of_ident : t -> Ident.t -> string * t

val ident : t -> Ext_pp.t -> Ident.t -> t

val printer_ident : t -> Ext_pp.t -> Ident.t -> t
(** [printer_ident cxt f id] prints the declaration of [id], a binding the
    printer introduces itself, like {!ident}. [Js_pass_external_shadow] never
    saw such a binding, so a raw JS name in its scope still refers to the
    global: [id] gets a name that is none of the reserved raw names. *)
