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

(** Define type t used in JS IR to collect some meta data 
    for a function,like its closures, etc 
*)

type t

val make : ?immutable_mask:bool array -> int -> t

val no_tailcall : t -> bool list

val set_unbounded : t -> Set_ident.t -> unit

val mark_unused : t -> int -> unit

val get_unused : t -> int -> bool

val get_unbounded : t -> Set_ident.t

val mark_forwards_to_uninitialized : t -> unit

val forwards_to_uninitialized : t -> bool
(** The function only calls a variable that may not be initialized yet where
    the function is created, so it must not be replaced by that variable. Set by
    {!Js_pass_scope}. *)
