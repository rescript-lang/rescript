(* Copyright (C) Hongbo Zhang, 2017 Authors of ReScript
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

val set_package_name : string -> unit

val make_runtime : unit -> unit

val set_package_map : string -> unit

val get_packages_info : unit -> Js_packages_info.t

val update_npm_package_path : string -> unit

val set_source_dir : string -> unit
(** The directory of the file being compiled, from the root of its package *)

val get_source_dir : unit -> string option
(** With "." and ".." resolved, as the files of classes are *)

val get_source_dir_as_passed : unit -> string option
(** As the build system passes it, in the spelling it gives the output
    directories of the source too, which [Js_packages_info.file_path]
    compares it with *)
