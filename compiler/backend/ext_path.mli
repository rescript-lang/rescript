(* Copyright (C) 2017 Authors of ReScript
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

type t

val node_rebase_file : from:string -> to_:string -> string -> string
(* val node_rebase_file : from:string -> to_:string -> string -> string *)

val node_path_from_dir : dir:string -> string -> string
(** [node_path_from_dir ~dir relative] is the import path of the file at
    [relative], a path written in a file of the directory with the import
    path [dir]: ["./shapes.js"] from ["../shapes"] is
    ["../shapes/shapes.js"]. Both use ["/"]. *)

val absolute_cwd_path : string -> string

val get_project_root : unit -> string option

val set_project_root : string -> unit
(** Populated by [-bs-project-root] for the current compiler request. Must be
    set before [package_dir ()] is called; the compiler does not locate
    [rescript.json] on its own. *)

val package_dir : unit -> string
(** Returns the package root directory. Fails if [project_root] is unset. *)
