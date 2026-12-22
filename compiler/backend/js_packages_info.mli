(* Copyright (C) 2017 - Hongbo Zhang, Authors of ReScript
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

type module_system = Ext_module_system.t

val runtime_dir_of_module_system : module_system -> string

val runtime_package_path : module_system -> string -> string

type package_info = {module_system: module_system; path: string; suffix: string}

type t

val runtime_package_specs : t

val is_runtime_package : t -> bool

val same_package_by_name : t -> t -> bool

val iter : t -> (package_info -> unit) -> unit

val map : t -> (package_info -> 'a) -> 'a list

val empty : t

val from_name : string -> t

val is_empty : t -> bool

val without_import_suffix : t -> t
(** Preserve the output locations and formats, but resolve imports without a suffix. *)

val name : t -> string option
(** The name of a package other than the runtime *)

val file_path :
  t ->
  source_dir:string option ->
  module_system ->
  Variant_runtime.Instance.file ->
  string
(** The path that an output of a file of the package [t] imports a file of
    another package by, [source_dir] being the directory of the importing
    file from its package root, spelled as the output directories of [t]
    spell it. The file is beside the output of its own
    directory, which every package of a build writes to the same place: with
    ["lib/js/src/app"] the output directory of ["src/app"],
    ["shapes/lib/js/src/shapes/shapes.js"]. Without both directories it is
    beside the sources, ["shapes/src/shapes/shapes.js"]. *)

val add_npm_package_path : t -> string -> t
(** used by command line option 
    e.g [-bs-package-output commonjs:xx/path]
*)

type package_found_info = {
  rel_path: string;
  pkg_rel_path: string;
  suffix: string;
}

type info_query =
  | Package_script
  | Package_not_found
  | Package_found of package_found_info

val query_package_infos : t -> module_system -> info_query
(** Note here we compare the package info by order
    in theory, we can compare it by set semantics
*)
