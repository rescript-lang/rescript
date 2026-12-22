(* Copyright (C) 2017 Hongbo Zhang, Authors of ReScript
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

[@@@warning "+9"]

type module_system = Ext_module_system.t
(* ignore node_modules, just calcluating relative path *)

(* ocamlopt could not optimize such simple case..*)
let compatible (dep : module_system) (query : module_system) =
  match query with
  | Commonjs -> dep = Commonjs
  | Esmodule -> dep = Esmodule
(* As a dependency Leaf Node, it is the same either [global] or [not] *)

type package_info = {module_system: module_system; path: string; suffix: string}

type package_name = Pkg_empty | Pkg_runtime | Pkg_normal of string

let ( // ) = Filename.concat

(* We keep the dir names "js" and "es6" (instead of "commonjs" and "esmodule") for compatibility. *)
let runtime_dir_of_module_system (ms : module_system) =
  match ms with
  | Commonjs -> "js"
  | Esmodule -> "es6"

let runtime_package_path (ms : module_system) js_file =
  Runtime_package.name // "lib" // runtime_dir_of_module_system ms // js_file

type t = {name: package_name; module_systems: package_info list}

let runtime_package_specs : t = {name = Pkg_runtime; module_systems = []}

let same_package_by_name (x : t) (y : t) =
  match x.name with
  | Pkg_empty -> y.name = Pkg_empty
  | Pkg_runtime -> y.name = Pkg_runtime
  | Pkg_normal s -> (
    match y.name with
    | Pkg_normal y -> s = y
    | Pkg_empty | Pkg_runtime -> false)

let is_runtime_package (x : t) = x.name = Pkg_runtime

let iter (x : t) cb = List.iter cb x.module_systems

let map (x : t) cb = List.map cb x.module_systems

(* let equal (x : t) ({name; module_systems}) =
    x.name = name &&
    Ext_list.for_all2_no_exn
      x.module_systems module_systems
      (fun (a0,a1) (b0,b1) -> a0 = b0 && a1 = b1) *)

(* we don't want force people to use package *)

(** 
   TODO: not allowing user to provide such specific package name 
   For empty package, [-bs-package-output] does not make sense
   it is only allowed to generate commonjs file in the same directory
*)
let empty : t = {name = Pkg_empty; module_systems = []}

let from_name (name : string) : t =
  {name = Pkg_normal name; module_systems = []}

let is_empty (x : t) = x.name = Pkg_empty

let module_system_of_string package_name : module_system option =
  match package_name with
  | "commonjs" -> Some Commonjs
  | "esmodule" -> Some Esmodule
  | _ -> None

type package_found_info = {
  rel_path: string;
  pkg_rel_path: string;
  suffix: string;
}

type info_query =
  | Package_script
  | Package_not_found
  | Package_found of package_found_info

(* Note that package-name has to be exactly the same as
   npm package name, otherwise the path resolution will be wrong *)
let query_package_infos ({name; module_systems} : t)
    (module_system : module_system) : info_query =
  match name with
  | Pkg_empty -> Package_script
  | Pkg_normal name -> (
    match
      List.find_opt
        (fun k -> compatible k.module_system module_system)
        module_systems
    with
    | Some k ->
      let rel_path = k.path in
      let pkg_rel_path = name // rel_path in
      Package_found {rel_path; pkg_rel_path; suffix = k.suffix}
    | None -> Package_not_found)
  | Pkg_runtime -> (
    (*FIXME: [compatible] seems not correct *)
    match
      List.find_opt
        (fun k -> compatible k.module_system module_system)
        module_systems
    with
    | Some k ->
      let rel_path = k.path in
      let pkg_rel_path = Runtime_package.name // rel_path in
      Package_found {rel_path; pkg_rel_path; suffix = k.suffix}
    | None -> Package_not_found)

let without_import_suffix spec =
  {
    spec with
    module_systems =
      List.map
        (fun (info : package_info) -> {info with suffix = ""})
        spec.module_systems;
  }

let name (packages_info : t) =
  match packages_info.name with
  | Pkg_normal name -> Some name
  | Pkg_empty | Pkg_runtime -> None

(* The directories of an output directory that are not those of the source
   directory it is the output of: "lib/js" for "lib/js/src/app" and
   "src/app" *)
let output_root ~source_dir output_dir =
  let rev_names dir =
    List.rev
      (List.filter
         (fun name -> name <> "" && name <> Filename.current_dir_name)
         (String.split_on_char '/'
            (if Ext_sys.is_windows_or_cygwin then
               Ext_string.replace_backward_slash dir
             else dir)))
  in
  let rec above rev_output rev_source =
    match (rev_output, rev_source) with
    | _, [] -> List.rev rev_output
    | name :: rev_output, source_name :: rev_source when name = source_name ->
      above rev_output rev_source
    | _ -> []
  in
  above (rev_names output_dir) (rev_names source_dir)

let file_path (current : t) ~source_dir (module_system : module_system)
    ({package; path} : Variant_runtime.Instance.file) =
  let root =
    match (source_dir, query_package_infos current module_system) with
    | Some source_dir, Package_found {rel_path; _} ->
      output_root ~source_dir rel_path
    | _ -> []
  in
  String.concat "/" ((package :: root) @ [path])

let add_npm_package_path (packages_info : t) (s : string) : t =
  if is_empty packages_info then
    Bsc_args.bad_arg "Set package name first using -bs-package-name"
  else
    let handle_module_system module_system =
      match module_system_of_string module_system with
      | Some x -> x
      | None -> Bsc_args.bad_arg ("invalid module system " ^ module_system)
    in
    let m =
      match Ext_string.split ~keep_empty:true s ':' with
      | [path] -> {module_system = Esmodule; path; suffix = Literals.suffix_js}
      | [module_system; path] ->
        {
          module_system = handle_module_system module_system;
          path;
          suffix = Literals.suffix_js;
        }
      | [module_system; path; suffix] ->
        {module_system = handle_module_system module_system; path; suffix}
      | _ -> Bsc_args.bad_arg ("invalid npm package path: " ^ s)
    in
    {packages_info with module_systems = m :: packages_info.module_systems}
