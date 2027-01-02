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

type env_value =
  | Ml of Js_cmj_format.cmj_load_info
  | External of Ident.t
      (** Also a js file, but this belong to third party 
      we never load runtime/*.cmj; carries the id it was first bound to
  *)

type ident_info = Js_cmj_format.keyed_cmj_value = {
  name: string;
  arity: Js_cmj_format.arity;
  persistent_closed_lambda: Lambda.t option;
}

(*
   refer: [Env.find_pers_struct]
   [ find_in_path_uncap !load_path (name ^ ".cmi")]
*)

(* Each compilation owns its module-to-env_value cache: reset in one domain
   must not erase another domain's imports while it is still compiling. *)
let cached_tbl_key =
  Request_local.new_key (fun () : env_value Lam_module_ident.Hash.t ->
      Lam_module_ident.Hash.create 31)

let cached_tbl () = Domain.DLS.get cached_tbl_key

(* Whether this compile found a module's .cmj on the load path, by module
   name, so each one is looked up once. *)
let loadable_tbl_key =
  Request_local.new_key (fun () : (string, bool) Hashtbl.t -> Hashtbl.create 7)

let loadable_tbl () = Domain.DLS.get loadable_tbl_key

let ( +> ) id value = Lam_module_ident.Hash.add (cached_tbl ()) id value

(* For each compilation we need reset to make it re-entrant *)
let reset () =
  (Js_config.current ()).no_export := false;
  (* This is needed in the playground since one no_export can make it true
     In the payground, it seems we need reset more states
  *)
  Lam_module_ident.Hash.clear (cached_tbl ());
  Hashtbl.clear (loadable_tbl ())

(** We should not provide "#moduleid" as output
    since when we print it in the end, it will 
    be escaped quite ugly
*)
let add_js_module ?import_attributes ?file
    (hint_name : External_ffi_types.module_bind_name) (module_name : string)
    default ~dynamic_import : Ident.t =
  let id =
    Ident.create
      (match hint_name with
      | Phint_name hint_name -> String.capitalize_ascii hint_name
      (* make sure the module name is capitalized
         TODO: maybe a warning if the user hint is not good
      *)
      | Phint_nothing -> Ext_modulename.js_id_name_of_hint_name module_name)
  in
  let lam_module_ident : J.module_id =
    {
      id;
      kind = External {name = module_name; default; import_attributes; file};
      dynamic_import;
    }
  in
  match Lam_module_ident.Hash.find_opt (cached_tbl ()) lam_module_ident with
  | Some (External old_id) -> old_id
  | Some (Ml _) -> assert false
  | None ->
    lam_module_ident +> External id;
    id

let cmj_table_of_module_id ~dynamic_import (module_id : Ident.t) =
  let oid = Lam_module_ident.of_ml ~dynamic_import module_id in
  match Lam_module_ident.Hash.find_opt (cached_tbl ()) oid with
  | None ->
    let cmj_load_info = Js_cmj_load.load_unit module_id.name in
    oid +> Ml cmj_load_info;
    cmj_load_info.cmj_table
  | Some (Ml {cmj_table}) -> cmj_table
  | Some (External _) -> assert false

let register_ml_module ~dynamic_import (module_id : Ident.t) : unit =
  ignore (cmj_table_of_module_id ~dynamic_import module_id)

(* Whether this compile can load a module that a stored body names: it is
   cached already, or its .cmj is on the load path. Looking it up must not
   register it, since registered modules with side effects get imported. *)
let can_load (id : Ident.t) =
  Lam_module_ident.Hash.mem (cached_tbl ())
    (Lam_module_ident.of_ml ~dynamic_import:false id)
  ||
  match Hashtbl.find_opt (loadable_tbl ()) id.name with
  | Some loadable -> loadable
  | None ->
    let loadable =
      Config_util.find_opt (id.name ^ Literals.suffix_cmj) <> None
    in
    Hashtbl.replace (loadable_tbl ()) id.name loadable;
    loadable

(* A file above the root of its package has a path from the modules of that
   package only *)
let can_import_file ({package; path} : Variant_runtime.Instance.file) =
  (not (String.starts_with ~prefix:"../" path))
  || Js_packages_info.name (Js_packages_state.get_packages_info ())
     = Some package

let checks_unimportable_class (block_type : Variant_runtime.block_type) =
  match block_type with
  | InstanceType (Class {name = {module_ = File file}}) ->
    not (can_import_file file)
  | InstanceType (Class {name = {module_ = Global | Module _}})
  | InstanceType Array
  | NumberType | StringType | BigintType | BooleanType | SymbolType
  | FunctionType | ObjectType | UnknownType ->
    false

let rec names_unloadable_module (lam : Lambda.t) =
  (match lam with
    | Lglobal_module id
    (* A dynamic import names its module inside the primitive. Compiling it
       loads the module's .cmj too, for the import path. *)
    | Lprim {primitive = Pimport (Import_module {module_ = id})} ->
      not (can_load id)
    | Lswitch (_, {sw_dispatch = Switch_variant {block_types}}) ->
      List.exists checks_unimportable_class block_types
    | _ -> false)
  || Lambda_traverse.shallow_exists names_unloadable_module lam

(* A stored body can name modules of packages this one does not depend on,
   which are not on its load path, or check a class whose file has no path
   from here. Inlining it would fail, so the caller calls the value instead,
   as without a stored body. *)
let query_external_id_info (module_id : Ident.t) (name : string) : ident_info =
  let cmj_table = cmj_table_of_module_id ~dynamic_import:false module_id in
  let info = Js_cmj_format.query_by_name cmj_table name in
  match info.persistent_closed_lambda with
  | Some lam when names_unloadable_module lam ->
    {info with persistent_closed_lambda = None}
  | Some _ | None -> info

let get_package_info_from_cmj (id : Lam_module_ident.t) :
    Js_packages_info.t * Ext_js_file_kind.case =
  let cmj_load_info =
    match Lam_module_ident.Hash.find_opt (cached_tbl ()) id with
    | Some (Ml cmj_load_info) -> cmj_load_info
    | Some (External _) -> assert false
    (* called by {!Js_name_of_module_id.string_of_module_id}
       can not be External
    *)
    | None -> (
      match id.kind with
      | Runtime | External _ -> assert false
      | Ml ->
        let cmj_load_info = Js_cmj_load.load_unit (Lam_module_ident.name id) in
        id +> Ml cmj_load_info;
        cmj_load_info)
  in
  let cmj_table = cmj_load_info.cmj_table in
  (cmj_table.package_spec, cmj_table.case)

let add = Lam_module_ident.set_add

(* Conservative interface *)
let is_pure_module (oid : Lam_module_ident.t) =
  match oid.kind with
  | Runtime -> true
  | External _ -> false
  | Ml -> (
    match Lam_module_ident.Hash.find_opt (cached_tbl ()) oid with
    | None -> (
      match Js_cmj_load.load_unit (Lam_module_ident.name oid) with
      | cmj_load_info ->
        oid +> Ml cmj_load_info;
        cmj_load_info.cmj_table.pure
      | exception _ -> false)
    | Some (Ml {cmj_table}) -> cmj_table.pure
    | Some (External _) -> false)

let side_effect_modules extras =
  let modules = ref [] in
  Lam_module_ident.Hash.iter
    (fun id _ -> if not (is_pure_module id) then modules := id :: !modules)
    (cached_tbl ());
  Lam_module_ident.Hash_set.iter
    (fun id () -> if not (is_pure_module id) then modules := id :: !modules)
    extras;
  !modules

let populate_required_modules extras
    (hard_dependencies : unit Lam_module_ident.Hash_set.t) =
  List.iter (add hard_dependencies) (side_effect_modules extras)
