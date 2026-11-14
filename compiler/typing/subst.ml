(**************************************************************************)
(*                                                                        *)
(*                                 OCaml                                  *)
(*                                                                        *)
(*             Xavier Leroy, projet Cristal, INRIA Rocquencourt           *)
(*                                                                        *)
(*   Copyright 1996 Institut National de Recherche en Informatique et     *)
(*     en Automatique.                                                    *)
(*                                                                        *)
(*   All rights reserved.  This file is distributed under the terms of    *)
(*   the GNU Lesser General Public License version 2.1, with the          *)
(*   special exception on linking described in the file LICENSE.          *)
(*                                                                        *)
(**************************************************************************)

(* Substitutions *)

open Misc
open Path
open Types
open Btype

type type_replacement =
  | Path of Path.t
  | Type_function of {params: type_expr list; body: type_expr}

module Path_map = Map.Make (Path)

type t = {
  types: type_replacement Path_map.t;
  modules: Path.t Path_map.t;
  modtypes: (Ident.t, module_type) Tbl.t;
  for_saving: bool;
  share_variable_free: bool;
      (** Copy each variable-free type once per saved signature. *)
}

let identity =
  {
    types = Path_map.empty;
    modules = Path_map.empty;
    modtypes = Tbl.empty;
    for_saving = false;
    share_variable_free = false;
  }

let add_type_path id p s = {s with types = Path_map.add id (Path p) s.types}
let add_type id p s = add_type_path (Pident id) p s

let add_type_function id ~params ~body s =
  {s with types = Path_map.add id (Type_function {params; body}) s.types}

let add_module_path id p s = {s with modules = Path_map.add id p s.modules}
let add_module id p s = add_module_path (Pident id) p s

let add_modtype id ty s = {s with modtypes = Tbl.add id ty s.modtypes}

let for_saving s = {s with for_saving = true}
let for_saving_signature s =
  {s with for_saving = true; share_variable_free = true}

let loc s x =
  if s.for_saving && not !((Clflags.current ()).keep_locs) then Location.none
  else x

let remove_loc =
  let open Ast_mapper in
  {default_mapper with location = (fun _this _loc -> Location.none)}

let attrs s x =
  if s.for_saving && not !((Clflags.current ()).keep_locs) then
    remove_loc.Ast_mapper.attributes remove_loc x
  else x

let rec module_path s path =
  try Path_map.find path s.modules
  with Not_found -> (
    match path with
    | Pident _ -> path
    | Pdot (p, n, pos) -> Pdot (module_path s p, n, pos)
    | Papply (p1, p2) -> Papply (module_path s p1, module_path s p2))

let modtype_path s = function
  | Pident id as p -> (
    try
      match Tbl.find id s.modtypes with
      | Mty_ident p -> p
      | _ -> fatal_error "Subst.modtype_path"
    with Not_found -> p)
  | Pdot (p, n, pos) -> Pdot (module_path s p, n, pos)
  | Papply _ -> fatal_error "Subst.modtype_path"

let type_path s path =
  match Path_map.find path s.types with
  | Path p -> p
  | Type_function _ -> assert false
  | exception Not_found -> (
    match path with
    | Pident _ -> path
    | Pdot (p, n, pos) -> Pdot (module_path s p, n, pos)
    | Papply _ -> fatal_error "Subst.type_path")

let type_path s p =
  match Path.constructor_typath p with
  | Regular p -> type_path s p
  | Cstr (ty_path, cstr) -> Pdot (type_path s ty_path, cstr, nopos)
  | LocalExt _ -> type_path s p
  | Ext (p, cstr) -> Pdot (module_path s p, cstr, nopos)

let to_subst_by_type_function s p =
  match Path_map.find p s.types with
  | Path _ -> false
  | Type_function _ -> true
  | exception Not_found -> false

(* Special type ids for saved signatures *)

(* While a signature is saved, the saved copy of each variable-free type, so
   that items sharing such a type share its copy in the .cmi as well (#9265),
   and whether the types met so far are variable-free. Saving extends the
   substitution with the renamed identifiers of each nested signature, so a
   copy is kept with the path substitution it was made with and reused only
   with the same one. *)
type saved_copy = {
  copy: type_expr;
  copy_types: type_replacement Path_map.t;
  copy_modules: Path.t Path_map.t;
}

type saved_types = {copies: saved_copy Type_hash.t; free: bool Type_hash.t}

let saved_types_key =
  Request_local.new_key (fun () ->
      {copies = Type_hash.create 64; free = Type_hash.create 64})

let reset_for_saving () =
  let saved = Domain.DLS.get saved_types_key in
  Type_hash.reset saved.copies;
  Type_hash.reset saved.free;
  (Compiler_request_state.current ()).substitution_saved_id <- -1

(* Whether no type variable is reachable from [ty] and its rows are static.
   A node already copied in the current copy session hides its description, so
   it counts as not variable-free, and the results that depend on it aren't
   remembered. Cycles count as not variable-free. *)
let variable_free ty =
  let memo = (Domain.DLS.get saved_types_key).free in
  let uncertain = ref false in
  let rec check ty =
    let ty = repr ty in
    match Type_hash.find_opt memo ty with
    | Some free -> free
    | None -> (
      match ty.desc with
      | Tvar _ | Tunivar _ -> false
      | Tsubst _ ->
        uncertain := true;
        false
      | Tvariant row when not (static_row row) -> false
      | _ ->
        Type_hash.replace memo ty false;
        let free =
          try
            iter_type_expr
              (fun t -> if not (check t) then raise_notrace Exit)
              ty;
            true
          with Exit -> false
        in
        if !uncertain then Type_hash.remove memo ty
        else Type_hash.replace memo ty free;
        free)
  in
  check ty

let newpersty desc =
  let state = Compiler_request_state.current () in
  state.substitution_saved_id <- state.substitution_saved_id - 1;
  {desc; level = generic_level; id = state.substitution_saved_id}

(* ensure that all occurrences of 'Tvar None' are physically shared *)
let tvar_none = Tvar None
let tunivar_none = Tunivar None
let norm = function
  | Tvar None -> tvar_none
  | Tunivar None -> tunivar_none
  | d -> d

let ctype_apply_env_empty = ref (fun _ -> assert false)

(* Similar to [Ctype.nondep_type_rec]. *)
let rec typexp_rec s ty =
  let ty = repr ty in
  match ty.desc with
  | (Tvar _ | Tunivar _) as desc ->
    if s.for_saving || ty.id < 0 then (
      let ty' =
        if s.for_saving then newpersty (norm desc) else newty2 ty.level desc
      in
      save_desc ty desc;
      ty.desc <- Tsubst ty';
      ty')
    else ty
  | Tsubst ty -> ty
  (* cannot do it, since it would omit substitution
     | Tvariant row when not (static_row row) ->
         ty
  *)
  | _ when s.share_variable_free && variable_free ty -> (
    let copies = (Domain.DLS.get saved_types_key).copies in
    match Type_hash.find_opt copies ty with
    | Some {copy; copy_types; copy_modules}
      when copy_types == s.types && copy_modules == s.modules ->
      copy
    | _ ->
      let copy = typexp_fresh s ty in
      Type_hash.replace copies ty
        {copy; copy_types = s.types; copy_modules = s.modules};
      copy)
  | _ -> typexp_fresh s ty

and typexp_fresh s ty =
  let desc = ty.desc in
  save_desc ty desc;
  let tm = row_of_type ty in
  let has_fixed_row =
    (not (is_Tconstr ty)) && is_constr_row ~allow_ident:false tm
  in
  (* Make a stub *)
  let ty' = if s.for_saving then newpersty (Tvar None) else newgenvar () in
  ty.desc <- Tsubst ty';
  ty'.desc <-
    (if has_fixed_row then
       match tm.desc with
       (* PR#7348 *)
       | Tconstr (Pdot (m, i, pos), tl, _abbrev) ->
         let i' = String.sub i 0 (String.length i - 4) in
         Tconstr (type_path s (Pdot (m, i', pos)), tl, ref Mnil)
       | _ -> assert false
     else
       match desc with
       | Tconstr (p, args, _abbrev) -> (
         let args = List.map (typexp_rec s) args in
         match Path_map.find p s.types with
         | exception Not_found -> Tconstr (type_path s p, args, ref Mnil)
         | Path _ -> Tconstr (type_path s p, args, ref Mnil)
         | Type_function {params; body} ->
           (!ctype_apply_env_empty params body args).desc)
       | Tpackage (p, n, tl) ->
         Tpackage (modtype_path s p, n, List.map (typexp_rec s) tl)
       | Tobject t1 -> Tobject (typexp_rec s t1)
       | Tvariant row -> (
         let row = row_repr row in
         let more = repr row.row_more in
         (* We must substitute in a subtle way *)
         (* Tsubst takes a tuple containing the row var and the variant *)
         match more.desc with
         | Tsubst {desc = Ttuple [_; ty2]} ->
           (* This variant type has been already copied *)
           ty.desc <- Tsubst ty2;
           (* avoid Tlink in the new type *)
           Tlink ty2
         | _ -> (
           let dup =
             s.for_saving || more.level = generic_level || static_row row
             ||
             match more.desc with
             | Tconstr _ -> true
             | _ -> false
           in
           (* Various cases for the row variable *)
           let more' =
             match more.desc with
             | Tsubst ty -> ty
             | Tconstr _ | Tnil -> typexp_rec s more
             | Tunivar _ | Tvar _ ->
               save_desc more more.desc;
               if s.for_saving then newpersty (norm more.desc)
               else if dup && is_Tvar more then newgenty more.desc
               else more
             | _ -> assert false
           in
           (* Register new type first for recursion *)
           more.desc <- Tsubst (newgenty (Ttuple [more'; ty']));
           (* Return a new copy *)
           let row = copy_row (typexp_rec s) true row (not dup) more' in
           match row.row_name with
           | Some (p, tl) ->
             Tvariant
               {
                 row with
                 row_name =
                   (if to_subst_by_type_function s p then None
                    else Some (type_path s p, tl));
               }
           | None -> Tvariant row))
       | _ ->
         (* A graph prepared for persistence must not retain mutable cells
              from the live typing graph. Fresh cells still use the enclosing
              copy session, so sharing within the saved graph is preserved. *)
         copy_type_desc ~fresh_mutability:s.for_saving (typexp_rec s) desc);
  ty'

(*
   Always make a copy of the type. If this is not done, type levels
   might not be correct.
*)
let type_expr s ty = with_copy_session (fun () -> typexp_rec s ty)

let label_declaration s l =
  {
    ld_id = l.ld_id;
    ld_runtime_name = l.ld_runtime_name;
    ld_mutable = l.ld_mutable;
    ld_optional = l.ld_optional;
    ld_type = typexp_rec s l.ld_type;
    ld_loc = loc s l.ld_loc;
    ld_attributes = attrs s l.ld_attributes;
  }

let constructor_arguments s = function
  | Cstr_tuple l -> Cstr_tuple (List.map (typexp_rec s) l)
  | Cstr_record l -> Cstr_record (List.map (label_declaration s) l)

let constructor_declaration s c =
  {
    cd_id = c.cd_id;
    cd_runtime_tag = c.cd_runtime_tag;
    cd_args = constructor_arguments s c.cd_args;
    cd_res = Option.map (typexp_rec s) c.cd_res;
    cd_loc = loc s c.cd_loc;
    cd_attributes = attrs s c.cd_attributes;
  }

let type_declaration s decl =
  with_copy_session (fun () ->
      {
        type_params = List.map (typexp_rec s) decl.type_params;
        type_arity = decl.type_arity;
        type_kind =
          (match decl.type_kind with
          | Type_abstract -> Type_abstract
          | Type_variant (cstrs, layout) ->
            Type_variant (List.map (constructor_declaration s) cstrs, layout)
          | Type_record (lbls, rep) ->
            Type_record (List.map (label_declaration s) lbls, rep)
          | Type_open -> Type_open);
        type_manifest =
          (match decl.type_manifest with
          | None -> None
          | Some ty -> Some (typexp_rec s ty));
        type_private = decl.type_private;
        type_variance = decl.type_variance;
        type_newtype_level = None;
        type_loc = loc s decl.type_loc;
        type_attributes = attrs s decl.type_attributes;
        type_immediate = decl.type_immediate;
        type_representation = decl.type_representation;
        type_shape = decl.type_shape;
        type_inlined_types = decl.type_inlined_types;
      })

let value_description s descr =
  {
    val_type = type_expr s descr.val_type;
    val_kind = descr.val_kind;
    val_loc = loc s descr.val_loc;
    val_attributes = attrs s descr.val_attributes;
    val_throws = descr.val_throws;
  }

let extension_constructor s ext =
  with_copy_session (fun () ->
      {
        ext_type_path = type_path s ext.ext_type_path;
        ext_type_params = List.map (typexp_rec s) ext.ext_type_params;
        ext_args = constructor_arguments s ext.ext_args;
        ext_ret_type = Option.map (typexp_rec s) ext.ext_ret_type;
        ext_private = ext.ext_private;
        ext_attributes = attrs s ext.ext_attributes;
        ext_loc = loc s ext.ext_loc;
        ext_is_exception = ext.ext_is_exception;
        ext_identity = ext.ext_identity;
      })

let rec rename_bound_idents s idents = function
  | [] -> (List.rev idents, s)
  | Sig_type (id, _, _) :: sg ->
    let id' = Ident.rename id in
    rename_bound_idents (add_type id (Pident id') s) (id' :: idents) sg
  | Sig_module (id, _, _) :: sg ->
    let id' = Ident.rename id in
    rename_bound_idents (add_module id (Pident id') s) (id' :: idents) sg
  | Sig_modtype (id, _) :: sg ->
    let id' = Ident.rename id in
    rename_bound_idents
      (add_modtype id (Mty_ident (Pident id')) s)
      (id' :: idents) sg
  | (Sig_value (id, _) | Sig_typext (id, _, _)) :: sg ->
    let id' = Ident.rename id in
    rename_bound_idents s (id' :: idents) sg
let rec modtype s = function
  | Mty_ident p as mty -> (
    match p with
    | Pident id -> ( try Tbl.find id s.modtypes with Not_found -> mty)
    | Pdot (p, n, pos) -> Mty_ident (Pdot (module_path s p, n, pos))
    | Papply _ -> fatal_error "Subst.modtype")
  | Mty_signature sg -> Mty_signature (signature s sg)
  | Mty_functor (id, arg, res) ->
    let id' = Ident.rename id in
    Mty_functor
      ( id',
        Option.map (modtype s) arg,
        modtype (add_module id (Pident id') s) res )
  | Mty_alias (pres, p) -> Mty_alias (pres, module_path s p)

and signature s sg =
  (* Components of signature may be mutually recursive (e.g. type declarations
     or class and type declarations), so first build global renaming
     substitution... *)
  let new_idents, s' = rename_bound_idents s [] sg in
  (* ... then apply it to each signature component in turn *)
  List.map2 (signature_component s') sg new_idents

and signature_component s comp newid =
  match comp with
  | Sig_value (_id, d) -> Sig_value (newid, value_description s d)
  | Sig_type (_id, d, rs) -> Sig_type (newid, type_declaration s d, rs)
  | Sig_typext (_id, ext, es) ->
    Sig_typext (newid, extension_constructor s ext, es)
  | Sig_module (_id, d, rs) -> Sig_module (newid, module_declaration s d, rs)
  | Sig_modtype (_id, d) -> Sig_modtype (newid, modtype_declaration s d)

and module_declaration s decl =
  {
    md_type = modtype s decl.md_type;
    md_attributes = attrs s decl.md_attributes;
    md_loc = loc s decl.md_loc;
  }

and modtype_declaration s decl =
  {
    mtd_type = Option.map (modtype s) decl.mtd_type;
    mtd_attributes = attrs s decl.mtd_attributes;
    mtd_loc = loc s decl.mtd_loc;
  }

(* For every binding k |-> d of m1, add k |-> f d to m2
   and return resulting merged map. *)
