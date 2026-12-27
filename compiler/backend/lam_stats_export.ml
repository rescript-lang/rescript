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

(* let pp = Format.fprintf  *)

let single_na = Js_cmj_format.single_na

(* An external with a package-relative path, such as [@module("./x.js")], is
   imported relative to its own file, so a body that calls one breaks when
   inlined in a module in another directory. The type checker keeps such an
   external itself out of other modules (Primitive.no_cross_module_inline);
   this keeps out the functions that call it, including the wrapper it
   exports the external through. *)
let rec calls_relative_external (lam : Lambda.t) =
  (match lam with
    | Lprim {primitive = Pjs_call {prim_name; ffi}} ->
      External_ffi_types.is_relative ffi ~prim_name
    | _ -> false)
  || Lambda_traverse.shallow_exists calls_relative_external lam

let values_of_export (meta : Lam_stats.t) (export_map : Lambda.t Map_ident.t) :
    Js_cmj_format.cmj_value Map_string.t =
  List.fold_left
    (fun acc x ->
      let arity : Js_cmj_format.arity =
        match Hash_ident.find_opt meta.ident_tbl x with
        | Some (FunctionId {arity; _}) -> Single arity
        | Some (ImmutableBlock elems) ->
          (* FIXME: field name for dumping*)
          Submodule
            (elems
            |> Array.map (fun (x : Lam_id_kind.element) ->
                match x with
                | NA -> Lam_arity.na
                | SimpleForm lam -> Lam_arity_analysis.get_arity meta lam))
        | Some _ | None -> (
          match Map_ident.find_opt x export_map with
          | Some (Lprim {primitive = Pmakeblock info; args})
            when Lambda.is_immutable_block info ->
            Submodule
              (Ext_list.map_to_array args (fun lam ->
                   Lam_arity_analysis.get_arity meta lam))
          | Some _ | None -> single_na)
      in
      let persistent_closed_lambda =
        let optlam = Map_ident.find_opt x export_map in
        match optlam with
        | Some
            (Lconst
               ( Const_js_null | Const_js_undefined _ | Const_js_true
               | Const_js_false ))
        | None ->
          optlam
        | Some lambda -> (
          match lambda with
          | Lfunction
              {
                attr = {inline = Always_inline; async; directive; is_a_functor};
                loc;
              } -> (
            (* An [@inline] function or functor: other modules inline its
               body too, when they can. It must be closed, since the body is
               copied without its environment. Other values keep only the
               constants above. *)
            let not_stored =
              if async then Some "it is async"
              else if Option.is_some directive then Some "it has a directive"
              else if Lam_analysis.has_raw_code_reading_variables lambda then
                (* The code may name a variable or a [%%raw] declaration of
                   this module, or a parameter that inlining removes *)
                Some "it contains raw JavaScript code"
              else if calls_relative_external lambda then
                Some "it calls an external with a path relative to this file"
              else if
                (* [Lam_pass_sroa] has turned a local ref or mutable record
                   into a variable that [Lassign] updates. Other modules
                   inline the body before their own sroa, in passes that
                   assume no variable is assigned yet. *)
                not
                  (Set_ident.is_empty
                     (Lambda_traverse.assigned_variables lambda))
              then Some "it updates a local ref or mutable record"
              else if Lam_closure.is_closed lambda then
                Option.map
                  (fun name ->
                    "it uses " ^ name ^ " from this module's %%raw code")
                  (Lam_analysis.find_raw_declared meta.raw_declared lambda)
              else
                (* The first variable that [Lam_closure.is_closed] objects
                   to: other modules are global and fine to name. *)
                match
                  Map_ident.fold
                    (fun id _ found ->
                      match found with
                      | None when not (Ident.global id) -> Some id
                      | _ -> found)
                    (Lam_closure.free_variables Set_ident.empty Map_ident.empty
                       lambda)
                    None
                with
                | Some id ->
                  Some ("it uses " ^ Ident.name id ^ ", a value of this module")
                | None -> None
            in
            match not_stored with
            | None -> optlam
            | Some reason ->
              Inline_not_stored.report x (fun () ->
                  Loc_report.prerr_warning loc
                    (Warnings.Inline_not_stored
                       ((if is_a_functor then "functor" else "function"), reason)));
              None)
          | _ -> None)
      in
      match (arity, persistent_closed_lambda) with
      | Single Arity_na, (None | Some (Lconst Const_module_alias)) -> acc
      | Submodule [||], None -> acc
      | _ ->
        let cmj_value : Js_cmj_format.cmj_value =
          {
            arity;
            persistent_closed_lambda =
              Option.map Lambda_traverse.drop_locations persistent_closed_lambda;
          }
        in
        Map_string.add x.name cmj_value acc)
    Map_string.empty meta.exports

(* ATTENTION: all runtime modules, if it is not hard required,
   it should be okay to not reference it
*)
let get_dependent_module_effect (maybe_pure : string option)
    (external_ids : Lam_module_ident.t list) =
  if maybe_pure = None then
    let non_pure_module =
      Ext_list.find_first_not external_ids Lam_compile_env.is_pure_module
    in
    Option.map (fun x -> Lam_module_ident.name x) non_pure_module
  else maybe_pure

(* Note that
   [lambda_exports] is
   lambda expression to be exported
   for the js backend, we compile to js
   for the inliner, we try to serialize it --
   relies on other optimizations to make this happen
   {[
     exports.Make = function () {.....}
   ]}
   TODO: check that we don't do this in browser environment
*)
let export_to_cmj (meta : Lam_stats.t) effect_ export_map case : Js_cmj_format.t
    =
  let values = values_of_export meta export_map in

  Js_cmj_format.make ~values ~effect_
    ~package_spec:(Js_packages_state.get_packages_info ())
    ~case
(* FIXME: make sure [-o] would not change its case
   add test for ns/non-ns
*)
