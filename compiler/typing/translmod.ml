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

(* Translation from typed abstract syntax to lambda terms,
   for the module language *)

open Typedtree

let reverse_of_list = function
  | [] -> [||]
  | hd :: tl ->
    let len = List.length tl in
    let a = Array.make (len + 1) hd in
    let rec fill i = function
      | [] -> a
      | hd :: tl ->
        Array.unsafe_set a i hd;
        fill (i - 1) tl
    in
    fill (len - 1) tl

type error = Fragile_pattern_in_toplevel

exception Error of Location.t * error

(* Keep track of the root path (from the root of the namespace to the
   currently compiled module expression).  Useful for naming extensions. *)

let global_path glob : Path.t option = Some (Pident glob)

let is_top (rootpath : Path.t option) =
  match rootpath with
  | Some (Pident _) -> true
  | _ -> false

let functor_path path param : Path.t option =
  match path with
  | None -> None
  | Some p -> Some (Papply (p, Pident param))

let field_path path field : Path.t option =
  match path with
  | None -> None
  | Some p -> Some (Pdot (p, Ident.name field, Path.nopos))

(* Compile type extensions *)

let transl_type_extension env rootpath (tyext : Typedtree.type_extension) body :
    Lambda.t =
  List.fold_right
    (fun ext body ->
      let lam =
        Translcore.transl_extension_constructor env
          (field_path rootpath ext.ext_id)
          ext
      in
      Lambda.let_ Strict ext.ext_id lam body)
    tyext.tyext_constructors body

(* Compile a coercion *)

let rec apply_coercion loc strict (restr : Typedtree.module_coercion) arg =
  if !((Clflags.current ()).dump_coercions) then
    Format.fprintf
      (Compiler_request_output.stderr_formatter ())
      "@[<2>apply_coercion@ %a@]@." Includemod.print_coercion restr;
  match restr with
  | Tcoerce_none -> arg
  | Tcoerce_structure (pos_cc_list, id_pos_list, runtime_fields) ->
    Lambda.name_lambda strict arg (fun id ->
        let get_field_name name pos =
          Lambda.prim
            ~primitive:(Pfield (pos, Fld_module {name}))
            ~args:[Lambda.var id]
            loc
        in
        let lam =
          Lambda.prim ~primitive:(Pmakeblock (Blk_module runtime_fields))
            ~args:
              (List.map2
                 (fun (pos, cc) name ->
                   apply_coercion loc Alias cc
                     (Lambda.prim
                        ~primitive:(Pfield (pos, Fld_module {name}))
                        ~args:[Lambda.var id]
                        loc))
                 pos_cc_list runtime_fields)
            loc
        in
        wrap_id_pos_list loc id_pos_list get_field_name lam)
  | Tcoerce_functor (cc_arg, cc_res) ->
    let param = Ident.create "funarg" in
    let carg = apply_coercion loc Alias cc_arg (Lambda.var param) in
    apply_coercion_result loc strict arg param carg cc_res
  | Tcoerce_primitive {pc_loc; pc_desc; pc_env; pc_type} ->
    Translcore.transl_primitive pc_loc pc_desc pc_env pc_type ~val_type:pc_type
  | Tcoerce_alias (path, cc) ->
    Lambda.name_lambda strict arg (fun _ ->
        apply_coercion loc Alias cc (Transl_path.transl_normal_path path))

and apply_coercion_result loc strict funct param arg cc_res =
  Lambda.name_lambda strict funct (fun id ->
      Lambda.function_ ~loc
        ~attr:{Lambda.default_function_attribute with is_a_functor = true}
        ~params:[param]
        ~body:
          (apply_coercion loc Strict cc_res
             (Lambda.apply (Lambda.var id) [arg] loc)))

and wrap_id_pos_list loc id_pos_list get_field lam =
  let fv = Lambda_traverse.free_variables lam in
  let lam, s =
    List.fold_left
      (fun (lam, s) (id', pos, c) ->
        if Set_ident.mem id' fv then
          let id'' = Ident.create (Ident.name id') in
          ( Lambda.let_ Alias id''
              (apply_coercion loc Alias c (get_field (Ident.name id') pos))
              lam,
            Ident.add id' (Lambda.var id'') s )
        else (lam, s))
      (lam, Ident.empty) id_pos_list
  in
  if s == Ident.empty then lam else Lambda_traverse.subst_lambda s lam

(* Compose two coercions
   apply_coercion c1 (apply_coercion c2 e) behaves like
   apply_coercion (compose_coercions c1 c2) e. *)

let rec compose_coercions c1 c2 =
  match (c1, c2) with
  | Tcoerce_none, c2 -> c2
  | c1, Tcoerce_none -> c1
  | ( Tcoerce_structure (pc1, ids1, runtime_fields1),
      Tcoerce_structure (pc2, ids2, _runtime_fields2) ) ->
    let v2 = Array.of_list pc2 in
    let ids1 =
      List.map
        (fun (id, pos1, c1) ->
          let pos2, c2 = v2.(pos1) in
          (id, pos2, compose_coercions c1 c2))
        ids1
    in
    Tcoerce_structure
      ( List.map
          (function
            | (_p1, Tcoerce_primitive _) as x ->
              x (* (p1, Tcoerce_primitive p) *)
            | p1, c1 ->
              let p2, c2 = v2.(p1) in
              (p2, compose_coercions c1 c2))
          pc1,
        ids1 @ ids2,
        runtime_fields1 )
  | Tcoerce_functor (arg1, res1), Tcoerce_functor (arg2, res2) ->
    Tcoerce_functor (compose_coercions arg2 arg1, compose_coercions res1 res2)
  | c1, Tcoerce_alias (path, c2) -> Tcoerce_alias (path, compose_coercions c1 c2)
  | _, _ -> Misc.fatal_error "Translmod.compose_coercions"

(* Record the primitive declarations occurring in the module compiled *)

let rec pure_module m : Lambda.let_kind =
  match m.mod_desc with
  | Tmod_ident _ -> Alias
  | Tmod_constraint (m, _, _, _) -> pure_module m
  | _ -> Strict

(* Generate lambda-code for a reordered list of bindings *)

(* Extract the list of "value" identifiers bound by a signature.
   "Value" identifiers are identifiers for signature components that
   correspond to a run-time value: values, extensions, modules, classes.
   Note: primitives other than [@inline] constants do not correspond to a
   run-time value! *)

let rec bound_value_identifiers : Types.signature_item list -> Ident.t list =
  function
  | [] -> []
  | Sig_value (id, {val_kind}) :: rem when Types.is_module_field val_kind ->
    id :: bound_value_identifiers rem
  | Sig_typext (id, _, _) :: rem -> id :: bound_value_identifiers rem
  | Sig_module (id, _, _) :: rem -> id :: bound_value_identifiers rem
  | _ :: rem -> bound_value_identifiers rem

(* Compile one or more functors, merging curried functors to produce
   multi-argument functors.  Any [@inline] attribute on a functor that is
   merged must be consistent with any other [@inline] attribute(s) on the
   functor(s) being merged with.  Such an attribute will be placed on the
   resulting merged functor. *)

let get_functor_params mexp coercion root_path =
  match mexp.mod_desc with
  | Tmod_functor (param, _, _, body) ->
    let inline_attribute =
      Translattribute.get_inline_attribute mexp.mod_attributes
    in
    let arg_coercion, res_coercion =
      match coercion with
      | Tcoerce_none -> (Tcoerce_none, Tcoerce_none)
      | Tcoerce_functor (arg_coercion, res_coercion) ->
        (arg_coercion, res_coercion)
      | _ -> Misc.fatal_error "Translmod.get_functor_params: bad coercion"
    in
    let loc = mexp.mod_loc in
    let path = functor_path root_path param in
    ((param, loc, arg_coercion), body, path, res_coercion, inline_attribute)
  | _ -> assert false

(* Translation can overlap on compiler domains. Each request owns the export
   accumulator until [transl_implementation] returns it. *)
let export_identifiers_key = Request_local.new_key (fun () -> ref [])
let export_identifiers () : Ident.t list ref =
  Domain.DLS.get export_identifiers_key

let rec compile_functor mexp coercion root_path loc =
  let functor_param, body, body_path, res_coercion, inline_attribute =
    get_functor_params mexp coercion root_path
  in
  (* cf. [transl_module] *)
  let param, loc_, arg_coercion = functor_param in
  let param' = Ident.rename param in
  let arg = apply_coercion loc_ Alias arg_coercion (Lambda.var param') in
  let body =
    Lambda.let_ Alias param arg (transl_module res_coercion body_path body)
  in
  Lambda.function_ ~loc
    ~attr:
      {
        inline = inline_attribute;
        is_a_functor = true;
        return_unit = false;
        async = false;
        one_unit_arg = false;
        directive = None;
      }
    ~params:[param'] ~body

(* Compile a module expression, in the warning scope of its attributes like
   [Translcore.transl_exp] *)
and transl_module cc rootpath mexp =
  Builtin_attributes.replay_warning_scope mexp.mod_attributes (fun () ->
      List.iter
        (Translattribute.check_attribute_on_module mexp)
        mexp.mod_attributes;
      transl_module0 cc rootpath mexp)

and transl_module0 cc rootpath mexp =
  let loc = mexp.mod_loc in
  match mexp.mod_type with
  | Mty_alias (Mta_absent, _) ->
    apply_coercion loc Alias cc Lambda.lambda_module_alias
  | _ -> (
    match mexp.mod_desc with
    | Tmod_ident (path, _) ->
      apply_coercion loc Strict cc
        (Transl_path.transl_module_path ~loc mexp.mod_env path)
    | Tmod_structure str -> fst (transl_struct loc [] cc rootpath str)
    | Tmod_functor _ -> compile_functor mexp cc rootpath loc
    | Tmod_apply (funct, arg, ccarg) ->
      apply_coercion loc Strict cc
        (Lambda.apply
           (transl_module Tcoerce_none None funct)
           [transl_module ccarg None arg]
           loc)
    | Tmod_constraint (arg, _, _, ccarg) ->
      transl_module (compose_coercions cc ccarg) rootpath arg
    | Tmod_unpack (arg, _) ->
      apply_coercion loc Strict cc (Translcore.transl_exp arg))

and transl_struct loc fields cc rootpath str =
  transl_structure loc fields cc rootpath str.str_final_env str.str_items

and transl_structure loc fields cc rootpath final_env = function
  | [] -> (
    let is_top_root_path = is_top rootpath in

    match cc with
    | Tcoerce_none ->
      let block_fields =
        List.fold_left
          (fun acc id ->
            if is_top_root_path then
              export_identifiers () := id :: !(export_identifiers ());
            Lambda.var id :: acc)
          [] fields
      in
      ( Lambda.prim
          ~primitive:
            (Pmakeblock
               (if is_top_root_path then
                  Blk_module_export !(export_identifiers ())
                else Blk_module (List.rev_map (fun id -> id.Ident.name) fields)))
          ~args:block_fields loc,
        List.length fields )
    | Tcoerce_structure (pos_cc_list, id_pos_list, runtime_fields) ->
      (* Do not ignore id_pos_list ! *)
      (*Format.eprintf "%a@.@[" Includemod.print_coercion cc;
        List.iter (fun l -> Format.eprintf "%a@ " Ident.print l)
          fields;
        Format.eprintf "@]@.";*)
      assert (List.length runtime_fields = List.length pos_cc_list);
      let v = reverse_of_list fields in
      let get_field pos = Lambda.var v.(pos)
      and ids = Set_ident.of_list fields in
      let get_field_name _name = get_field in
      let result =
        List.fold_right
          (fun (pos, cc) code ->
            match cc with
            | Tcoerce_primitive p ->
              if is_top rootpath then
                export_identifiers () := p.pc_id :: !(export_identifiers ());
              Translcore.transl_primitive p.pc_loc p.pc_desc p.pc_env p.pc_type
                ~val_type:p.pc_type
              :: code
            | _ ->
              if is_top rootpath then
                export_identifiers () := v.(pos) :: !(export_identifiers ());
              apply_coercion loc Strict cc (get_field pos) :: code)
          pos_cc_list []
      in
      let lam =
        Lambda.prim
          ~primitive:
            (Pmakeblock
               (if is_top_root_path then
                  Blk_module_export !(export_identifiers ())
                else Blk_module runtime_fields))
          ~args:result loc
      and id_pos_list =
        List.filter (fun (id, _, _) -> not (Set_ident.mem id ids)) id_pos_list
      in
      ( wrap_id_pos_list loc id_pos_list get_field_name lam,
        List.length pos_cc_list )
    | _ -> Misc.fatal_error "Translmod.transl_structure")
  | item :: rem -> (
    match item.str_desc with
    | Tstr_eval (expr, attrs, _) ->
      let body, size = transl_structure loc fields cc rootpath final_env rem in
      let lam =
        Builtin_attributes.replay_warning_scope attrs (fun () ->
            Translcore.transl_exp expr)
      in
      (Lambda.seq lam body, size)
    | Tstr_value (rec_flag, pat_expr_list) ->
      let ext_fields = rev_let_bound_idents pat_expr_list @ fields in
      let body, size =
        transl_structure loc ext_fields cc rootpath final_env rem
      in
      (* Recursve already excludes complex pattern bindings*)
      if is_top rootpath && rec_flag = Nonrecursive then
        List.iter
          (fun {vb_pat} ->
            match vb_pat.pat_desc with
            | Tpat_var _ | Tpat_alias _ -> ()
            | _ ->
              if not (Parmatch.irrefutable vb_pat) then
                raise (Error (vb_pat.pat_loc, Fragile_pattern_in_toplevel)))
          pat_expr_list;
      (Translcore.transl_let rec_flag pat_expr_list body, size)
    | Tstr_typext tyext ->
      let ids = List.map (fun ext -> ext.ext_id) tyext.tyext_constructors in
      let body, size =
        transl_structure loc
          (List.rev_append ids fields)
          cc rootpath final_env rem
      in
      (transl_type_extension item.str_env rootpath tyext body, size)
    | Tstr_exception ext ->
      let id = ext.ext_id in
      let path = field_path rootpath id in
      let body, size =
        transl_structure loc (id :: fields) cc rootpath final_env rem
      in
      ( Lambda.let_ Strict id
          (Translcore.transl_extension_constructor item.str_env path ext)
          body,
        size )
    | Tstr_module mb as s ->
      let id = mb.mb_id in
      let body, size =
        transl_structure loc
          (if Typemod.rescript_hide s then fields else id :: fields)
          cc rootpath final_env rem
      in
      let module_body =
        Builtin_attributes.replay_warning_scope mb.mb_attributes (fun () ->
            Translattribute.add_inline_attribute
              (transl_module Tcoerce_none (field_path rootpath id) mb.mb_expr)
              mb.mb_loc mb.mb_attributes)
      in
      (Lambda.let_ (pure_module mb.mb_expr) id module_body body, size)
    | Tstr_recmodule bindings ->
      let ext_fields =
        List.rev_append (List.map (fun mb -> mb.mb_id) bindings) fields
      in
      let body, size =
        transl_structure loc ext_fields cc rootpath final_env rem
      in
      let lam =
        Transl_recmodule.compile_recmodule
          (fun id modl _loc ->
            let mb = List.find (fun mb -> Ident.same mb.mb_id id) bindings in
            Builtin_attributes.replay_warning_scope mb.mb_attributes (fun () ->
                transl_module Tcoerce_none (field_path rootpath id) modl))
          bindings body
      in
      (lam, size)
    | Tstr_include incl ->
      let ids = bound_value_identifiers incl.incl_type in
      let modl = incl.incl_mod in
      let mid = Ident.create "include" in
      let rec rebind_idents pos newfields = function
        | [] -> transl_structure loc newfields cc rootpath final_env rem
        | id :: ids ->
          let body, size = rebind_idents (pos + 1) (id :: newfields) ids in
          ( Lambda.let_ Alias id
              (Lambda.prim
                 ~primitive:(Pfield (pos, Fld_module {name = Ident.name id}))
                 ~args:[Lambda.var mid]
                 incl.incl_loc)
              body,
            size )
      in
      let body, size = rebind_idents 0 fields ids in
      ( Lambda.let_ (pure_module modl) mid
          (Builtin_attributes.replay_warning_scope incl.incl_attributes
             (fun () -> transl_module Tcoerce_none None modl))
          body,
        size )
    | Tstr_attribute attr ->
      (* A floating attribute applies to the rest of the structure *)
      Builtin_attributes.replay_warning_scope [attr] (fun () ->
          transl_structure loc fields cc rootpath final_env rem)
    | Tstr_primitive
        {
          val_id;
          val_val = {val_kind = Val_prim {prim_kind = Kind_inline_const c}};
        } ->
      (* An [@inline] constant is also a field of its module. Its uses are
         replaced by the literal, so only the field reads this binding. *)
      let body, size =
        transl_structure loc (val_id :: fields) cc rootpath final_env rem
      in
      ( Lambda.let_ Strict val_id
          (Lambda.const (Translcore.lambda_of_inline_const c))
          body,
        size )
    | Tstr_primitive _ | Tstr_type _ | Tstr_modtype _ | Tstr_open _ ->
      transl_structure loc fields cc rootpath final_env rem)

(* Update forward declaration in Translcore *)
let _ = Translcore.transl_module := transl_module

(* Introduce dependencies on modules referenced only by "external". *)

(* Compile an implementation *)

(* Nested [make] values are also exported under a flat name such as
   [A$B$make]: React Server Components can only pass a client module's
   top-level exports to the client, so [Lib.A.B.make] must not be reached
   through the module object. Producer and consumer derive these paths from
   the signature alone, so consumers are rebuilt exactly when the set
   changes. *)
type flat_make_step = {pos: int; name: string}

type flat_make_path = flat_make_step list

let flat_make_paths env (sg : Types.signature) : flat_make_path list =
  let rec of_signature env rev_path sg acc =
    let env = Env.add_signature sg env in
    fst
      (List.fold_left
         (fun (acc, pos) (item : Types.signature_item) ->
           match item with
           | Sig_value (_, {val_kind}) when not (Types.is_module_field val_kind)
             ->
             (acc, pos)
           | Sig_value (id, _) ->
             let acc =
               if rev_path <> [] && Ident.name id = "make" then
                 List.rev ({pos; name = "make"} :: rev_path) :: acc
               else acc
             in
             (acc, pos + 1)
           | Sig_typext _ -> (acc, pos + 1)
           | Sig_module (id, {md_type}, _) ->
             let acc =
               match Mtype.scrape env md_type with
               | Mty_signature sg ->
                 of_signature env
                   ({pos; name = Ident.name id} :: rev_path)
                   sg acc
               | Mty_ident _ | Mty_alias _ | Mty_functor _ -> acc
             in
             (acc, pos + 1)
           | Sig_type _ | Sig_modtype _ -> (acc, pos))
         (acc, 0) sg)
  in
  List.rev (of_signature env [] sg [])

type implementation = {
  lambda: Lambda.t;
  exports: Ident.t list;
  flat_make_paths: flat_make_path list;
  inline_const_units: Ident.t list;
}

let transl_implementation module_name final_env signature (str, cc) =
  export_identifiers () := [];
  Translcore.inline_const_units () := [];
  let module_id = Ident.create_persistent module_name in
  let body, _ = transl_struct Location.none [] cc (global_path module_id) str in
  {
    lambda = body;
    exports = !(export_identifiers ());
    flat_make_paths = flat_make_paths final_env signature;
    inline_const_units = !(Translcore.inline_const_units ());
  }

let flat_export_name path =
  path |> List.map Ext_ident.unwrap_uppercase_exotic |> String.concat "$"

let flat_make_name path =
  match path with
  | _ :: _ :: _ when Ext_list.last path = "make" -> Some (flat_export_name path)
  | _ -> None

(* Build the list of value identifiers defined by a toplevel structure
   (excluding primitive declarations). *)

(* second level idents (module M = struct ... let id = ... end),
   and all sub-levels idents *)
(* A variant of transl_structure used to compile toplevel structure definitions
   for the native-code compiler. Store the defined values in the fields
   of the global as soon as they are defined, in order to reduce register
   pressure.  Also rewrites the defining expressions so that they
   refer to earlier fields of the structure through the fields of
   the global, not by their names.
   "map" is a table from defined idents to (pos in global block, coercion).
   "prim" is a list of (pos in global block, primitive declaration). *)

(* Compile an implementation using transl_store_structure
   (for the native-code compiler). *)

(* Compile a toplevel phrase *)

(* Error report *)

let report_error ppf = function
  | Fragile_pattern_in_toplevel ->
    Format.fprintf ppf
      "@[This pattern can fail to match, so it is not allowed in a top-level \
       `let` binding.@]"

let () =
  Loc_report.register_error_of_exn (function
    | Error (loc, err) ->
      Some (Loc_report.error_of_printer loc report_error err)
    | _ -> None)
