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

(* typetexp.ml,v 1.34.4.9 2002/01/07 08:39:16 garrigue Exp *)

(* Typechecking of type expressions for the core language *)

open Asttypes
open Parsetree
open Typedtree
open Types
open Ctype

exception Already_bound

type error =
  | Unbound_type_variable of string
  | Unbound_type_constructor of Longident.t
  | Unbound_type_constructor_2 of Path.t
  | Type_arity_mismatch of Longident.t * int * int
  | Type_mismatch of (type_expr * type_expr) list
  | Alias_type_mismatch of (type_expr * type_expr) list
  | Present_has_conjunction of string
  | Present_has_no_type of string
  | Constructor_mismatch of type_expr * type_expr
  | Not_a_variant of type_expr
  | Invalid_variable_name of string
  | Cannot_quantify of string * type_expr
  | Multiple_constraints_on_type of Longident.t
  | Method_mismatch of string * type_expr * type_expr
  | Unbound_value of Longident.t
  | Unbound_constructor of Longident.t
  | Unbound_label of Longident.t * type_expr option
  | Unbound_module of Longident.t
  | Unbound_modtype of Longident.t
  | Illegal_reference_to_recursive_module
  | Access_functor_as_structure of Longident.t
  | Cannot_scrape_alias of Longident.t * Path.t
  | Opened_object of Path.t option
  | Not_an_object of type_expr

exception Error of Location.t * Env.t * error
exception Error_forward of Loc_report.error

type variable_context = int * (string, type_expr) Tbl.t

(* Local definitions *)

let instance_list = Ctype.instance_list Env.empty

(* Narrowing unbound identifier errors. *)

let rec narrow_unbound_lid_error : 'a. _ -> _ -> _ -> _ -> 'a =
 fun env loc lid make_error ->
  let check_module mlid =
    try ignore (Env.lookup_module ~load:true mlid env) with
    | Not_found ->
      narrow_unbound_lid_error env loc mlid (fun lid -> Unbound_module lid)
    | Env.Recmodule ->
      raise (Error (loc, env, Illegal_reference_to_recursive_module))
  in
  (match lid with
  | Longident.Lident _ -> ()
  | Longident.Ldot (mlid, _) -> (
    check_module mlid;
    let md = Env.find_module (Env.lookup_module ~load:true mlid env) env in
    match Env.scrape_alias env md.md_type with
    | Mty_functor _ ->
      raise (Error (loc, env, Access_functor_as_structure mlid))
    | Mty_alias (_, p) ->
      raise (Error (loc, env, Cannot_scrape_alias (mlid, p)))
    | _ -> ()));
  raise (Error (loc, env, make_error lid))

let find_component (lookup : ?loc:_ -> _) make_error env loc lid =
  try
    match lid with
    | Longident.Ldot (Longident.Lident "*predef*", s) ->
      lookup ~loc (Longident.Lident s) (Env.initial_safe_string ())
    | _ -> lookup ~loc lid env
  with
  | Not_found -> narrow_unbound_lid_error env loc lid make_error
  | Env.Recmodule ->
    raise (Error (loc, env, Illegal_reference_to_recursive_module))

let find_type env loc lid =
  let path =
    find_component Env.lookup_type
      (fun lid -> Unbound_type_constructor lid)
      env loc lid
  in
  let decl = Env.find_type path env in
  Builtin_attributes.check_deprecated ~deprecated_context:Cmt_utils.Reference
    loc decl.type_attributes (Path.name path);
  (path, decl)

let find_constructor =
  find_component Env.lookup_constructor (fun lid -> Unbound_constructor lid)
let find_all_constructors =
  find_component Env.lookup_all_constructors (fun lid ->
      Unbound_constructor lid)
let find_all_labels =
  find_component Env.lookup_all_labels (fun lid -> Unbound_label (lid, None))

let find_value ?deprecated_context env loc lid =
  Env.check_value_name (Longident.last lid) loc;
  let ((path, decl) as r) =
    find_component Env.lookup_value (fun lid -> Unbound_value lid) env loc lid
  in
  Builtin_attributes.check_deprecated ?deprecated_context loc
    decl.val_attributes (Path.name path);
  r

let lookup_module ?(load = false) env loc lid =
  find_component
    (fun ?loc lid env -> Env.lookup_module ~load ?loc lid env)
    (fun lid -> Unbound_module lid)
    env loc lid

let find_module env loc lid =
  let path = lookup_module ~load:true env loc lid in
  let decl = Env.find_module path env in
  (* No need to check for deprecated here, this is done in Env. *)
  (path, decl)

let find_modtype env loc lid =
  let ((path, decl) as r) =
    find_component Env.lookup_modtype
      (fun lid -> Unbound_modtype lid)
      env loc lid
  in
  Builtin_attributes.check_deprecated loc decl.mtd_attributes (Path.name path);
  r

let unbound_constructor_error ?from_type:_ env lid =
  narrow_unbound_lid_error env lid.loc lid.txt (fun lid ->
      Unbound_constructor lid)

let unbound_label_error ?from_type env lid =
  narrow_unbound_lid_error env lid.loc lid.txt (fun lid ->
      Unbound_label (lid, from_type))

(* Support for first-class modules. *)

let transl_modtype_longident = ref (fun _ -> assert false)
let transl_modtype = ref (fun _ -> assert false)

let create_package_mty fake loc env (p, l) =
  let l =
    List.sort
      (fun (s1, _t1) (s2, _t2) ->
        if s1.txt = s2.txt then
          raise (Error (loc, env, Multiple_constraints_on_type s1.txt));
        compare s1.txt s2.txt)
      l
  in
  ( l,
    List.fold_left
      (fun mty (s, t) ->
        let d =
          {
            ptype_name = mkloc (Longident.last s.txt) s.loc;
            ptype_params = [];
            ptype_cstrs = [];
            ptype_kind = Ptype_abstract;
            ptype_private = Asttypes.Public;
            ptype_manifest = (if fake then None else Some t);
            ptype_origin = Declared;
            ptype_attributes = [];
            ptype_loc = loc;
          }
        in
        Ast_helper.Mty.mk ~loc
          (Pmty_with (mty, [Pwith_type ({txt = s.txt; loc}, d)])))
      (Ast_helper.Mty.mk ~loc (Pmty_ident p))
      l )

(* Translation of type expressions *)

type variable_refs = {
  type_variables_ref: (string, type_expr) Tbl.t ref;
  univars_ref: (string * type_expr) list ref;
  used_variables_ref: (string, type_expr * Location.t) Tbl.t ref;
}

(* These tables describe the type variables being translated by this request.
   Sharing them across domains can make a valid interface report an unbound
   type parameter when another translation clears its table. *)
let variable_refs =
  Request_local.new_key (fun () ->
      {
        type_variables_ref = ref Tbl.empty;
        univars_ref = ref [];
        used_variables_ref = ref Tbl.empty;
      })

let type_variables () = (Domain.DLS.get variable_refs).type_variables_ref
let univars () = (Domain.DLS.get variable_refs).univars_ref
let used_variables () = (Domain.DLS.get variable_refs).used_variables_ref

let reset_type_variables () =
  reset_global_level ();
  Ctype.reset_reified_var_counter ();
  type_variables () := Tbl.empty

let narrow () = (increase_global_level (), !(type_variables ()))

let widen (gl, tv) =
  restore_global_level gl;
  type_variables () := tv

let strict_ident c = c = '_' || (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z')

let validate_name = function
  | None -> None
  | Some name as s -> if name <> "" && strict_ident name.[0] then s else None

let new_global_var ?name () = new_global_var ?name:(validate_name name) ()
let newvar ?name () = newvar ?name:(validate_name name) ()

let transl_type_param env styp =
  let loc = styp.ptyp_loc in
  match styp.ptyp_desc with
  | Ptyp_any ->
    let ty = new_global_var ~name:"_" () in
    {
      ctyp_desc = Ttyp_any;
      ctyp_type = ty;
      ctyp_env = env;
      ctyp_loc = loc;
      ctyp_attributes = styp.ptyp_attributes;
    }
  | Ptyp_var name ->
    let ty =
      try
        if name <> "" && name.[0] = '_' then
          raise (Error (loc, Env.empty, Invalid_variable_name ("'" ^ name)));
        ignore (Tbl.find name !(type_variables ()));
        raise Already_bound
      with Not_found ->
        let v = new_global_var ~name () in
        type_variables () := Tbl.add name v !(type_variables ());
        v
    in
    {
      ctyp_desc = Ttyp_var name;
      ctyp_type = ty;
      ctyp_env = env;
      ctyp_loc = loc;
      ctyp_attributes = styp.ptyp_attributes;
    }
  | _ -> assert false

let transl_type_param env styp =
  (* Currently useless, since type parameters cannot hold attributes
     (but this could easily be lifted in the future). *)
  Builtin_attributes.warning_scope styp.ptyp_attributes (fun () ->
      transl_type_param env styp)

let new_pre_univar ?name () = newvar ?name ()

let rec swap_list = function
  | x :: y :: l -> y :: x :: swap_list l
  | l -> l

type policy = Fixed | Extensible | Univars

let rec transl_type env policy styp =
  Builtin_attributes.warning_scope styp.ptyp_attributes (fun () ->
      transl_type_aux env policy styp)

and transl_type_aux env policy styp =
  let loc = styp.ptyp_loc in
  let ctyp ctyp_desc ctyp_type =
    {
      ctyp_desc;
      ctyp_type;
      ctyp_env = env;
      ctyp_loc = loc;
      ctyp_attributes = styp.ptyp_attributes;
    }
  in
  match styp.ptyp_desc with
  | Ptyp_any ->
    let ty =
      if policy = Univars then new_pre_univar ()
      else if policy = Fixed then
        raise (Error (styp.ptyp_loc, env, Unbound_type_variable "_"))
      else newvar ()
    in
    ctyp Ttyp_any ty
  | Ptyp_var name ->
    let ty =
      if name <> "" && name.[0] = '_' then
        raise (Error (styp.ptyp_loc, env, Invalid_variable_name ("'" ^ name)));
      try instance env (List.assoc name !(univars ()))
      with Not_found -> (
        try instance env (fst (Tbl.find name !(used_variables ())))
        with Not_found ->
          let v =
            if policy = Univars then new_pre_univar ~name ()
            else newvar ~name ()
          in
          used_variables () :=
            Tbl.add name (v, styp.ptyp_loc) !(used_variables ());
          v)
    in
    ctyp (Ttyp_var name) ty
  | Ptyp_arrow {params; ret} ->
    let cparams =
      List.map
        (function
          | Parsetree.Parg_type {attrs; lbl; typ} ->
            let cty = transl_type env policy typ in
            let ty =
              if Btype.is_optional lbl then
                newty (Tconstr (Predef.path_option, [cty.ctyp_type], ref Mnil))
              else cty.ctyp_type
            in
            (attrs, lbl, cty, ty)
          | Parsetree.Parg_fixed {loc} ->
            (* External processing removes fixed arguments before typing. *)
            Loc_report.raise_errorf ~loc
              "Fixed arguments are only allowed in external declarations")
        params
    in
    let cty2 = transl_type env policy ret in
    let ty =
      newty
        (Tarrow
           ( List.map (fun (_, lbl, _, ty1) -> {Types.lbl; typ = ty1}) cparams,
             cty2.ctyp_type ))
    in
    ctyp
      (Ttyp_arrow
         ( List.map
             (fun (attrs, lbl, cty1, _) -> {Typedtree.attrs; lbl; typ = cty1})
             cparams,
           cty2 ))
      ty
  | Ptyp_tuple stl ->
    assert (List.length stl >= 2);
    let ctys = List.map (transl_type env policy) stl in
    let ty = newty (Ttuple (List.map (fun ctyp -> ctyp.ctyp_type) ctys)) in
    ctyp (Ttyp_tuple ctys) ty
  | Ptyp_constr (lid, stl) ->
    let path, decl = find_type env lid.loc lid.txt in
    let stl =
      match stl with
      | [({ptyp_desc = Ptyp_any} as t)] when decl.type_arity > 1 ->
        List.map (fun _ -> t) decl.type_params
      | _ -> stl
    in
    if List.length stl <> decl.type_arity then
      raise
        (Error
           ( styp.ptyp_loc,
             env,
             Type_arity_mismatch (lid.txt, decl.type_arity, List.length stl) ));
    let args = List.map (transl_type env policy) stl in
    let params = instance_list decl.type_params in
    let unify_param =
      match decl.type_manifest with
      | None -> unify_var
      | Some ty ->
        if (repr ty).level = Btype.generic_level then unify_var else unify
    in
    List.iter2
      (fun (sty, cty) ty' ->
        try unify_param env ty' cty.ctyp_type
        with Unify trace ->
          raise (Error (sty.ptyp_loc, env, Type_mismatch (swap_list trace))))
      (List.combine stl args) params;
    let constr = newconstr path (List.map (fun ctyp -> ctyp.ctyp_type) args) in
    (try Ctype.enforce_constraints env constr
     with Unify trace ->
       raise (Error (styp.ptyp_loc, env, Type_mismatch trace)));
    ctyp (Ttyp_constr (path, lid, args)) constr
  | Ptyp_object (fields, o) ->
    let ty, fields = transl_fields env policy o fields in
    ctyp (Ttyp_object (fields, o)) (newobj ty)
  | Ptyp_alias (st, alias) ->
    let cty =
      try
        let t =
          try List.assoc alias !(univars ())
          with Not_found ->
            instance env (fst (Tbl.find alias !(used_variables ())))
        in
        let ty = transl_type env policy st in
        (try unify_var env t ty.ctyp_type
         with Unify trace ->
           let trace = swap_list trace in
           raise (Error (styp.ptyp_loc, env, Alias_type_mismatch trace)));
        ty
      with Not_found ->
        let t = newvar () in
        used_variables () :=
          Tbl.add alias (t, styp.ptyp_loc) !(used_variables ());
        let ty = transl_type env policy st in
        (try unify_var env t ty.ctyp_type
         with Unify trace ->
           let trace = swap_list trace in
           raise (Error (styp.ptyp_loc, env, Alias_type_mismatch trace)));
        let t = instance env t in
        let px = Btype.proxy t in
        (match px.desc with
        | Tvar None ->
          Btype.log_type px;
          px.desc <- Tvar (Some alias)
        | Tunivar None ->
          Btype.log_type px;
          px.desc <- Tunivar (Some alias)
        | _ -> ());
        {ty with ctyp_type = t}
    in
    ctyp (Ttyp_alias (cty, alias)) cty.ctyp_type
  | Ptyp_variant (fields, closed, present) ->
    let present =
      Option.map (List.map String_literal.string_semantic) present
    in
    let name = ref None in
    let mkfield l f =
      newty
        (Tvariant
           {
             row_fields = [(l, f)];
             row_more = newvar ();
             row_closed = true;
             row_fixed = false;
             row_name = None;
           })
    in
    let hfields = Hashtbl.create 17 in
    let add_typed_field loc l f =
      try
        let _, f' = Hashtbl.find hfields l in
        let ty = mkfield l f and ty' = mkfield l f' in
        if equal env false [ty] [ty'] then ()
        else
          try unify env ty ty'
          with Unify _trace ->
            raise (Error (loc, env, Constructor_mismatch (ty, ty')))
      with Not_found -> Hashtbl.add hfields l (l, f)
    in
    let add_field = function
      | Rtag (l, attrs, c, groups) ->
        let l = {l with txt = String_literal.string_semantic l.txt} in
        name := None;
        let stl =
          List.map
            (fun {loc; txt = args} ->
              match args with
              | [arg] -> arg
              | args -> Ast_helper.Typ.tuple ~loc args)
            groups
        in
        let tl =
          Builtin_attributes.warning_scope attrs (fun () ->
              List.map (transl_type env policy) stl)
        in
        let f =
          match present with
          | Some present when not (List.mem l.txt present) ->
            let ty_tl = List.map (fun cty -> cty.ctyp_type) tl in
            Reither (c, ty_tl, false, ref None)
          | _ -> (
            if List.length stl > 1 || (c && stl <> []) then
              raise (Error (styp.ptyp_loc, env, Present_has_conjunction l.txt));
            match tl with
            | [] -> Rpresent None
            | st :: _ -> Rpresent (Some st.ctyp_type))
        in
        add_typed_field styp.ptyp_loc l.txt f;
        Ttag (l, attrs, c, tl)
      | Rinherit sty ->
        let cty = transl_type env policy sty in
        let ty = cty.ctyp_type in
        let nm =
          match repr cty.ctyp_type with
          | {desc = Tconstr (p, tl, _)} -> Some (p, tl)
          | _ -> None
        in
        (* Set name if there are no fields yet *)
        if Hashtbl.length hfields <> 0 then name := None else name := nm;
        let fl =
          match (expand_head env cty.ctyp_type, nm) with
          | {desc = Tvariant row}, _ when Btype.static_row row ->
            let row = Btype.row_repr row in
            row.row_fields
          | {desc = Tvar _}, Some (p, _) ->
            raise (Error (sty.ptyp_loc, env, Unbound_type_constructor_2 p))
          | _ -> raise (Error (sty.ptyp_loc, env, Not_a_variant ty))
        in
        List.iter
          (fun (l, f) ->
            let f =
              match present with
              | Some present when not (List.mem l present) -> (
                match f with
                | Rpresent (Some ty) -> Reither (false, [ty], false, ref None)
                | Rpresent None -> Reither (true, [], false, ref None)
                | _ -> assert false)
              | _ -> f
            in
            add_typed_field sty.ptyp_loc l f)
          fl;
        Tinherit cty
    in
    let tfields = List.map add_field fields in
    let fields = Hashtbl.fold (fun _ p l -> p :: l) hfields [] in
    (match present with
    | None -> ()
    | Some present ->
      List.iter
        (fun l ->
          if not (List.mem_assoc l fields) then
            raise (Error (styp.ptyp_loc, env, Present_has_no_type l)))
        present);
    let row =
      {
        row_fields = List.rev fields;
        row_more = newvar ();
        row_closed = closed = Closed;
        row_fixed = false;
        row_name = !name;
      }
    in
    let static = Btype.static_row row in
    let row =
      if static then {row with row_more = newty Tnil}
      else if policy <> Univars then row
      else {row with row_more = new_pre_univar ()}
    in
    let ty = newty (Tvariant row) in
    ctyp (Ttyp_variant (tfields, closed, present)) ty
  | Ptyp_poly (vars, st) ->
    let vars = List.map (fun v -> v.txt) vars in
    begin_def ();
    let new_univars = List.map (fun name -> (name, newvar ~name ())) vars in
    let old_univars = !(univars ()) in
    univars () := new_univars @ !(univars ());
    let cty = transl_type env policy st in
    let ty = cty.ctyp_type in
    univars () := old_univars;
    end_def ();
    generalize ty;
    let ty_list =
      List.fold_left
        (fun tyl (name, ty1) ->
          let v = Btype.proxy ty1 in
          if deep_occur v ty then
            match v.desc with
            | Tvar name when v.level = Btype.generic_level ->
              v.desc <- Tunivar name;
              v :: tyl
            | _ -> raise (Error (styp.ptyp_loc, env, Cannot_quantify (name, v)))
          else tyl)
        [] new_univars
    in
    let ty' = Btype.newgenty (Tpoly (ty, List.rev ty_list)) in
    unify_var env (newvar ()) ty';
    ctyp (Ttyp_poly (vars, cty)) ty'
  | Ptyp_package (p, l) ->
    let l, mty = create_package_mty true styp.ptyp_loc env (p, l) in
    let z = narrow () in
    ignore (!transl_modtype env mty);
    widen z;
    let ptys = List.map (fun (s, pty) -> (s, transl_type env policy pty)) l in
    let path = !transl_modtype_longident styp.ptyp_loc env p.txt in
    let ty =
      newty
        (Tpackage
           ( path,
             List.map (fun (s, _pty) -> s.txt) l,
             List.map (fun (_, cty) -> cty.ctyp_type) ptys ))
    in
    ctyp (Ttyp_package {pack_path = path; pack_fields = ptys}) ty
  | Ptyp_extension ext ->
    raise (Error_forward (Builtin_attributes.error_of_extension ext))

and transl_poly_type env policy t =
  transl_type env policy (Ast_helper.Typ.force_poly t)

and transl_fields env policy o fields =
  let hfields = Hashtbl.create 17 in
  let add_typed_field loc l ty mut =
    try
      let ty', _ = Hashtbl.find hfields l in
      (* When duplicate declarations of a field are collapsed, preserve
         [Mutable] if any declaration has [@set]. *)
      if mut = Asttypes.Mutable then
        Hashtbl.replace hfields l (ty', Asttypes.Mutable);
      if equal env false [ty] [ty'] then ()
      else
        try unify env ty ty'
        with Unify _trace ->
          raise (Error (loc, env, Method_mismatch (l, ty, ty')))
    with Not_found -> Hashtbl.add hfields l (ty, mut)
  in
  let field_mutability (attrs : Parsetree.attributes) =
    if
      List.exists
        (fun (({txt}, payload) : Parsetree.attribute) ->
          txt = "set" && payload = Parsetree.PStr [])
        attrs
    then Asttypes.Mutable
    else Asttypes.Immutable
  in
  let add_field = function
    | Otag (s, a, ty1) ->
      let s = {s with txt = String_literal.string_semantic s.txt} in
      Runtime_attributes.check_runtime_field_name ~loc:s.loc s.txt;
      let ty1 =
        Builtin_attributes.warning_scope a (fun () ->
            transl_poly_type env policy ty1)
      in
      let field = OTtag (s, a, ty1) in
      add_typed_field ty1.ctyp_loc s.txt ty1.ctyp_type (field_mutability a);
      field
    | Oinherit sty -> (
      let cty = transl_type env policy sty in
      let nm =
        match repr cty.ctyp_type with
        | {desc = Tconstr (p, _, _)} -> Some p
        | _ -> None
      in
      let t = expand_head env cty.ctyp_type in
      match (t, nm) with
      | {desc = Tobject {desc = (Tfield _ | Tnil) as tf}}, _ ->
        if object_row_is_structurally_open t then
          raise (Error (sty.ptyp_loc, env, Opened_object nm));
        let rec iter_add = function
          | Tfield {name = s; mutability; typ = ty1; rest = ty2} ->
            add_typed_field sty.ptyp_loc s ty1
              (Btype.mutability_repr mutability);
            iter_add ty2.desc
          | Tnil -> ()
          | _ -> assert false
        in
        iter_add tf;
        OTinherit cty
      | {desc = Tvar _}, Some p ->
        raise (Error (sty.ptyp_loc, env, Unbound_type_constructor_2 p))
      | _ -> raise (Error (sty.ptyp_loc, env, Not_an_object t)))
  in
  let object_fields = List.map add_field fields in
  let fields = Hashtbl.fold (fun s f l -> (s, f) :: l) hfields [] in
  let ty_init =
    match (o, policy) with
    | Closed, _ -> newty Tnil
    | Open, Univars -> new_pre_univar ()
    | Open, _ -> newvar ()
  in
  let ty =
    List.fold_left
      (fun ty (s, (ty', mut)) ->
        newty
          (Tfield
             {
               name = s;
               mutability = ref (Mutability_value mut);
               typ = ty';
               rest = ty;
             }))
      ty_init fields
  in
  (ty, object_fields)

(* Make the rows "fixed" in this type, to make universal check easier *)
let rec make_fixed_univars ty =
  let ty = repr ty in
  if ty.level >= Btype.lowest_level then (
    Btype.mark_type_node ty;
    match ty.desc with
    | Tvariant row ->
      let row = Btype.row_repr row in
      if Btype.is_Tunivar (Btype.row_more row) then
        ty.desc <-
          Tvariant
            {
              row with
              row_fixed = true;
              row_fields =
                List.map
                  (fun ((s, f) as p) ->
                    match Btype.row_field_repr f with
                    | Reither (c, tl, _m, r) -> (s, Reither (c, tl, true, r))
                    | _ -> p)
                  row.row_fields;
            };
      Btype.iter_row make_fixed_univars row
    | _ -> Btype.iter_type_expr make_fixed_univars ty)

let make_fixed_univars ty =
  make_fixed_univars ty;
  Btype.unmark_type ty

let globalize_used_variables env fixed =
  let r = ref [] in
  Tbl.iter
    (fun name (ty, loc) ->
      let v = new_global_var () in
      let snap = Btype.snapshot () in
      if
        try
          unify env v ty;
          true
        with _ ->
          Btype.backtrack snap;
          false
      then (
        try r := (loc, v, Tbl.find name !(type_variables ())) :: !r
        with Not_found ->
          if fixed && Btype.is_Tvar (repr ty) then
            raise (Error (loc, env, Unbound_type_variable ("'" ^ name)));
          let v2 = new_global_var () in
          r := (loc, v, v2) :: !r;
          type_variables () := Tbl.add name v2 !(type_variables ())))
    !(used_variables ());
  used_variables () := Tbl.empty;
  fun () ->
    List.iter
      (function
        | loc, t1, t2 -> (
          try unify env t1 t2
          with Unify trace -> raise (Error (loc, env, Type_mismatch trace))))
      !r

let transl_simple_type env fixed styp =
  univars () := [];
  used_variables () := Tbl.empty;
  let typ = transl_type env (if fixed then Fixed else Extensible) styp in
  globalize_used_variables env fixed ();
  make_fixed_univars typ.ctyp_type;
  typ

let transl_simple_type_delayed env styp =
  univars () := [];
  used_variables () := Tbl.empty;
  let typ = transl_type env Extensible styp in
  make_fixed_univars typ.ctyp_type;
  (typ, globalize_used_variables env false)

let transl_type_scheme env styp =
  reset_type_variables ();
  begin_def ();
  let typ = transl_simple_type env false styp in
  end_def ();
  generalize typ.ctyp_type;
  typ

(* Error report *)

open Format
open Printtyp

let did_you_mean ppf choices : bool =
  (* flush now to get the error report early, in the (unheard of) case
     where the linear search would take a bit of time; in the worst
     case, the user has seen the error, she can interrupt the process
     before the spell-checking terminates. *)
  Format.fprintf ppf "@?";
  match choices () with
  | [] -> false
  | last :: rev_rest ->
    Format.fprintf ppf "@[<v 2>@,@,@{<info>Hint: Did you mean %s%s%s?@}@]"
      (String.concat ", " (List.rev rev_rest))
      (if rev_rest = [] then "" else " or ")
      last;
    true

let super_spellcheck ?(except = []) ppf fold env lid =
  let choices path name : string list =
    let env : string list = fold (fun x _ _ xs -> x :: xs) path env [] in
    List.filter
      (fun choice -> not (List.mem choice except))
      (Misc.spellcheck env name)
  in
  match lid with
  | Longident.Lident s -> did_you_mean ppf (fun _ -> choices None s)
  | Longident.Ldot (r, s) -> did_you_mean ppf (fun _ -> choices (Some r) s)

let spellcheck_value ppf env lid = super_spellcheck ppf Env.fold_values env lid

let spellcheck ppf fold env lid =
  let choices ~path name =
    let env = fold (fun x xs -> x :: xs) path env [] in
    Misc.spellcheck env name
  in
  match lid with
  | Longident.Lident s -> Misc.did_you_mean ppf (fun () -> choices ~path:None s)
  | Longident.Ldot (r, s) ->
    Misc.did_you_mean ppf (fun () -> choices ~path:(Some r) s)

let fold_descr fold get_name f = fold (fun descr acc -> f (get_name descr) acc)
let fold_simple fold4 f = fold4 (fun name _path _descr acc -> f name acc)

let fold_constructors = fold_descr Env.fold_constructors (fun d -> d.cstr_name)
let fold_labels = fold_descr Env.fold_labels (fun d -> d.lbl_name)
let fold_modtypes = fold_simple Env.fold_modtypes

let report_error env ppf = function
  | Unbound_type_variable name ->
    (* we don't use "spellcheck" here: the function that raises this
       error seems not to be called anywhere, so it's unclear how it
       should be handled *)
    fprintf ppf "Unbound type parameter %s@." name
  | Unbound_type_constructor lid ->
    (* modified *)
    Format.fprintf ppf "@[<v>This type constructor, `%a`, can't be found.@ "
      Printtyp.longident lid;
    let has_candidate = super_spellcheck ppf Env.fold_types env lid in
    if not has_candidate then
      Format.fprintf ppf
        "If you wanted to write a recursive type, don't forget the `rec` in \
         `type rec`@]"
  | Unbound_type_constructor_2 p ->
    fprintf ppf "The type constructor@ %a@ is not yet completely defined" path p
  | Type_arity_mismatch (lid, expected, provided) ->
    let plural n = if n = 1 then "" else "s" in
    if expected == 0 then
      fprintf ppf
        "@[The type `%a` is not generic so expects no arguments,@ but is here \
         given %i argument%s.@ Have you tried removing the angular brackets \
         `<` and `>` and the@ arguments within them and just writing `%a` \
         instead? @]"
        longident lid provided (plural provided) longident lid
    else
      fprintf ppf
        "@[The type constructor `%a`@ expects %i type argument%s,@ but is \
         given %i@]"
        longident lid expected (plural expected) provided
  | Type_mismatch trace ->
    Printtyp.report_unification_error ppf Env.empty trace
      (function
        | ppf -> fprintf ppf "This type")
      (function ppf -> fprintf ppf "should be an instance of type")
  | Alias_type_mismatch trace ->
    Printtyp.report_unification_error ppf Env.empty trace
      (function
        | ppf -> fprintf ppf "This alias is bound to type")
      (function ppf -> fprintf ppf "but is used as an instance of type")
  | Present_has_conjunction l ->
    fprintf ppf "The present constructor %s has a conjunctive type"
      (Res_printer.polyvar_ident_to_string l)
  | Present_has_no_type l ->
    fprintf ppf "The present constructor %s has no type"
      (Res_printer.polyvar_ident_to_string l)
  | Constructor_mismatch (ty, ty') ->
    wrap_printing_env env (fun () ->
        Printtyp.reset_and_mark_loops_list [ty; ty'];
        fprintf ppf "@[<hov>%s %a@ %s@ %a@]"
          "This variant type contains a constructor" Printtyp.type_expr ty
          "which should be" Printtyp.type_expr ty')
  | Not_a_variant ty -> (
    Printtyp.reset_and_mark_loops ty;
    fprintf ppf "@[The type %a@ does not expand to a polymorphic variant type@]"
      Printtyp.type_expr ty;
    match ty.desc with
    | Tvar (Some s) ->
      (* PR#7012: help the user that wrote 'Foo instead of `Foo *)
      Misc.did_you_mean ppf (fun () -> ["`" ^ s])
    | _ -> ())
  | Invalid_variable_name name ->
    fprintf ppf
      "The type variable name %s is not allowed; type variable names cannot \
       start with an underscore."
      name
  | Cannot_quantify (name, v) ->
    fprintf ppf
      "@[<hov>The universal type variable '%s cannot be generalized:@ %s.@]"
      name
      (if Btype.is_Tvar v then "it escapes its scope"
       else if Btype.is_Tunivar v then "it is already bound to another variable"
       else "it is not a variable")
  | Multiple_constraints_on_type s ->
    fprintf ppf "Multiple constraints for type %a" longident s
  | Method_mismatch (l, ty, ty') ->
    wrap_printing_env env (fun () ->
        Printtyp.reset_and_mark_loops_list [ty; ty'];
        fprintf ppf "@[<hov>Method '%s' has type %a,@ which should be %a@]"
          (String_literal.encode_js_string l)
          Printtyp.type_expr ty Printtyp.type_expr ty')
  | Unbound_value lid -> (
    (* modified *)
    (match lid with
    | Ldot (outer, inner) ->
      Format.fprintf ppf "The value %s can't be found in %a" inner
        Printtyp.longident outer
    | other_ident ->
      Format.fprintf ppf "The value %a can't be found" Printtyp.longident
        other_ident);
    let did_spellcheck = spellcheck_value ppf env lid in
    (* For cases such as when the user refers to something that's a value with 
      a lowercase identifier in JS but a module in ReScript.
      
      'Console' is a typical example, where JS is `console.log` and ReScript is `Console.log`. *)
    (* TODO(codemods) Add codemod for refering to the module instead. *)
    let as_module =
      match lid with
      | Lident name -> (
        try
          Some
            (env
            |> Env.lookup_module ~load:false
                 (Lident (String.capitalize_ascii name)))
        with _ -> None)
      | _ -> None
    in
    match as_module with
    | None -> ()
    | Some module_path ->
      Format.fprintf ppf "@,@[<v 2>@,@[%s to use the module @{<info>%a@}?@]@]"
        (if did_spellcheck then "Or did you mean" else "Maybe you meant")
        Printtyp.path module_path)
  | Unbound_module lid -> (
    (* modified *)
    let spellcheck ?except () =
      super_spellcheck ?except ppf Env.fold_modules env lid |> ignore
    in
    (* For a module that moved out of the standard library or @rescript/react *)
    let print_other_causes () =
      Format.fprintf ppf
        "- If the error is in a dependency, update it to a version for \
         ReScript 13.@,\
         - If it's a module of your project, did you include the file's \
         directory to the \"sources\" in rescript.json?@,"
    in
    match lid with
    | Lident "Str" ->
      Format.fprintf ppf
        "@[@{<info>The module or file %a can't be found.@}@,\
         @,\
         Are you trying to use the standard library's Str?@ If you're \
         compiling to JavaScript,@ use @{<info>RegExp@} instead.@ Otherwise, \
         add str.cma to your ocamlc/ocamlopt command.@]"
        Printtyp.longident lid;
      spellcheck ()
    | Lident (("Jsx" | "JsxDOM" | "JsxDOMStyle" | "JsxEvent") as name) ->
      let replacement, package =
        match name with
        | "JsxDOM" -> ("ReactDOM", "@rescript/react-dom")
        | "JsxDOMStyle" -> ("ReactDOM.Style", "@rescript/react-dom")
        | "JsxEvent" -> ("ReactEvent", "@rescript/react-dom")
        | _ -> ("React", "@rescript/react")
      in
      Format.fprintf ppf
        "@[<v>@{<info>The module or file %s can't be found.@}@,\
         The standard library's %s was removed in ReScript 13. JSX libraries \
         now declare these types themselves.@,\
         - With React, use @{<info>%s@} from %s instead.@,"
        name name replacement package;
      print_other_causes ();
      spellcheck ()
    | Lident
        (("Dom" | "Dom_storage" | "Dom_storage2" | "Blob" | "File") as name)
    | Ldot (Lident "Stdlib", (("Blob" | "File") as name)) ->
      (* [Blob] and [File] were reached through the opened [Stdlib] *)
      let advice =
        match name with
        | "Dom" ->
          (* A class type coerces to another declaration of its class only
             when it states all of that declaration's superclasses, so the
             example states Element's *)
          "Use a DOM binding library (with React, ReactDOM.element), or \
           declare the classes with all their superclasses: \
           @instanceOf(\"EventTarget\") type eventTarget, then \
           @instanceOf(\"Node\") type node = private eventTarget, then \
           @instanceOf(\"Element\") type element = private node. For \
           Dom.Storage, bind localStorage and sessionStorage yourself."
        | "Blob" ->
          "Use the types of a DOM binding library, or declare the class, such \
           as @instanceOf(\"Blob\") type blob."
        | "File" ->
          "Use the types of a DOM binding library, or declare the class as a \
           subclass of Blob: @instanceOf(\"Blob\") type blob, then \
           @instanceOf(\"File\") type file = private blob."
        | _ ->
          "Use a DOM binding library, or bind localStorage and sessionStorage \
           yourself."
      in
      Format.fprintf ppf
        "@[<v>@{<info>The module or file %a can't be found.@}@,\
         The standard library's %s was removed in ReScript 13.@,\
         - %s@,"
        Printtyp.longident lid name advice;
      print_other_causes ();
      spellcheck ()
    | Lident (("ReactDOM" | "ReactEvent" | "RescriptReactRouter") as name) ->
      let package =
        match name with
        | "RescriptReactRouter" -> "@rescript/browser-router"
        | _ -> "@rescript/react-dom"
      in
      Format.fprintf ppf
        "@[<v>@{<info>The module or file %s can't be found.@}@,\
         - If you mean the React bindings, it moved from @@rescript/react to \
         the package @{<info>%s@}. Did you add that package to the \
         \"dependencies\" in rescript.json?@,"
        name package;
      print_other_causes ();
      (* [React] is near [ReactDOM], but never what is meant by it *)
      spellcheck ~except:["React"] ()
    | lid ->
      Format.fprintf ppf
        "@[<v>@{<info>The module or file %a can't be found.@}@,\
         @[<v 2>- If it's a third-party dependency:@,\
         - Did you add it to the \"dependencies\" or \"dev-dependencies\" in \
         rescript.json?@]@,\
         - Did you include the file's directory to the \"sources\" in \
         rescript.json?@,"
        Printtyp.longident lid;
      spellcheck ())
  | Unbound_constructor lid ->
    (* modified *)
    Format.fprintf ppf
      "@[<v>@{<info>The variant constructor %a can't be found.@}@,\
       @,\
       @[<v 2>- If it's defined in another module or file, bring it into scope \
       by:@,\
       @[- Prefixing it with said module name:@ @{<info>TheModule.%a@}@]@,\
       @[- Or specifying its type:@ @{<info>let theValue: TheModule.theType = \
       %a@}@]@]@,\
       - @[Constructors and modules are both capitalized.@ Did you want the \
       latter?@ Then instead of @{<dim>let foo = Bar@}, try @{<info>module Foo \
       = Bar@}.@]@]"
      Printtyp.longident lid Printtyp.longident lid Printtyp.longident lid;
    spellcheck ppf fold_constructors env lid
  | Unbound_label (lid, from_type) ->
    (* modified *)
    (match from_type with
    | Some {desc = Tconstr (p, _, _)} when Path.same p Predef.path_option ->
      (* TODO: Extend for nullable/null? *)
      Format.fprintf ppf
        "@[<v>You're trying to access the record field @{<info>%a@}, but the \
         value you're trying to access it on is an @{<info>option@}.@ You need \
         to unwrap the option first before accessing the record field.@,\
         @\n\
         Possible solutions:@,\
         @[- Use @{<info>Option.map@} to transform the option: \
         @{<info>xx->Option.map(field => field.%a)@}@]@,\
         @[- Or use @{<info>Option.getOr@} with a default: \
         @{<info>xx->Option.getOr(defaultRecord).%a@}@]@]"
        Printtyp.longident lid Printtyp.longident lid Printtyp.longident lid
    | Some {desc = Tconstr (p, _, _)} when Path.same p Predef.path_array ->
      Format.fprintf ppf
        "@[<v>You're trying to access the record field @{<info>%a@}, but the \
         value you're trying to access it on is an @{<info>array@}.@ You need \
         to access an individual element of the array if you want to access an \
         individual record field.@]"
        Printtyp.longident lid
    | Some ({desc = Tconstr (_p, _, _)} as t1) ->
      Format.fprintf ppf
        "@[<v>You're trying to access the record field @{<info>%a@}, but the \
         thing you're trying to access it on is not a record. @,\n\
         The type of the thing you're trying to access it on is:@,\n\
         %a@,\n\
         @,\
         Only records have fields that can be accessed with dot notation.@]"
        Printtyp.longident lid Error_message_utils.type_expr t1
    | None | Some _ ->
      Format.fprintf ppf
        "@[<v>@{<info>%a@} refers to a record field, but no corresponding \
         record type is in scope.@,\
         @,\
         If it's defined in another module or file, bring it into scope by:@,\
         @[- Prefixing the field name with the module name:@ \
         @{<info>TheModule.%a@}@]@,\
         @[- Or specifying the record type explicitly:@ @{<info>let theValue: \
         TheModule.theType = {%a: VALUE}@}@]@]"
        Printtyp.longident lid Printtyp.longident lid Printtyp.longident lid);
    spellcheck ppf fold_labels env lid
  | Unbound_modtype lid ->
    fprintf ppf "Unbound module type %a" longident lid;
    spellcheck ppf fold_modtypes env lid
  | Illegal_reference_to_recursive_module ->
    fprintf ppf "Illegal recursive module reference"
  | Access_functor_as_structure lid ->
    fprintf ppf "The module %a is a functor, not a structure" longident lid
  | Cannot_scrape_alias (lid, p) ->
    fprintf ppf "The module %a is an alias for module %a, which is missing"
      longident lid path p
  | Opened_object nm ->
    fprintf ppf "Illegal open object type%a"
      (fun ppf -> function
        | Some p -> fprintf ppf "@ %a" path p
        | None -> fprintf ppf "")
      nm
  | Not_an_object ty ->
    Printtyp.reset_and_mark_loops ty;
    fprintf ppf "@[The type %a@ is not an object type@]" Printtyp.type_expr ty

let () =
  Loc_report.register_error_of_exn (function
    | Error (loc, env, err) ->
      Some (Loc_report.error_of_printer loc (report_error env) err)
    | Error_forward err -> Some err
    | _ -> None)
