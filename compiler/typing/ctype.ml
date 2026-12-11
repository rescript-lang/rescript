(**************************************************************************)
(*                                                                        *)
(*                                 OCaml                                  *)
(*                                                                        *)
(*  Xavier Leroy and Jerome Vouillon, projet Cristal, INRIA Rocquencourt  *)
(*                                                                        *)
(*   Copyright 1996 Institut National de Recherche en Informatique et     *)
(*     en Automatique.                                                    *)
(*                                                                        *)
(*   All rights reserved.  This file is distributed under the terms of    *)
(*   the GNU Lesser General Public License version 2.1, with the          *)
(*   special exception on linking described in the file LICENSE.          *)
(*                                                                        *)
(**************************************************************************)

(* Operations on core types *)

open Asttypes
open Types
open Btype

(*
   Type manipulation after type inference
   ======================================
   If one wants to manipulate a type after type inference (for
   instance, during code generation or in the debugger), one must
   first make sure that the type levels are correct, using the
   function [correct_levels]. Then, this type can be correctly
   manipulated by [apply], [expand_head] and [moregeneral].
*)

(*
   General notes
   =============
   - As much sharing as possible should be kept : it makes types
     smaller and better abbreviated.
     When necessary, some sharing can be lost. Types will still be
     printed correctly (+++ TO DO...), and abbreviations defined by a
     class do not depend on sharing thanks to constrained
     abbreviations. (Of course, even if some sharing is lost, typing
     will still be correct.)
   - All nodes of a type have a level : that way, one know whether a
     node need to be duplicated or not when instantiating a type.
   - Levels of a type are decreasing (generic level being considered
     as greatest).
   - The level of a type constructor is superior to the binding
     time of its path.
   - Recursive types without limitation should be handled (even if
     there is still an occur check). This avoid treating specially the
     case for objects, for instance. Furthermore, the occur check
     policy can then be easily changed.
*)

(**** Errors ****)
type type_pairs = (type_expr * type_expr) list

exception Unify of type_pairs

type subtype_context =
  | Generic of {error_code: string}
  | Coercion_target_variant_not_unboxed of {
      variant_name: Path.t;
      primitive: Path.t;
    }
  | Coercion_target_variant_does_not_cover_type of {
      variant_name: Path.t;
      primitive: Path.t;
      unboxed: bool;
    }
  | Coercion_with_bool_or_unit of {typename: Path.t}
  | Coercion_from_unknown
  | Coercion_to_unknown
  | Variant_constructor_runtime_representation_mismatch of {
      variant_name: Path.t;
      issues: Variant_coercion.variant_runtime_representation_issue list;
    }
  | Variant_constructor_tag_mismatch of {
      left_variant_name: Path.t;
      right_variant_name: Path.t;
      constructor_name: string;
      left_tag: Variant_runtime.literal_tag;
      right_tag: Variant_runtime.literal_tag;
    }
  | Variant_constructor_payload_mismatch of {
      left_variant_name: Path.t;
      right_variant_name: Path.t;
      constructor_name: string;
      payloads: (type_expr list * type_expr list) option;
    }
  | Variant_configurations_mismatch of {
      left_variant_name: Path.t;
      right_variant_name: Path.t;
      issue: Variant_coercion.variant_configuration_issue;
    }
  | Different_type_kinds of {
      left_typename: Path.t;
      right_typename: Path.t;
      left_type_kind: type_kind;
      right_type_kind: type_kind;
    }
  | Record_fields_mismatch of {
      left_record_name: Path.t;
      right_record_name: Path.t;
      issues: Record_coercion.record_field_subtype_violation list;
    }
  | Coercion_into_private_type of {typename: Path.t}
  | Class_not_stated of {
      source: Path.t;
      source_class: Variant_runtime.Instance.class_name;
      source_ancestors: Variant_runtime.Instance.class_name list;
      target: Path.t;
      target_class: Variant_runtime.Instance.class_name;
      target_ancestors: Variant_runtime.Instance.class_name list;
      missing: Variant_runtime.Instance.class_name list;
    }
  | Class_of_relative_module of {
      target: Path.t;
      class_name: Variant_runtime.Instance.class_name;
    }
  | Record_array_mismatch of {
      array_record_name: Path.t;
      object_record_name: Path.t;
    }

exception Subtype of type_pairs * type_pairs * subtype_context option

exception Cannot_expand

exception Cannot_apply

(**** Type level management ****)

type level_refs = {
  current: int ref;
  nongen: int ref;
  global: int ref;
  saved: (int * int) list ref;
}

(* Type inference nests definition levels. The nesting stack must belong to
   the domain doing the inference; another request can enter or leave a
   definition while this one is still typing. *)
let level_refs =
  Request_local.new_key (fun () ->
      {current = ref 0; nongen = ref 0; global = ref 1; saved = ref []})

let current_level () = (Domain.DLS.get level_refs).current
let nongen_level () = (Domain.DLS.get level_refs).nongen
let global_level () = (Domain.DLS.get level_refs).global
let saved_level () = (Domain.DLS.get level_refs).saved

type levels = {
  current_level: int;
  nongen_level: int;
  global_level: int;
  saved_level: (int * int) list;
}
let save_levels () =
  {
    current_level = !(current_level ());
    nongen_level = !(nongen_level ());
    global_level = !(global_level ());
    saved_level = !(saved_level ());
  }
let set_levels l =
  current_level () := l.current_level;
  nongen_level () := l.nongen_level;
  global_level () := l.global_level;
  saved_level () := l.saved_level

let get_current_level () = !(current_level ())
let init_def level =
  current_level () := level;
  nongen_level () := level
let begin_def () =
  saved_level () :=
    (!(current_level ()), !(nongen_level ())) :: !(saved_level ());
  incr (current_level ());
  nongen_level () := !(current_level ())
let end_def () =
  let cl, nl = List.hd !(saved_level ()) in
  saved_level () := List.tl !(saved_level ());
  current_level () := cl;
  nongen_level () := nl

let reset_global_level () = global_level () := !(current_level ()) + 1
let increase_global_level () =
  let gl = !(global_level ()) in
  global_level () := !(current_level ());
  gl
let restore_global_level gl = global_level () := gl

(**** Whether a path points to an object type (with hidden row variable) ****)
let is_object_type path =
  let name =
    match path with
    | Path.Pident id -> Ident.name id
    | Path.Pdot (_, s, _) -> s
    | Path.Papply _ -> assert false
  in
  name.[0] = '#'

(**** Control tracing of GADT instances *)

let trace_gadt_instances_key = Request_local.new_key (fun () -> ref false)
let trace_gadt_instances () = Domain.DLS.get trace_gadt_instances_key
let check_trace_gadt_instances env =
  (not !(trace_gadt_instances ()))
  && Env.has_local_constraints env
  &&
  (trace_gadt_instances () := true;
   cleanup_abbrev ();
   true)

let reset_trace_gadt_instances b = if b then trace_gadt_instances () := false

let wrap_trace_gadt_instances env f x =
  let b = check_trace_gadt_instances env in
  let y = f x in
  reset_trace_gadt_instances b;
  y

(**** Abbreviations without parameters ****)
(* Shall reset after generalizing *)

let simple_abbrevs_key = Request_local.new_key (fun () -> ref Mnil)
let simple_abbrevs () = Domain.DLS.get simple_abbrevs_key

let proper_abbrevs path tl abbrev =
  if tl <> [] || !(trace_gadt_instances ()) || is_object_type path then abbrev
  else simple_abbrevs ()

(**** Some type creators ****)

(* Re-export generic type creators *)

let newty2 = Btype.newty2
let newty desc = newty2 !(current_level ()) desc

let newvar ?name () = newty2 !(current_level ()) (Tvar name)
let newvar2 ?name level = newty2 level (Tvar name)
let new_global_var ?name () = newty2 !(global_level ()) (Tvar name)

let newobj fields = newty (Tobject fields)

let newconstr path tyl = newty (Tconstr (path, tyl, ref Mnil))

let none = newty (Ttuple []) (* Clearly ill-formed type *)

(**** Representative of a type ****)

(* Re-export repr *)
let repr = repr

(**** Type maps ****)

module Type_pairs = Hashtbl.Make (struct
  type t = type_expr * type_expr
  let equal (t1, t1') (t2, t2') = t1 == t2 && t1' == t2'
  let hash (t, t') = t.id + (93 * t'.id)
end)

(**** unification mode ****)

type unification_mode =
  | Expression (* unification in expression *)
  | Pattern (* unification in pattern which may add local constraints *)

(* These flags are dynamically scoped during pattern unification. A parallel
   request must not observe another domain's pattern mode or equations. *)
type unification_settings = {
  mode: unification_mode ref;
  equations: bool ref;
  injective: bool ref;
}

let unification_settings =
  Request_local.new_key (fun () ->
      {mode = ref Expression; equations = ref false; injective = ref false})

let umode () = (Domain.DLS.get unification_settings).mode
let generate_equations () = (Domain.DLS.get unification_settings).equations
let assume_injective () = (Domain.DLS.get unification_settings).injective
let set_mode_pattern ~generate ~injective f =
  let old_unification_mode = !(umode ())
  and old_gen = !(generate_equations ())
  and old_inj = !(assume_injective ()) in
  try
    umode () := Pattern;
    generate_equations () := generate;
    assume_injective () := injective;
    let ret = f () in
    umode () := old_unification_mode;
    generate_equations () := old_gen;
    assume_injective () := old_inj;
    ret
  with e ->
    umode () := old_unification_mode;
    generate_equations () := old_gen;
    assume_injective () := old_inj;
    raise e

(*** Checks for type definitions ***)

let in_current_module = function
  | Path.Pident _ -> true
  | Path.Pdot _ | Path.Papply _ -> false

let in_pervasives p =
  in_current_module p
  &&
    try
      ignore (Env.find_type p (Env.initial_safe_string ()));
      true
    with Not_found -> false

let is_datatype decl =
  match decl.type_kind with
  | Type_record _ | Type_variant _ | Type_open -> true
  | Type_abstract -> false

(**********************************************)
(*  Miscellaneous operations on object types  *)
(**********************************************)

type field_info = {
  f_name: string;
  f_mut: Types.field_mutability ref;
      (* the field's cell as stored; read its class value with
         [Btype.mutability_repr] *)
  f_typ: Types.type_expr;
}

type fields = field_info list
(**** Object field manipulation. ****)

let object_fields ty =
  match (repr ty).desc with
  | Tobject fields -> fields
  | _ -> assert false

let flatten_fields (ty : Types.type_expr) : fields * _ =
  let rec flatten (l : fields) ty =
    let ty = repr ty in
    match ty.desc with
    | Tfield {name; mutability; typ; rest} ->
      flatten ({f_name = name; f_mut = mutability; f_typ = typ} :: l) rest
    | _ -> (l, ty)
  in
  let l, r = flatten [] ty in
  (List.sort (fun f f' -> compare f.f_name f'.f_name) l, r)

let build_fields level =
  List.fold_right (fun {f_name; f_mut; f_typ} rest ->
      newty2 level
        (Tfield {name = f_name; mutability = f_mut; typ = f_typ; rest}))

let associate_fields (fields1 : fields) (fields2 : fields) : _ * fields * fields
    =
  let rec associate p s s' : fields * fields -> _ = function
    | l, [] -> (List.rev p, List.rev s @ l, List.rev s')
    | [], l' -> (List.rev p, List.rev s, List.rev s' @ l')
    | f :: r, f' :: r' when f.f_name = f'.f_name ->
      associate ((f, f') :: p) s s' (r, r')
    | f :: r, (f' :: _ as l') when f.f_name < f'.f_name ->
      associate p (f :: s) s' (r, l')
    | l, f' :: r' (* when name > name' *) -> associate p s (f' :: s') (l, r')
  in
  associate [] [] [] (fields1, fields2)

(**** Check whether an object is open ****)

(* +++ The abbreviation should eventually be expanded *)
let rec object_row ty =
  let ty = repr ty in
  match ty.desc with
  | Tobject t -> object_row t
  | Tfield {rest = t} -> object_row t
  | _ -> ty

let object_row_is_structurally_open ty =
  match (object_row ty).desc with
  | Tvar _ | Tunivar _ | Tconstr _ -> true
  | _ -> false

let concrete_object ty =
  match (object_row ty).desc with
  | Tvar _ -> false
  | _ -> true

(**** Close an object ****)

type row_fields = (Asttypes.label * Types.row_field) list
type row_pairs = (Asttypes.label * Types.row_field * Types.row_field) list
let sort_row_fields : row_fields -> row_fields =
  List.sort (fun (p, _) (q, _) -> compare (p : string) q)

let rec merge_rf (r1 : row_fields) (r2 : row_fields) (pairs : row_pairs)
    (fi1 : row_fields) (fi2 : row_fields) =
  match (fi1, fi2) with
  | ((l1, f1) as p1) :: fi1', ((l2, f2) as p2) :: fi2' ->
    if l1 = l2 then merge_rf r1 r2 ((l1, f1, f2) :: pairs) fi1' fi2'
    else if l1 < l2 then merge_rf (p1 :: r1) r2 pairs fi1' fi2
    else merge_rf r1 (p2 :: r2) pairs fi1 fi2'
  | [], _ -> (List.rev r1, List.rev_append r2 fi2, pairs)
  | _, [] -> (List.rev_append r1 fi1, List.rev r2, pairs)

let merge_row_fields (fi1 : row_fields) (fi2 : row_fields) :
    row_fields * row_fields * row_pairs =
  match (fi1, fi2) with
  | [], _ | _, [] -> (fi1, fi2, [])
  | [p1], _ when not (List.mem_assoc (fst p1) fi2) -> (fi1, fi2, [])
  | _, [p2] when not (List.mem_assoc (fst p2) fi1) -> (fi1, fi2, [])
  | _ -> merge_rf [] [] [] (sort_row_fields fi1) (sort_row_fields fi2)

let rec filter_row_fields erase = function
  | [] -> []
  | ((_l, f) as p) :: fi -> (
    let fi = filter_row_fields erase fi in
    match row_field_repr f with
    | Rabsent -> fi
    | Reither (_, _, false, e) when erase ->
      set_row_field e Rabsent;
      fi
    | _ -> p :: fi)

(**************************************)
(*  Check genericity of type schemes  *)
(**************************************)

exception Non_closed of type_expr * bool

let free_variables_ref_key = Request_local.new_key (fun () -> ref [])
let free_variables_ref () = Domain.DLS.get free_variables_ref_key

let rec free_vars_rec real ty =
  let ty = repr ty in
  if ty.level >= lowest_level then (
    ty.level <- pivot_level - ty.level;
    match ty.desc with
    | Tvar _ -> free_variables_ref () := (ty, real) :: !(free_variables_ref ())
    | Tobject ty -> free_vars_rec false ty
    | Tfield {typ = ty1; rest = ty2} ->
      free_vars_rec true ty1;
      free_vars_rec false ty2
    | Tvariant row ->
      let row = row_repr row in
      iter_row (free_vars_rec true) row;
      if not (static_row row) then free_vars_rec false row.row_more
    | _ -> iter_type_expr (free_vars_rec true) ty)

let free_vars ty =
  free_variables_ref () := [];
  free_vars_rec true ty;
  let res = !(free_variables_ref ()) in
  free_variables_ref () := [];
  res

let free_variables ty =
  let tl = List.map fst (free_vars ty) in
  unmark_type ty;
  tl

let closed_type ty =
  match free_vars ty with
  | [] -> ()
  | (v, real) :: _ -> raise (Non_closed (v, real))

let closed_parameterized_type params ty =
  List.iter mark_type params;
  let ok =
    try
      closed_type ty;
      true
    with Non_closed _ -> false
  in
  List.iter unmark_type params;
  unmark_type ty;
  ok

let closed_type_decl decl =
  try
    List.iter mark_type decl.type_params;
    (match decl.type_kind with
    | Type_abstract -> ()
    | Type_variant (v, _) ->
      List.iter
        (fun {cd_args; cd_res; _} ->
          match cd_res with
          | Some _ -> ()
          | None -> (
            match cd_args with
            | Cstr_tuple l -> List.iter closed_type l
            | Cstr_record l -> List.iter (fun l -> closed_type l.ld_type) l))
        v
    | Type_record (r, _rep) -> List.iter (fun l -> closed_type l.ld_type) r
    | Type_open -> ());
    (match decl.type_manifest with
    | None -> ()
    | Some ty -> closed_type ty);
    unmark_type_decl decl;
    None
  with Non_closed (ty, _) ->
    unmark_type_decl decl;
    Some ty

let closed_extension_constructor ext =
  try
    List.iter mark_type ext.ext_type_params;
    (match ext.ext_ret_type with
    | Some _ -> ()
    | None -> iter_type_expr_cstr_args closed_type ext.ext_args);
    unmark_extension_constructor ext;
    None
  with Non_closed (ty, _) ->
    unmark_extension_constructor ext;
    Some ty

(**********************)
(*  Type duplication  *)
(**********************)

(* Duplicate a type, preserving only type variables *)
let duplicate_type ty = Subst.type_expr Subst.identity ty

(*****************************)
(*  Type level manipulation  *)
(*****************************)

(*
   It would be a bit more efficient to remove abbreviation expansions
   rather than generalizing them: these expansions will usually not be
   used anymore. However, this is not possible in the general case, as
   [expand_abbrev] (via [subst]) requires these expansions to be
   preserved. Does it worth duplicating this code ?
*)
let rec generalize ty =
  let ty = repr ty in
  if ty.level > !(current_level ()) && ty.level <> generic_level then (
    set_level ty generic_level;
    (match ty.desc with
    | Tconstr (_, _, abbrev) -> iter_abbrev generalize !abbrev
    | _ -> ());
    iter_type_expr generalize ty)

let generalize ty =
  simple_abbrevs () := Mnil;
  generalize ty

(* Generalize the structure and lower the variables *)

let rec generalize_structure var_level ty =
  let ty = repr ty in
  if ty.level <> generic_level then
    if is_Tvar ty && ty.level > var_level then set_level ty var_level
    else if
      ty.level > !(current_level ())
      &&
      match ty.desc with
      | Tconstr (p, _, abbrev) ->
        (not (is_object_type p))
        &&
        (abbrev := Mnil;
         true)
      | _ -> true
    then (
      set_level ty generic_level;
      iter_type_expr (generalize_structure var_level) ty)

let generalize_structure var_level ty =
  simple_abbrevs () := Mnil;
  generalize_structure var_level ty

let forward_try_expand_once =
  (* Forward declaration *)
  ref (fun _env _ty -> raise Cannot_expand)

(*
   Lower the levels of a type (assume [level] is not
   [generic_level]).
*)
(*
    The level of a type constructor must be greater than its binding
    time. That way, a type constructor cannot escape the scope of its
    definition, as would be the case in
      let x = ref []
      module M = struct type t let _ = (x : t list ref) end
    (without this constraint, the type system would actually be unsound.)
*)
let get_level env p =
  try
    match (Env.find_type p env).type_newtype_level with
    | None -> Path.binding_time p
    | Some (x, _) -> x
  with Not_found ->
    (* no newtypes in predef *)
    Path.binding_time p

let rec normalize_package_path env p =
  let t = try (Env.find_modtype p env).mtd_type with Not_found -> None in
  match t with
  | Some (Mty_ident p) -> normalize_package_path env p
  | Some (Mty_signature _ | Mty_functor _ | Mty_alias _) | None -> (
    match p with
    | Path.Pdot (p1, s, n) ->
      (* For module aliases *)
      let p1' = Env.normalize_path None env p1 in
      if Path.same p1 p1' then p
      else normalize_package_path env (Path.Pdot (p1', s, n))
    | _ -> p)

let rec update_level env level expand ty =
  let ty = repr ty in
  if ty.level > level then (
    (match Env.gadt_instance_level env ty with
    | Some lv -> if level < lv then raise (Unify [(ty, newvar2 level)])
    | None -> ());
    match ty.desc with
    | Tconstr (p, _tl, _abbrev) when level < get_level env p -> (
      (* Try first to replace an abbreviation by its expansion. *)
      try
        (* if is_newtype env p then raise Cannot_expand; *)
        link_type ty (!forward_try_expand_once env ty);
        update_level env level expand ty
      with Cannot_expand ->
        (* +++ Levels should be restored... *)
        (* Format.printf "update_level: %i < %i@." level (get_level env p); *)
        if level < get_level env p then raise (Unify [(ty, newvar2 level)]);
        iter_type_expr (update_level env level expand) ty)
    | Tconstr (_, _ :: _, _) when expand -> (
      try
        link_type ty (!forward_try_expand_once env ty);
        update_level env level expand ty
      with Cannot_expand ->
        set_level ty level;
        iter_type_expr (update_level env level expand) ty)
    | Tpackage (p, nl, tl) when level < Path.binding_time p ->
      let p' = normalize_package_path env p in
      if Path.same p p' then raise (Unify [(ty, newvar2 level)]);
      log_type ty;
      ty.desc <- Tpackage (p', nl, tl);
      update_level env level expand ty
    | Tvariant row ->
      let row = row_repr row in
      (match row.row_name with
      | Some (p, _tl) when level < get_level env p ->
        log_type ty;
        ty.desc <- Tvariant {row with row_name = None}
      | _ -> ());
      set_level ty level;
      iter_type_expr (update_level env level expand) ty
    | _ ->
      set_level ty level;
      (* XXX what about abbreviations in Tconstr ? *)
      iter_type_expr (update_level env level expand) ty)

(* First try without expanding, then expand everything,
   to avoid combinatorial blow-up *)
let update_level env level ty =
  let ty = repr ty in
  if ty.level > level then (
    let snap = snapshot () in
    try update_level env level false ty
    with Unify _ ->
      backtrack snap;
      update_level env level true ty)

(* Generalize and lower levels of contravariant branches simultaneously *)

let rec generalize_expansive env var_level visited ty =
  let ty = repr ty in
  if ty.level = generic_level || ty.level <= var_level then ()
  else if not (Hashtbl.mem visited ty.id) then (
    Hashtbl.add visited ty.id ();
    match ty.desc with
    | Tconstr (path, tyl, abbrev) ->
      let variance =
        try (Env.find_type path env).type_variance
        with Not_found -> List.map (fun _ -> Variance.may_inv) tyl
      in
      abbrev := Mnil;
      List.iter2
        (fun v t ->
          if Variance.(mem May_weak v) then generalize_structure var_level t
          else generalize_expansive env var_level visited t)
        variance tyl
    | Tpackage (_, _, tyl) -> List.iter (generalize_structure var_level) tyl
    | Tarrow (params, ret) ->
      List.iter
        (fun ({typ} : Types.arg) -> generalize_structure var_level typ)
        params;
      generalize_expansive env var_level visited ret
    | _ -> iter_type_expr (generalize_expansive env var_level visited) ty)

let generalize_expansive env ty =
  simple_abbrevs () := Mnil;
  try generalize_expansive env !(nongen_level ()) (Hashtbl.create 7) ty
  with Unify ([(_, ty')] as tr) -> raise (Unify ((ty, ty') :: tr))

let generalize_structure ty = generalize_structure !(current_level ()) ty

(* Correct the levels of type [ty]. *)
let correct_levels ty = duplicate_type ty

(* Only generalize the type ty0 in ty *)
type inv_type_expr = {
  inv_type: type_expr;
  mutable inv_parents: inv_type_expr list;
}

let rec inv_type hash pty ty =
  let ty = repr ty in
  try
    let inv = Type_hash.find hash ty in
    inv.inv_parents <- pty @ inv.inv_parents
  with Not_found ->
    let inv = {inv_type = ty; inv_parents = pty} in
    Type_hash.add hash ty inv;
    iter_type_expr (inv_type hash [inv]) ty

let compute_univars ty =
  let inverted = Type_hash.create 17 in
  inv_type inverted [] ty;
  let node_univars = Type_hash.create 17 in
  let rec add_univar univ inv =
    match inv.inv_type.desc with
    | Tpoly (_ty, tl) when List.memq univ (List.map repr tl) -> ()
    | _ -> (
      try
        let univs = Type_hash.find node_univars inv.inv_type in
        if not (Type_set.mem univ !univs) then (
          univs := Type_set.add univ !univs;
          List.iter (add_univar univ) inv.inv_parents)
      with Not_found ->
        Type_hash.add node_univars inv.inv_type (ref (Type_set.singleton univ));
        List.iter (add_univar univ) inv.inv_parents)
  in
  Type_hash.iter
    (fun ty inv -> if is_Tunivar ty then add_univar ty inv)
    inverted;
  fun ty ->
    try !(Type_hash.find node_univars ty) with Not_found -> Type_set.empty

(*******************)
(*  Instantiation  *)
(*******************)

let rec find_repr p1 = function
  | Mnil -> None
  | Mcons (Public, p2, ty, _, _) when Path.same p1 p2 -> Some ty
  | Mcons (_, _, _, _, rem) -> find_repr p1 rem
  | Mlink {contents = rem} -> find_repr p1 rem

(*
   Ordinary instantiation copies generic nodes and reuses non-generic nodes.
   Pattern typing can pass [partial] to copy selected non-generic nodes as
   fresh variables as well. [env] does not affect that choice; when local GADT
   constraints are present, it only records the corresponding fresh instance.

   A copied source node is temporarily marked with [Tsubst]. These marks are
   visible to nested copy operations, which is intentional: copies made in the
   same operation can preserve graph sharing. [with_copy_session] restores the
   marks and the temporary mutability links installed by [copy_type_desc].
*)

let abbreviations_key = Request_local.new_key (fun () -> ref (ref Mnil))
let abbreviations () = Domain.DLS.get abbreviations_key
(* Abbreviation memorized. *)

(* partial: we may not wish to copy the non generic types
   before we call type_pat *)
let rec copy ?env ?partial ?keep_names ty =
  let copy = copy ?env ?partial ?keep_names in
  let ty = repr ty in
  match ty.desc with
  | Tsubst ty -> ty
  | _ ->
    if ty.level <> generic_level && partial = None then ty
    else
      (* We only forget types that are non generic and do not contain
         free univars *)
      let forget =
        if ty.level = generic_level then generic_level
        else
          match partial with
          | None -> assert false
          | Some (free_univars, keep) ->
            if Type_set.is_empty (free_univars ty) then
              if keep then ty.level else !(current_level ())
            else generic_level
      in
      if forget <> generic_level then newty2 forget (Tvar None)
      else
        let desc = ty.desc in
        save_desc ty desc;
        let t = newvar () in
        (* Stub *)
        (match env with
        | Some env when Env.has_local_constraints env -> (
          match Env.gadt_instance_level env ty with
          | Some lv -> Env.add_gadt_instances env lv [t]
          | None -> ())
        | _ -> ());
        ty.desc <- Tsubst t;
        t.desc <-
          (match desc with
          | Tconstr (p, tl, _) -> (
            let abbrevs = proper_abbrevs p tl !(abbreviations ()) in
            match find_repr p !abbrevs with
            | Some ty when repr ty != t -> Tlink ty
            | _ ->
              (*
             One must allocate a new reference, so that abbrevia-
             tions belonging to different branches of a type are
             independent.
             Moreover, a reference containing a [Mcons] must be
             shared, so that the memorized expansion of an abbrevi-
             ation can be released by changing the content of just
             one reference.
          *)
              Tconstr
                ( p,
                  List.map copy tl,
                  ref
                    (match !(!(abbreviations ())) with
                    | Mcons _ -> Mlink !(abbreviations ())
                    | abbrev -> abbrev) ))
          | Tvariant row0 -> (
            let row = row_repr row0 in
            let more = repr row.row_more in
            (* We must substitute in a subtle way *)
            (* Tsubst takes a tuple containing the row var and the variant *)
            match more.desc with
            | Tsubst {desc = Ttuple [_; ty2]} ->
              (* This variant type has been already copied *)
              ty.desc <- Tsubst ty2;
              (* avoid Tlink in the new type *)
              Tlink ty2
            | _ ->
              (* If the row variable is not generic, we must keep it *)
              let keep = more.level <> generic_level in
              let more' =
                match more.desc with
                | Tsubst ty -> ty
                | Tconstr _ | Tnil ->
                  if keep then save_desc more more.desc;
                  copy more
                | Tvar _ | Tunivar _ ->
                  save_desc more more.desc;
                  if keep then more else newty more.desc
                | _ -> assert false
              in
              let row =
                match repr more' with
                (* PR#6163 *)
                | {desc = Tconstr _} when not row.row_fixed ->
                  {row with row_fixed = true}
                | _ -> row
              in
              (* Open row if partial for pattern and contains Reither *)
              let more', row =
                match partial with
                | Some (free_univars, false) ->
                  let more' =
                    if more.id != more'.id then more'
                    else
                      let lv =
                        if keep then more.level else !(current_level ())
                      in
                      newty2 lv (Tvar None)
                  in
                  let not_reither (_, f) =
                    match row_field_repr f with
                    | Reither _ -> false
                    | _ -> true
                  in
                  if
                    row.row_closed && (not row.row_fixed)
                    && Type_set.is_empty (free_univars ty)
                    && not (List.for_all not_reither row.row_fields)
                  then
                    ( more',
                      {
                        row_fields = List.filter not_reither row.row_fields;
                        row_more = more';
                        row_closed = false;
                        row_fixed = false;
                        row_name = None;
                      } )
                  else (more', row)
                | _ -> (more', row)
              in
              (* Register new type first for recursion *)
              more.desc <- Tsubst (newgenty (Ttuple [more'; t]));
              (* Return a new copy *)
              Tvariant (copy_row copy true row keep more'))
          | Tobject ty1 when partial <> None -> Tobject (copy ty1)
          | _ -> copy_type_desc ?keep_names copy desc);
        t

let simple_copy t = copy t

(**** Variants of instantiations ****)

let gadt_env env = if Env.has_local_constraints env then Some env else None

(* Whether [copy] returns the representative [ty] as it is: it is neither
   generic nor marked by an enclosing copy session. Instantiating such a node
   needs no copy session of its own. *)
let is_own_instance ty =
  ty.level <> generic_level
  &&
  match ty.desc with
  | Tsubst _ -> false
  | _ -> true

let instance ?partial env sch =
  let root = repr sch in
  if Option.is_none partial && is_own_instance root then root
  else
    with_copy_session (fun () ->
        let env = gadt_env env in
        let partial =
          match partial with
          | None -> None
          | Some keep -> Some (compute_univars sch, keep)
        in
        copy ?env ?partial sch)

let instance_def sch =
  let root = repr sch in
  if is_own_instance root then root else with_copy_session (fun () -> copy sch)

let instance_list env schl =
  with_copy_session (fun () ->
      let env = gadt_env env in
      List.map (fun t -> copy ?env t) schl)

(* The next index for each base name, and the names already given *)
let reified_var_counter_key =
  Request_local.new_key (fun () -> ref (Vars.empty, Misc.String_set.empty))
let reified_var_counter () = Domain.DLS.get reified_var_counter_key
let reset_reified_var_counter () =
  reified_var_counter () := (Vars.empty, Misc.String_set.empty)

(* names given to new type constructors.
   Used for existential types and
   local constraints. A numbered name can equal a base name ending in
   digits, as [$a1] for the second ['a] and the first ['a1], so names
   already given are skipped. *)
let get_new_abstract_name s =
  let counters, used = !(reified_var_counter ()) in
  let name index =
    if index = 0 && s <> "" && s.[String.length s - 1] <> '$' then s
    else Printf.sprintf "%s%d" s index
  in
  let rec first_free index =
    if Misc.String_set.mem (name index) used then first_free (index + 1)
    else index
  in
  let index = first_free (try Vars.find s counters + 1 with Not_found -> 0) in
  let name = name index in
  reified_var_counter () :=
    (Vars.add s index counters, Misc.String_set.add name used);
  name

let new_declaration newtype manifest =
  {
    type_params = [];
    type_arity = 0;
    type_kind = Type_abstract;
    type_private = Public;
    type_manifest = manifest;
    type_variance = [];
    type_newtype_level = newtype;
    type_loc = Location.none;
    type_attributes = [];
    type_immediate = false;
    type_representation = Boxed;
    type_shape = Unstated;
    type_inlined_types = [];
  }

(* The constructor binding each existential type created by
   [instance_constructor], by the stamp of its identifier, for explaining an
   escaping one. Names are not unique: their counter is reset per binding. *)
let existential_constructors_key =
  Request_local.new_key (fun () -> Hashtbl.create 8)
let existential_constructor id =
  Hashtbl.find_opt
    (Domain.DLS.get existential_constructors_key)
    (Ident.binding_time id)

let instance_constructor ?in_pattern cstr =
  with_copy_session (fun () ->
      (match in_pattern with
      | None -> ()
      | Some (env, newtype_lev) ->
        let process existential =
          let decl = new_declaration (Some (newtype_lev, newtype_lev)) None in
          (* [$a] for the variable ['a], numbered when the name is taken,
             so that distinct existentials print differently *)
          let name =
            match repr existential with
            | {desc = Tvar (Some name)} -> "$" ^ name
            | _ -> "$" ^ cstr.cstr_name
          in
          let id = Ident.create (get_new_abstract_name name) in
          Hashtbl.replace
            (Domain.DLS.get existential_constructors_key)
            (Ident.binding_time id) cstr.cstr_name;
          let path = Path.Pident id in
          let new_env = Env.add_local_type path decl !env in
          env := new_env;
          let to_unify = newty (Tconstr (path, [], ref Mnil)) in
          let tv = copy existential in
          assert (is_Tvar tv);
          link_type tv to_unify
        in
        List.iter process cstr.cstr_existentials);
      let ty_res = copy cstr.cstr_res in
      let ty_args = List.map simple_copy cstr.cstr_args in
      (ty_args, ty_res))

let instance_parameterized_type ?keep_names sch_args sch =
  with_copy_session (fun () ->
      let ty_args = List.map (fun t -> copy ?keep_names t) sch_args in
      let ty = copy sch in
      (ty_args, ty))

let map_kind f = function
  | Type_abstract -> Type_abstract
  | Type_open -> Type_open
  | Type_variant (cl, layout) ->
    Type_variant
      ( List.map
          (fun c ->
            {
              c with
              cd_args = map_type_expr_cstr_args f c.cd_args;
              cd_res = Option.map f c.cd_res;
            })
          cl,
        layout )
  | Type_record (fl, rr) ->
    Type_record (List.map (fun l -> {l with ld_type = f l.ld_type}) fl, rr)

let instance_declaration decl =
  with_copy_session (fun () ->
      {
        decl with
        type_params = List.map simple_copy decl.type_params;
        type_manifest = Option.map simple_copy decl.type_manifest;
        type_kind = map_kind simple_copy decl.type_kind;
      })

(**** Instantiation for types with free universal variables ****)

let rec diff_list l1 l2 =
  if l1 == l2 then []
  else
    match l1 with
    | [] -> invalid_arg "Ctype.diff_list"
    | a :: l1 -> a :: diff_list l1 l2

let conflicts free bound =
  let bound = List.map repr bound in
  Type_set.exists (fun t -> List.memq (repr t) bound) free

let delayed_copy_key = Request_local.new_key (fun () -> ref [])
let delayed_copy () = Domain.DLS.get delayed_copy_key
(* copying to do later *)

(* Copy without sharing until there are no free univars left *)
(* all free univars must be included in [visited]            *)
let rec copy_sep fixed free bound visited ty =
  let ty = repr ty in
  let univars = free ty in
  if Type_set.is_empty univars then (
    if ty.level <> generic_level then ty
    else
      let t = newvar () in
      delayed_copy () := lazy (t.desc <- Tlink (copy ty)) :: !(delayed_copy ());
      t)
  else
    try
      let t, bound_t = List.assq ty visited in
      let dl = if is_Tunivar ty then [] else diff_list bound bound_t in
      if dl <> [] && conflicts univars dl then raise Not_found;
      t
    with Not_found ->
      let t = newvar () in
      (* Stub *)
      let visited =
        match ty.desc with
        | Tarrow _ | Ttuple _ | Tvariant _ | Tconstr _ | Tobject _ | Tpackage _
          ->
          (ty, (t, bound)) :: visited
        | _ -> visited
      in
      let copy_rec = copy_sep fixed free bound visited in
      t.desc <-
        (match ty.desc with
        | Tvariant row0 ->
          let row = row_repr row0 in
          let more = repr row.row_more in
          (* We shall really check the level on the row variable *)
          let keep = is_Tvar more && more.level <> generic_level in
          let more' = copy_rec more in
          let fixed' = fixed && is_Tvar (repr more') in
          let row = copy_row copy_rec fixed' row keep more' in
          Tvariant row
        | Tpoly (t1, tl) ->
          let tl = List.map repr tl in
          let tl' = List.map (fun t -> newty t.desc) tl in
          let bound = tl @ bound in
          let visited =
            List.map2 (fun ty t -> (ty, (t, bound))) tl tl' @ visited
          in
          Tpoly (copy_sep fixed free bound visited t1, tl')
        | _ -> copy_type_desc copy_rec ty.desc);
      t

let instance_poly ?(keep_names = false) ~fixed univars sch =
  with_copy_session (fun () ->
      let univars = List.map repr univars in
      let copy_var ty =
        match ty.desc with
        | Tunivar name -> if keep_names then newty (Tvar name) else newvar ()
        | _ -> assert false
      in
      let vars = List.map copy_var univars in
      let pairs = List.map2 (fun u v -> (u, (v, []))) univars vars in
      delayed_copy () := [];
      let ty = copy_sep fixed (compute_univars sch) [] pairs sch in
      List.iter Lazy.force !(delayed_copy ());
      delayed_copy () := [];
      (vars, ty))

let instance_label fixed lbl =
  with_copy_session (fun () ->
      let ty_res = copy lbl.lbl_res in
      let vars, ty_arg =
        match repr lbl.lbl_arg with
        | {desc = Tpoly (ty, tl)} -> instance_poly ~fixed tl ty
        | _ -> ([], copy lbl.lbl_arg)
      in
      (vars, ty_arg, ty_res))

(**** Instantiation with parameter substitution ****)

let unify' =
  (* Forward declaration *)
  ref (fun _env _ty1 _ty2 -> raise (Unify []))

let subst env level priv abbrev ty params args body =
  if List.length params <> List.length args then raise (Unify []);
  let old_level = !(current_level ()) in
  current_level () := level;
  try
    let body0 = newvar () in
    (* Stub *)
    (match ty with
    | None -> ()
    | Some ({desc = Tconstr (path, tl, _)} as ty) ->
      let abbrev = proper_abbrevs path tl abbrev in
      memorize_abbrev abbrev priv path ty body0
    | _ -> assert false);
    abbreviations () := abbrev;
    let params', body' = instance_parameterized_type params body in
    abbreviations () := ref Mnil;
    !unify' env body0 body';
    List.iter2 (!unify' env) params' args;
    current_level () := old_level;
    body'
  with Unify _ as exn ->
    current_level () := old_level;
    raise exn

(*
   Only the shape of the type matters, not whether it is generic or
   not. [generic_level] might be somewhat slower, but it ensures
   invariants on types are enforced (decreasing levels), and we don't
   care about efficiency here.
*)
let apply env params body args =
  try subst env generic_level Public (ref Mnil) None params args body
  with Unify _ -> raise Cannot_apply

let () = Subst.ctype_apply_env_empty := apply Env.empty

(****************************)
(*  Abbreviation expansion  *)
(****************************)

(*
   If the environment has changed, memorized expansions might not
   be correct anymore, and so we flush the cache. This is safe but
   quite pessimistic: it would be enough to flush the cache when a
   type or module definition is overridden in the environment.
*)
let previous_env_key = Request_local.new_key (fun () -> ref Env.empty)
let previous_env () = Domain.DLS.get previous_env_key

(*let string_of_kind = function Public -> "public" | Private -> "private"*)
let check_abbrev_env env =
  if env != !(previous_env ()) then (
    (* prerr_endline "cleanup expansion cache"; *)
    cleanup_abbrev ();
    previous_env () := env)

(* Expand an abbreviation. The expansion is memorized. *)
(*
   Assume the level is greater than the path binding time of the
   expanded abbreviation.
*)
(*
   An abbreviation expansion will fail in either of these cases:
   1. The type constructor does not correspond to a manifest type.
   2. The type constructor is defined in an external file, and this
      file is not in the path (missing -I options).
   3. The type constructor is not in the "local" environment. This can
      happens when a non-generic type variable has been instantiated
      afterwards to the not yet defined type constructor. (Actually,
      this cannot happen at the moment due to the strong constraints
      between type levels and constructor binding time.)
   4. The expansion requires the expansion of another abbreviation,
      and this other expansion fails.
*)
let expand_abbrev_gen kind find_type_expansion env ty =
  check_abbrev_env env;
  match ty with
  | {desc = Tconstr (path, args, abbrev); level} -> (
    let lookup_abbrev = proper_abbrevs path args abbrev in
    match find_expans kind path !lookup_abbrev with
    | Some ty' ->
      (* prerr_endline
         ("found a "^string_of_kind kind^" expansion for "^Path.name path);*)
      (if level <> generic_level then
         try update_level env level ty'
         with Unify _ ->
           (* XXX This should not happen.
              However, levels are not correctly restored after a
              typing error *)
           ());
      let ty' = repr ty' in
      (* assert (ty != ty'); *)
      (* PR#7324 *)
      ty'
    | None -> (
      match find_type_expansion path env with
      | exception Not_found ->
        (* another way to expand is to normalize the path itself *)
        let path' = Env.normalize_path None env path in
        if Path.same path path' then raise Cannot_expand
        else newty2 level (Tconstr (path', args, abbrev))
      | params, body, lv ->
        (* prerr_endline
           ("add a "^string_of_kind kind^" expansion for "^Path.name path);*)
        let ty' = subst env level kind abbrev (Some ty) params args body in
        (* For gadts, remember type as non exportable *)
        (* The ambiguous level registered for ty' should be the highest *)
        (if !(trace_gadt_instances ()) then
           match
             Ext_pervasives.max_int_option lv (Env.gadt_instance_level env ty)
           with
           | None -> ()
           | Some lv ->
             if level < lv then raise (Unify [(ty, newvar2 level)]);
             Env.add_gadt_instances env lv [ty; ty']);
        ty'))
  | _ -> assert false

(* Expand respecting privacy *)
let expand_abbrev env ty =
  expand_abbrev_gen Public Env.find_type_expansion env ty

(* Expand once the head of a type *)
let expand_head_once env ty =
  try expand_abbrev env (repr ty) with Cannot_expand -> assert false

(* Check whether a type can be expanded *)
let safe_abbrev env ty =
  let snap = Btype.snapshot () in
  try
    ignore (expand_abbrev env ty);
    true
  with Cannot_expand | Unify _ ->
    Btype.backtrack snap;
    false

(* Expand the head of a type once.
   Raise Cannot_expand if the type cannot be expanded.
   May raise Unify, if a recursion was hidden in the type. *)
let try_expand_once env ty =
  let ty = repr ty in
  match ty.desc with
  | Tconstr _ -> repr (expand_abbrev env ty)
  | _ -> raise Cannot_expand

(* This one only raises Cannot_expand *)
let try_expand_safe env ty =
  let snap = Btype.snapshot () in
  try try_expand_once env ty
  with Unify _ ->
    Btype.backtrack snap;
    raise Cannot_expand

(* Fully expand the head of a type. *)
let rec try_expand_head try_once env ty =
  let ty' = try_once env ty in
  try try_expand_head try_once env ty' with Cannot_expand -> ty'

let try_expand_head try_once env ty =
  let ty' = try_expand_head try_once env ty in
  (match Env.gadt_instance_level env ty' with
  | None -> ()
  | Some lv -> Env.add_gadt_instance_chain env lv ty);
  ty'

(* Unsafe full expansion, may raise Unify. *)
let expand_head_unif env ty =
  try try_expand_head try_expand_once env ty with Cannot_expand -> repr ty

(* Safe version of expand_head, never fails *)
let expand_head env ty =
  try try_expand_head try_expand_safe env ty with Cannot_expand -> repr ty

let _ = forward_try_expand_once := try_expand_safe

(* Expand until we find a non-abstract type declaration *)

let rec extract_concrete_typedecl env ty =
  let ty = repr ty in
  match ty.desc with
  | Tconstr (p, _, _) ->
    let decl = Env.find_type p env in
    if decl.type_kind <> Type_abstract then (p, p, decl)
    else
      let ty =
        try try_expand_once env ty with Cannot_expand -> raise Not_found
      in
      let _, p', decl = extract_concrete_typedecl env ty in
      (p, p', decl)
  | _ -> raise Not_found

(* Implementing function [expand_head_opt], the compiler's own version of
   [expand_head] used for type-based optimisations.
   [expand_head_opt] uses [Env.find_type_expansion_opt] to access the
   manifest type information of private abstract data types which is
   normally hidden to the type-checker out of the implementation module of
   the private abbreviation. *)

let expand_abbrev_opt = expand_abbrev_gen Private Env.find_type_expansion_opt

let try_expand_once_opt env ty =
  let ty = repr ty in
  match ty.desc with
  | Tconstr _ -> repr (expand_abbrev_opt env ty)
  | _ -> raise Cannot_expand

let rec try_expand_head_opt env ty =
  let ty' = try_expand_once_opt env ty in
  try try_expand_head_opt env ty' with Cannot_expand -> ty'

let expand_head_opt env ty =
  let snap = Btype.snapshot () in
  try try_expand_head_opt env ty
  with Cannot_expand | Unify _ ->
    (* expand_head shall never fail *)
    Btype.backtrack snap;
    repr ty

(* Make sure that the type parameters of the type constructor [ty]
   respect the type constraints *)
let enforce_constraints env ty =
  match ty with
  | {desc = Tconstr (path, args, _abbrev); level} -> (
    try
      let decl = Env.find_type path env in
      ignore
        (subst env level Public (ref Mnil) None decl.type_params args
           (newvar2 level))
    with Not_found -> ())
  | _ -> assert false

(* Recursively expand the head of a type.
   Also expand #-types. *)
let full_expand env ty = repr (expand_head env ty)

(*
   Check whether the abbreviation expands to a well-defined type.
   During the typing of a class, abbreviations for correspondings
   types expand to non-generic types.
*)
let generic_abbrev env path =
  try
    let _, body, _ = Env.find_type_expansion path env in
    (repr body).level = generic_level
  with Not_found -> false

let generic_private_abbrev env path =
  try
    match Env.find_type path env with
    | {
     type_kind = Type_abstract;
     type_private = Private;
     type_manifest = Some body;
    } ->
      (repr body).level = generic_level
    | _ -> false
  with Not_found -> false

let is_contractive env p =
  try
    let decl = Env.find_type p env in
    (in_pervasives p && decl.type_manifest = None) || is_datatype decl
  with Not_found -> false

(*****************)
(*  Occur check  *)
(*****************)

exception Occur

(* [occur_reaches] must follow the same edges in expression mode. *)
let rec occur_rec env allow_recursive visited ty0 = function
  | {desc = Tlink ty} -> occur_rec env allow_recursive visited ty0 ty
  | ty -> (
    if ty == ty0 then raise Occur;
    match ty.desc with
    | Tconstr (p, _tl, _abbrev) -> (
      if allow_recursive && is_contractive env p then ()
      else
        try
          if Type_set.mem ty visited then raise Occur;
          let visited = Type_set.add ty visited in
          iter_type_expr (occur_rec env allow_recursive visited ty0) ty
        with Occur -> (
          try
            let ty' = try_expand_head try_expand_once env ty in
            (* This call used to be inlined, but there seems no reason for it.
               Message was referring to change in rev. 1.58 of the CVS repo. *)
            occur_rec env allow_recursive visited ty0 ty'
          with Cannot_expand -> raise Occur))
    | Tobject _ | Tvariant _ -> ()
    | _ ->
      if allow_recursive || Type_set.mem ty visited then ()
      else
        let visited = Type_set.add ty visited in
        iter_type_expr (occur_rec env allow_recursive visited ty0) ty)

let type_changed_key =
  Request_local.new_key (fun () ->
      ref false (* trace possible changes to the studied type *))
let type_changed () = Domain.DLS.get type_changed_key

let merge r b = if b then r := true

(* Cheap first passes for [occur] and [deep_occur]: walks with no visited
   set and no marks that give up (raise [Give_up]) after [walk_budget]
   nodes, which also stops cycles and heavy sharing, or when they cannot
   decide; the caller then runs the full walk. A pass that finishes has
   visited every node the full walk would. *)
exception Give_up

let walk_budget = 256

(* Must follow the same edges as [occur_rec] in expression mode. Finishing
   proves [occur_rec] would neither meet [ty0] nor find a [Tconstr] cycle,
   its only ways to raise, and it expands types only after raising. The
   edges are those of [iter_type_expr], spelled out so that the walk
   allocates nothing: it returns the budget left instead of keeping it in a
   ref that a closure captures. *)
let rec occur_reaches_budget ty0 budget ty =
  match ty.desc with
  | Tlink ty -> occur_reaches_budget ty0 budget ty
  | desc -> (
    if ty == ty0 then raise Occur;
    let budget = budget - 1 in
    if budget < 0 then raise Give_up;
    match desc with
    | Tobject _ | Tvariant _ | Tvar _ | Tnil | Tunivar _ -> budget
    | Tarrow (params, ret) ->
      occur_reaches_budget ty0 (occur_reaches_params ty0 budget params) ret
    | Ttuple l | Tconstr (_, l, _) | Tpackage (_, _, l) ->
      occur_reaches_list ty0 budget l
    | Tfield {typ; rest} ->
      occur_reaches_budget ty0 (occur_reaches_budget ty0 budget typ) rest
    | Tlink ty | Tsubst ty -> occur_reaches_budget ty0 budget ty
    | Tpoly (ty, tyl) ->
      occur_reaches_list ty0 (occur_reaches_budget ty0 budget ty) tyl)

and occur_reaches_list ty0 budget = function
  | [] -> budget
  | ty :: l -> occur_reaches_list ty0 (occur_reaches_budget ty0 budget ty) l

and occur_reaches_params ty0 budget = function
  | [] -> budget
  | {typ} :: l ->
    occur_reaches_params ty0 (occur_reaches_budget ty0 budget typ) l

let occur_reaches ty0 ty = ignore (occur_reaches_budget ty0 walk_budget ty)

let occur_cannot_fail ty0 ty =
  match occur_reaches ty0 ty with
  | () -> true
  | exception (Occur | Give_up) -> false

let occur_full env ty0 ty =
  let allow_recursive = !(umode ()) = Pattern in
  let old = !(type_changed ()) in
  try
    while
      type_changed () := false;
      occur_rec env allow_recursive Type_set.empty ty0 ty;
      !(type_changed ())
    do
      () (* prerr_endline "changed" *)
    done;
    merge (type_changed ()) old
  with exn ->
    merge (type_changed ()) old;
    raise
      (match exn with
      | Occur -> Unify []
      | _ -> exn)

(* In pattern mode [occur_rec] looks types up ([is_contractive]), which can
   load interfaces, so only expression mode takes the shortcut. *)
let occur env ty0 ty =
  if !(umode ()) = Expression && occur_cannot_fail ty0 ty then ()
  else occur_full env ty0 ty

let occur_in env ty0 t =
  try
    occur env ty0 t;
    false
  with Unify _ -> true

(* Check that a local constraint is well-founded *)
(* PR#6405: not needed since we allow recursion and work on normalized types *)
(* PR#6992: we actually need it for contractiveness *)
(* This is a simplified version of occur, only for the rectypes case *)

let rec local_non_recursive_abbrev strict visited env p ty =
  let ty = repr ty in
  if not (List.memq ty visited) then
    match ty.desc with
    | Tconstr (p', args, _abbrev) -> (
      if Path.same p p' then raise Occur;
      if (not strict) && is_contractive env p' then ()
      else
        let visited = ty :: visited in
        try
          (* try expanding, since [p] could be hidden *)
          local_non_recursive_abbrev strict visited env p
            (try_expand_head try_expand_once env ty)
        with Cannot_expand ->
          let params =
            try (Env.find_type p' env).type_params with Not_found -> args
          in
          List.iter2
            (fun tv ty ->
              let strict = strict || not (is_Tvar (repr tv)) in
              local_non_recursive_abbrev strict visited env p ty)
            params args)
    | _ ->
      if strict then
        (* PR#7374 *)
        let visited = ty :: visited in
        iter_type_expr (local_non_recursive_abbrev true visited env p) ty

let local_non_recursive_abbrev env p ty =
  try
    (* PR#7397: need to check trace_gadt_instances *)
    wrap_trace_gadt_instances env (local_non_recursive_abbrev false [] env p) ty;
    true
  with Occur -> false

(*****************************)
(*  Polymorphic Unification  *)
(*****************************)

(* Since we cannot duplicate universal variables, unification must
   be done at meta-level, using bindings in univar_pairs *)
let rec unify_univar t1 t2 = function
  | (cl1, cl2) :: rem -> (
    let find_univ t cl =
      try
        let _, r = List.find (fun (t', _) -> t == repr t') cl in
        Some r
      with Not_found -> None
    in
    match (find_univ t1 cl1, find_univ t2 cl2) with
    | Some {contents = Some t'2}, Some _ when t2 == repr t'2 -> ()
    | Some ({contents = None} as r1), Some ({contents = None} as r2) ->
      set_univar r1 t2;
      set_univar r2 t1
    | None, None -> unify_univar t1 t2 rem
    | _ -> raise (Unify []))
  | [] -> raise (Unify [])

(* Test the occurrence of free univars in a type *)
(* that's way too expensive. Must do some kind of caching *)
let occur_univar env ty =
  let visited = ref Type_map.empty in
  let rec occur_rec bound ty =
    let ty = repr ty in
    if
      ty.level >= lowest_level
      &&
      if Type_set.is_empty bound then (
        ty.level <- pivot_level - ty.level;
        true)
      else
        try
          let bound' = Type_map.find ty !visited in
          if Type_set.exists (fun x -> not (Type_set.mem x bound)) bound' then (
            visited := Type_map.add ty (Type_set.inter bound bound') !visited;
            true)
          else false
        with Not_found ->
          visited := Type_map.add ty bound !visited;
          true
    then
      match ty.desc with
      | Tunivar _ ->
        if not (Type_set.mem ty bound) then raise (Unify [(ty, newgenvar ())])
      | Tpoly (ty, tyl) ->
        let bound = List.fold_right Type_set.add (List.map repr tyl) bound in
        occur_rec bound ty
      | Tconstr (_, [], _) -> ()
      | Tconstr (p, tl, _) -> (
        try
          let td = Env.find_type p env in
          List.iter2
            (fun t v ->
              if Variance.(mem May_pos v || mem May_neg v) then
                occur_rec bound t)
            tl td.type_variance
        with Not_found -> List.iter (occur_rec bound) tl)
      | _ -> iter_type_expr (occur_rec bound) ty
  in
  try
    occur_rec Type_set.empty ty;
    unmark_type ty
  with exn ->
    unmark_type ty;
    raise exn

(* Grouping univars by families according to their binders *)
let add_univars = List.fold_left (fun s (t, _) -> Type_set.add (repr t) s)

let get_univar_family univar_pairs univars =
  if univars = [] then Type_set.empty
  else
    let insert s = function
      | cl1, (_ :: _ as cl2) ->
        if List.exists (fun (t1, _) -> Type_set.mem (repr t1) s) cl1 then
          add_univars s cl2
        else s
      | _ -> s
    in
    let s = List.fold_right Type_set.add univars Type_set.empty in
    List.fold_left insert s univar_pairs

(* Whether a family of univars escapes from a type *)
let univars_escape env univar_pairs vl ty =
  let family = get_univar_family univar_pairs vl in
  let visited = ref Type_set.empty in
  let rec occur t =
    let t = repr t in
    if Type_set.mem t !visited then ()
    else (
      visited := Type_set.add t !visited;
      match t.desc with
      | Tpoly (t, tl) ->
        if List.exists (fun t -> Type_set.mem (repr t) family) tl then ()
        else occur t
      | Tunivar _ -> if Type_set.mem t family then raise Occur
      | Tconstr (_, [], _) -> ()
      | Tconstr (p, tl, _) -> (
        try
          let td = Env.find_type p env in
          List.iter2
            (fun t v ->
              if Variance.(mem May_pos v || mem May_neg v) then occur t)
            tl td.type_variance
        with Not_found -> List.iter occur tl)
      | _ -> iter_type_expr occur t)
  in
  try
    occur ty;
    false
  with Occur -> true

(* Wrapper checking that no variable escapes and updating univar_pairs *)
let enter_poly env univar_pairs t1 tl1 t2 tl2 f =
  let old_univars = !univar_pairs in
  let known_univars =
    List.fold_left
      (fun s (cl, _) -> add_univars s cl)
      Type_set.empty old_univars
  in
  let tl1 = List.map repr tl1 and tl2 = List.map repr tl2 in
  if
    List.exists (fun t -> Type_set.mem t known_univars) tl1
    && univars_escape env old_univars tl1 (newty (Tpoly (t2, tl2)))
    || List.exists (fun t -> Type_set.mem t known_univars) tl2
       && univars_escape env old_univars tl2 (newty (Tpoly (t1, tl1)))
  then raise (Unify []);
  let cl1 = List.map (fun t -> (t, ref None)) tl1
  and cl2 = List.map (fun t -> (t, ref None)) tl2 in
  univar_pairs := (cl1, cl2) :: (cl2, cl1) :: old_univars;
  try
    let res = f t1 t2 in
    univar_pairs := old_univars;
    res
  with exn ->
    univar_pairs := old_univars;
    raise exn

let univar_pairs_key = Request_local.new_key (fun () -> ref [])
let current_univar_pairs () = Domain.DLS.get univar_pairs_key

(*****************)
(*  Unification  *)
(*****************)

let rec has_cached_expansion p abbrev =
  match abbrev with
  | Mnil -> false
  | Mcons (_, p', _, _, rem) -> Path.same p p' || has_cached_expansion p rem
  | Mlink rem -> has_cached_expansion p !rem

(**** Transform error trace ****)
(* +++ Move it to some other place ? *)

let expand_trace env trace =
  List.fold_right
    (fun (t1, t2) rem ->
      (repr t1, full_expand env t1) :: (repr t2, full_expand env t2) :: rem)
    trace []

(* build a dummy variant type *)
let mkvariant fields closed =
  newgenty
    (Tvariant
       {
         row_fields = fields;
         row_closed = closed;
         row_more = newvar ();
         row_fixed = false;
         row_name = None;
       })

(**** Unification ****)

(* Must follow the same edges as [deep_occur_marked]. Answers only "absent":
   it gives up on meeting [t0] (where the marked walk stops early) and on a
   node an enclosing walk marked (which the marked walk skips but then
   unmarks in [unmark_type]), so it never leaves marks that differ. Like
   [occur_reaches_budget], it spells out the edges of [iter_type_expr] so
   that it allocates nothing, except at a [Tvariant]. *)
let rec deep_occur_budget t0 budget ty =
  let ty = repr ty in
  if ty.level < lowest_level then raise Give_up;
  if ty == t0 then raise Occur;
  let budget = budget - 1 in
  if budget < 0 then raise Give_up;
  match ty.desc with
  | Tvar _ | Tnil | Tunivar _ -> budget
  | Tarrow (params, ret) ->
    deep_occur_budget t0 (deep_occur_params t0 budget params) ret
  | Ttuple l | Tconstr (_, l, _) | Tpackage (_, _, l) ->
    deep_occur_list t0 budget l
  | Tobject ty | Tlink ty | Tsubst ty -> deep_occur_budget t0 budget ty
  | Tfield {typ; rest} ->
    deep_occur_budget t0 (deep_occur_budget t0 budget typ) rest
  | Tpoly (ty, tyl) -> deep_occur_list t0 (deep_occur_budget t0 budget ty) tyl
  | Tvariant _ ->
    let budget = ref budget in
    iter_type_expr (fun ty -> budget := deep_occur_budget t0 !budget ty) ty;
    !budget

and deep_occur_list t0 budget = function
  | [] -> budget
  | ty :: l -> deep_occur_list t0 (deep_occur_budget t0 budget ty) l

and deep_occur_params t0 budget = function
  | [] -> budget
  | {typ} :: l -> deep_occur_params t0 (deep_occur_budget t0 budget typ) l

let deep_occur_fast_absent t0 ty =
  match deep_occur_budget t0 walk_budget ty with
  | _ -> true
  | exception (Occur | Give_up) -> false

(* [deep_occur_fast_absent] must follow the same edges. *)
let deep_occur_marked t0 ty =
  let rec occur_rec ty =
    let ty = repr ty in
    if ty.level >= lowest_level then (
      if ty == t0 then raise Occur;
      ty.level <- pivot_level - ty.level;
      iter_type_expr occur_rec ty)
  in
  try
    occur_rec ty;
    unmark_type ty;
    false
  with Occur ->
    unmark_type ty;
    true

(* Return whether [t0] occurs in [ty]. Objects are also traversed. *)
let deep_occur t0 ty =
  (not (deep_occur_fast_absent t0 ty)) && deep_occur_marked t0 ty

(*
   1. When unifying two non-abbreviated types, one type is made a link
      to the other. When unifying an abbreviated type with a
      non-abbreviated type, the non-abbreviated type is made a link to
      the other one. When unifying to abbreviated types, these two
      types are kept distincts, but they are made to (temporally)
      expand to the same type.
   2. Abbreviations with at least one parameter are systematically
      expanded. The overhead does not seem too high, and that way
      abbreviations where some parameters does not appear in the
      expansion, such as ['a t = int], are correctly handled. In
      particular, for this example, unifying ['a t] with ['b t] keeps
      ['a] and ['b] distincts. (Is it really important ?)
   3. Unifying an abbreviation ['a t = 'a] with ['a] should not yield
      ['a t as 'a]. Indeed, the type variable would otherwise be lost.
      This problem occurs for abbreviations expanding to a type
      variable, but also to many other constrained abbreviations (for
      instance, [(< x : 'a > -> unit) t = <x : 'a>]). The solution is
      that, if an abbreviation is unified with some subpart of its
      parameters, then the parameter actually does not get
      abbreviated.  It would be possible to check whether some
      information is indeed lost, but it probably does not worth it.
*)

let newtype_level_key = Request_local.new_key (fun () -> ref None)
let current_newtype_level () = Domain.DLS.get newtype_level_key

let get_newtype_level () =
  match !(current_newtype_level ()) with
  | None -> assert false
  | Some x -> x

(* a local constraint can be added only if the rhs
   of the constraint does not contain any Tvars.
   They need to be removed using this function *)
let reify env t =
  let newtype_level = get_newtype_level () in
  let create_fresh_constr lev name =
    let decl = new_declaration (Some (newtype_level, newtype_level)) None in
    let name =
      match name with
      | Some s -> "$'" ^ s
      | _ -> "$"
    in
    let path = Path.Pident (Ident.create (get_new_abstract_name name)) in
    let new_env = Env.add_local_type path decl !env in
    let t = newty2 lev (Tconstr (path, [], ref Mnil)) in
    env := new_env;
    t
  in
  let visited = ref Type_set.empty in
  let rec iterator ty =
    let ty = repr ty in
    if Type_set.mem ty !visited then ()
    else (
      visited := Type_set.add ty !visited;
      match ty.desc with
      | Tvar o ->
        let t = create_fresh_constr ty.level o in
        link_type ty t;
        if ty.level < newtype_level then raise (Unify [(t, newvar2 ty.level)])
      | Tvariant r ->
        let r = row_repr r in
        (if not (static_row r) then
           if r.row_fixed then iterator (row_more r)
           else
             let m = r.row_more in
             match m.desc with
             | Tvar o ->
               let t = create_fresh_constr m.level o in
               let row =
                 {r with row_fields = []; row_fixed = true; row_more = t}
               in
               link_type m (newty2 m.level (Tvariant row));
               if m.level < newtype_level then
                 raise (Unify [(t, newvar2 m.level)])
             | _ -> assert false);
        iter_row iterator r
      | Tconstr (p, _, _) when is_object_type p ->
        iter_type_expr iterator (full_expand !env ty)
      | _ -> iter_type_expr iterator ty)
  in
  iterator t

let is_newtype env p =
  try
    let decl = Env.find_type p env in
    decl.type_newtype_level <> None
    && decl.type_kind = Type_abstract
    && decl.type_private = Public
  with Not_found -> false

let non_aliasable p decl =
  (* in_pervasives p ||  (subsumed by in_current_module) *)
  in_current_module p && decl.type_newtype_level = None

let is_instantiable env p =
  try
    let decl = Env.find_type p env in
    decl.type_kind = Type_abstract
    && decl.type_private = Public && decl.type_arity = 0
    && decl.type_manifest = None
    && not (non_aliasable p decl)
  with Not_found -> false

(* PR#7113: -safe-string should be a global property *)
let compatible_paths p1 p2 = Path.same p1 p2

(* Check for datatypes carefully; see PR#6348 *)
let rec expands_to_datatype env ty =
  let ty = repr ty in
  match ty.desc with
  | Tconstr (p, _, _) -> (
    try
      is_datatype (Env.find_type p env)
      || expands_to_datatype env (try_expand_once env ty)
    with Not_found | Cannot_expand -> false)
  | _ -> false

(* mcomp type_pairs subst env t1 t2 does not raise an
   exception if it is possible that t1 and t2 are actually
   equal, assuming the types in type_pairs are equal and
   that the mapping subst holds.
   Assumes that both t1 and t2 do not contain any tvars
   and that both their objects and variants are closed
*)

let rec mcomp type_pairs env t1 t2 =
  if t1 == t2 then ()
  else
    let t1 = repr t1 in
    let t2 = repr t2 in
    if t1 == t2 then ()
    else
      match (t1.desc, t2.desc) with
      | Tvar _, _ | _, Tvar _ -> ()
      | Tconstr (p1, [], _), Tconstr (p2, [], _) when Path.same p1 p2 -> ()
      | _ -> (
        let t1' = expand_head_opt env t1 in
        let t2' = expand_head_opt env t2 in
        (* Expansion may have changed the representative of the types... *)
        let t1' = repr t1' and t2' = repr t2' in
        if t1' == t2' then ()
        else
          try Type_pairs.find type_pairs (t1', t2')
          with Not_found -> (
            Type_pairs.add type_pairs (t1', t2') ();
            match (t1'.desc, t2'.desc) with
            | Tvar _, Tvar _ -> assert false
            | Tarrow (params1, ret1), Tarrow (params2, ret2)
              when List.length params1 = List.length params2
                   && List.for_all2
                        (fun (a1 : Types.arg) (a2 : Types.arg) ->
                          Asttypes.same_arg_label a1.lbl a2.lbl
                          || not (is_optional a1.lbl || is_optional a2.lbl))
                        params1 params2 ->
              List.iter2
                (fun (a1 : Types.arg) (a2 : Types.arg) ->
                  mcomp type_pairs env a1.typ a2.typ)
                params1 params2;
              mcomp type_pairs env ret1 ret2
            | Ttuple tl1, Ttuple tl2 -> mcomp_list type_pairs env tl1 tl2
            | Tconstr (p1, tl1, _), Tconstr (p2, tl2, _) ->
              mcomp_type_decl type_pairs env p1 p2 tl1 tl2
            | Tconstr (p, _, _), _ | _, Tconstr (p, _, _) -> (
              try
                let decl = Env.find_type p env in
                if non_aliasable p decl || is_datatype decl then
                  raise (Unify [])
              with Not_found -> ())
            (*
        | (Tpackage (p1, n1, tl1), Tpackage (p2, n2, tl2)) when n1 = n2 ->
            mcomp_list type_pairs env tl1 tl2
        *)
            | Tpackage _, Tpackage _ -> ()
            | Tvariant row1, Tvariant row2 -> mcomp_row type_pairs env row1 row2
            | Tobject fi1, Tobject fi2 -> mcomp_fields type_pairs env fi1 fi2
            | Tfield _, Tfield _ ->
              (* Actually unused *)
              mcomp_fields type_pairs env t1' t2'
            | Tnil, Tnil -> ()
            | Tpoly (t1, []), Tpoly (t2, []) -> mcomp type_pairs env t1 t2
            | Tpoly (t1, tl1), Tpoly (t2, tl2) ->
              enter_poly env (current_univar_pairs ()) t1 tl1 t2 tl2
                (mcomp type_pairs env)
            | Tunivar _, Tunivar _ ->
              unify_univar t1' t2' !(current_univar_pairs ())
            | _, _ -> raise (Unify [])))

and mcomp_list type_pairs env tl1 tl2 =
  if List.length tl1 <> List.length tl2 then raise (Unify []);
  List.iter2 (mcomp type_pairs env) tl1 tl2

and mcomp_fields type_pairs env ty1 ty2 =
  if not (concrete_object ty1 && concrete_object ty2) then assert false;
  let fields2, rest2 = flatten_fields ty2 in
  let fields1, rest1 = flatten_fields ty1 in
  let pairs, miss1, miss2 = associate_fields fields1 fields2 in
  mcomp type_pairs env rest1 rest2;
  if
    (miss1 <> [] && (object_row ty2).desc = Tnil)
    || (miss2 <> [] && (object_row ty1).desc = Tnil)
  then raise (Unify []);
  List.iter (fun (f1, f2) -> mcomp type_pairs env f1.f_typ f2.f_typ) pairs

and mcomp_row type_pairs env row1 row2 =
  let row1 = row_repr row1 and row2 = row_repr row2 in
  let r1, r2, pairs = merge_row_fields row1.row_fields row2.row_fields in
  let cannot_erase (_, f) =
    match row_field_repr f with
    | Rpresent _ -> true
    | Rabsent | Reither _ -> false
  in
  if
    (row1.row_closed && List.exists cannot_erase r2)
    || (row2.row_closed && List.exists cannot_erase r1)
  then raise (Unify []);
  List.iter
    (fun (_, f1, f2) ->
      match (row_field_repr f1, row_field_repr f2) with
      | Rpresent None, (Rpresent (Some _) | Reither (_, _ :: _, _, _) | Rabsent)
      | Rpresent (Some _), (Rpresent None | Reither (true, _, _, _) | Rabsent)
      | (Reither (_, _ :: _, _, _) | Rabsent), Rpresent None
      | (Reither (true, _, _, _) | Rabsent), Rpresent (Some _) ->
        raise (Unify [])
      | Rpresent (Some t1), Rpresent (Some t2) -> mcomp type_pairs env t1 t2
      | Rpresent (Some t1), Reither (false, tl2, _, _) ->
        List.iter (mcomp type_pairs env t1) tl2
      | Reither (false, tl1, _, _), Rpresent (Some t2) ->
        List.iter (mcomp type_pairs env t2) tl1
      | _ -> ())
    pairs

and mcomp_type_decl type_pairs env p1 p2 tl1 tl2 =
  try
    let decl = Env.find_type p1 env in
    let decl' = Env.find_type p2 env in
    if compatible_paths p1 p2 then
      let inj =
        try List.map Variance.(mem Inj) (Env.find_type p1 env).type_variance
        with Not_found -> List.map (fun _ -> false) tl1
      in
      List.iter2
        (fun i (t1, t2) -> if i then mcomp type_pairs env t1 t2)
        inj (List.combine tl1 tl2)
    else if non_aliasable p1 decl && non_aliasable p2 decl' then
      raise (Unify [])
    else
      match (decl.type_kind, decl'.type_kind) with
      | Type_record (lst, r), Type_record (lst', r')
        when Types.same_record_representation r r' ->
        mcomp_list type_pairs env tl1 tl2;
        mcomp_record_description type_pairs env lst lst'
      | Type_variant (v1, _), Type_variant (v2, _) ->
        mcomp_list type_pairs env tl1 tl2;
        mcomp_variant_description type_pairs env v1 v2
      | Type_open, Type_open -> mcomp_list type_pairs env tl1 tl2
      | Type_abstract, Type_abstract -> ()
      | Type_abstract, _ when not (non_aliasable p1 decl) -> ()
      | _, Type_abstract when not (non_aliasable p2 decl') -> ()
      | _ -> raise (Unify [])
  with Not_found -> ()

and mcomp_type_option type_pairs env t t' =
  match (t, t') with
  | None, None -> ()
  | Some t, Some t' -> mcomp type_pairs env t t'
  | _ -> raise (Unify [])

and mcomp_variant_description type_pairs env xs ys =
  let rec iter x y =
    match (x, y) with
    | c1 :: xs, c2 :: ys ->
      mcomp_type_option type_pairs env c1.cd_res c2.cd_res;
      (match (c1.cd_args, c2.cd_args) with
      | Cstr_tuple l1, Cstr_tuple l2 -> mcomp_list type_pairs env l1 l2
      | Cstr_record l1, Cstr_record l2 ->
        mcomp_record_description type_pairs env l1 l2
      | _ -> raise (Unify []));
      if Ident.name c1.cd_id = Ident.name c2.cd_id then iter xs ys
      else raise (Unify [])
    | [], [] -> ()
    | _ -> raise (Unify [])
  in
  iter xs ys

and mcomp_record_description type_pairs env =
  let rec iter x y =
    match (x, y) with
    | l1 :: xs, l2 :: ys ->
      mcomp type_pairs env l1.ld_type l2.ld_type;
      if
        Ident.name l1.ld_id = Ident.name l2.ld_id
        && l1.ld_mutable = l2.ld_mutable
        && l1.ld_optional = l2.ld_optional
      then iter xs ys
      else raise (Unify [])
    | [], [] -> ()
    | _ -> raise (Unify [])
  in
  iter

let mcomp env t1 t2 = mcomp (Type_pairs.create 4) env t1 t2

(* Real unification *)

let find_newtype_level env path =
  try
    match (Env.find_type path env).type_newtype_level with
    | Some x -> x
    | None -> raise Not_found
  with Not_found ->
    let lev = Path.binding_time path in
    (lev, lev)

let add_gadt_equation env source destination =
  if local_non_recursive_abbrev !env source destination then (
    let destination = duplicate_type destination in
    let source_lev = find_newtype_level !env source in
    let decl = new_declaration (Some source_lev) (Some destination) in
    let newtype_level = get_newtype_level () in
    env := Env.add_local_constraint source decl newtype_level !env;
    cleanup_abbrev ())

let unify_eq_set_key = Request_local.new_key (fun () -> Type_pairs.create 11)
let unify_eq_set () = Domain.DLS.get unify_eq_set_key

let order_type_pair t1 t2 = if t1.id <= t2.id then (t1, t2) else (t2, t1)

let add_type_equality t1 t2 =
  Type_pairs.add (unify_eq_set ()) (order_type_pair t1 t2) ()

let eq_package_path env p1 p2 =
  Path.same p1 p2
  || Path.same (normalize_package_path env p1) (normalize_package_path env p2)

let nondep_type' = ref (fun _ _ _ -> assert false)
let package_subtype = ref (fun _ _ _ _ _ _ _ -> assert false)

let rec concat_longident lid1 =
  let open Longident in
  function
  | Lident s -> Ldot (lid1, s)
  | Ldot (lid2, s) -> Ldot (concat_longident lid1 lid2, s)

let nondep_instance env level id ty =
  let ty = !nondep_type' env id ty in
  if level = generic_level then duplicate_type ty
  else
    let old = !(current_level ()) in
    current_level () := level;
    let ty = instance env ty in
    current_level () := old;
    ty

(* Find the type paths nl1 in the module type mty2, and add them to the
   list (nl2, tl2). raise Not_found if impossible *)
let complete_type_list ?(allow_absent = false) env nl1 lv2 mty2 nl2 tl2 =
  let id2 = Ident.create "Pkg" in
  let env' = Env.add_module id2 mty2 env in
  let rec complete nl1 ntl2 =
    match (nl1, ntl2) with
    | [], _ -> ntl2
    | n :: nl, ((n2, _) as nt2) :: ntl' when Longident.cmp n n2 >= 0 ->
      nt2 :: complete (if Longident.cmp n n2 = 0 then nl else nl1) ntl'
    | n :: nl, _ -> (
      try
        let path =
          Env.lookup_type (concat_longident (Longident.Lident "Pkg") n) env'
        in
        match Env.find_type path env' with
        | {
         type_arity = 0;
         type_kind = Type_abstract;
         type_private = Public;
         type_manifest = Some t2;
        } ->
          (n, nondep_instance env' lv2 id2 t2) :: complete nl ntl2
        | {
         type_arity = 0;
         type_kind = Type_abstract;
         type_private = Public;
         type_manifest = None;
        }
          when allow_absent ->
          complete nl ntl2
        | _ -> raise Exit
      with
      | Not_found when allow_absent -> complete nl ntl2
      | Exit -> raise Not_found)
  in
  complete nl1 (List.combine nl2 tl2)

(* raise Not_found rather than Unify if the module types are incompatible *)
let unify_package env unify_list lv1 p1 n1 tl1 lv2 p2 n2 tl2 =
  let ntl2 = complete_type_list env n1 lv2 (Mty_ident p2) n2 tl2
  and ntl1 = complete_type_list env n2 lv1 (Mty_ident p1) n1 tl1 in
  unify_list (List.map snd ntl1) (List.map snd ntl2);
  if
    eq_package_path env p1 p2
    || !package_subtype env p1 n1 tl1 p2 n2 tl2
       && !package_subtype env p2 n2 tl2 p1 n1 tl1
  then ()
  else raise Not_found

(* force unification in Reither when one side has a non-conjunctive type *)
let rigid_variants_key = Request_local.new_key (fun () -> ref false)
let rigid_variants () = Domain.DLS.get rigid_variants_key

(* drop not force unification in Reither, even in fixed case
   (not sound, only use it when checking exhaustiveness) *)
let passive_variants_key = Request_local.new_key (fun () -> ref false)
let passive_variants () = Domain.DLS.get passive_variants_key
let with_passive_variants f x =
  if !(passive_variants ()) then f x
  else
    match
      passive_variants () := true;
      f x
    with
    | r ->
      passive_variants () := false;
      r
    | exception e ->
      passive_variants () := false;
      raise e

let unify_eq t1 t2 =
  t1 == t2
  ||
  match !(umode ()) with
  | Expression -> false
  | Pattern -> (
    try
      Type_pairs.find (unify_eq_set ()) (order_type_pair t1 t2);
      true
    with Not_found -> false)

let unify1_var env t1 t2 =
  assert (is_Tvar t1);
  occur env t1 t2;
  occur_univar env t2;
  let d1 = t1.desc in
  link_type t1 t2;
  try update_level env t1.level t2
  with Unify _ as e ->
    t1.desc <- d1;
    raise e

let rec unify (env : Env.t ref) t1 t2 =
  (* First step: special cases (optimizations) *)
  if t1 == t2 then ()
  else
    let t1 = repr t1 in
    let t2 = repr t2 in
    if unify_eq t1 t2 then ()
    else
      let reset_tracing = check_trace_gadt_instances !env in

      try
        type_changed () := true;
        (match (t1.desc, t2.desc) with
        | Tvar _, Tconstr _ when deep_occur t1 t2 -> unify2 env t1 t2
        | Tconstr _, Tvar _ when deep_occur t2 t1 -> unify2 env t1 t2
        | Tvar _, _ -> unify1_var !env t1 t2
        | _, Tvar _ -> unify1_var !env t2 t1
        | Tunivar _, Tunivar _ ->
          unify_univar t1 t2 !(current_univar_pairs ());
          update_level !env t1.level t2;
          link_type t1 t2
        | Tconstr (p1, [], a1), Tconstr (p2, [], a2)
          when Path.same p1 p2
               (* This optimization assumes that t1 does not expand to t2
                  (and conversely), so we fall back to the general case
                  when any of the types has a cached expansion. *)
               && not
                    (has_cached_expansion p1 !a1 || has_cached_expansion p2 !a2)
          ->
          update_level !env t1.level t2;
          link_type t1 t2
        | Tconstr (p1, [], _), Tconstr (p2, [], _)
          when Env.has_local_constraints !env
               && is_newtype !env p1 && is_newtype !env p2 -> (
          (* Do not use local constraints more than necessary *)
          try
            let[@local] ( < ) ((a : int), (b : int)) (c, d) =
              a < c || (a = c && b < d)
            in
            if find_newtype_level !env p1 < find_newtype_level !env p2 then
              unify env t1 (try_expand_once !env t2)
            else unify env (try_expand_once !env t1) t2
          with Cannot_expand -> unify2 env t1 t2)
        | _ -> unify2 env t1 t2);
        reset_trace_gadt_instances reset_tracing
      with Unify trace ->
        reset_trace_gadt_instances reset_tracing;
        raise (Unify ((t1, t2) :: trace))

and unify2 env t1 t2 =
  (* Second step: expansion of abbreviations *)
  (* Expansion may change the representative of the types. *)
  ignore (expand_head_unif !env t1);
  ignore (expand_head_unif !env t2);
  let t1' = expand_head_unif !env t1 in
  let t2' = expand_head_unif !env t2 in
  let lv = Int.min t1'.level t2'.level in
  update_level !env lv t2;
  update_level !env lv t1;
  if unify_eq t1' t2' then ()
  else
    let t1 = repr t1 and t2 = repr t2 in
    (if !(trace_gadt_instances ()) then
       (* All types in chains already have the same ambiguity levels *)
       let ilevel t =
         match Env.gadt_instance_level !env t with
         | None -> 0
         | Some lv -> lv
       in
       let lv1 = ilevel t1 and lv2 = ilevel t2 in
       if lv1 > lv2 then Env.add_gadt_instance_chain !env lv1 t2
       else if lv2 > lv1 then Env.add_gadt_instance_chain !env lv2 t1);
    if unify_eq t1 t1' || not (unify_eq t2 t2') then unify3 env t1 t1' t2 t2'
    else
      try unify3 env t2 t2' t1 t1'
      with Unify trace ->
        raise (Unify (List.map (fun (x, y) -> (y, x)) trace))

and unify3 env t1 t1' t2 t2' =
  (* Third step: truly unification *)
  (* Assumes either [t1 == t1'] or [t2 != t2'] *)
  let d1 = t1'.desc and d2 = t2'.desc in
  let create_recursion = t2 != t2' && deep_occur t1' t2 in

  match (d1, d2) with
  (* handle vars and univars specially *)
  | Tunivar _, Tunivar _ ->
    unify_univar t1' t2' !(current_univar_pairs ());
    link_type t1' t2'
  | Tvar _, _ ->
    occur !env t1' t2;
    occur_univar !env t2;
    link_type t1' t2
  | _, Tvar _ ->
    occur !env t2' t1;
    occur_univar !env t1;
    link_type t2' t1
  | Tfield _, Tfield _ ->
    (* special case for GADTs *)
    unify_fields env t1' t2'
  | _ -> (
    (match !(umode ()) with
    | Expression ->
      occur !env t1' t2';
      link_type t1' t2
    | Pattern -> add_type_equality t1' t2');
    try
      (match (d1, d2) with
      | Tarrow (params1, ret1), Tarrow (params2, ret2)
        when List.length params1 = List.length params2
             && List.for_all2
                  (fun (a1 : Types.arg) (a2 : Types.arg) ->
                    Asttypes.same_arg_label a1.lbl a2.lbl
                    || !(umode ()) = Pattern
                       && not (is_optional a1.lbl || is_optional a2.lbl))
                  params1 params2 ->
        List.iter2
          (fun (a1 : Types.arg) (a2 : Types.arg) -> unify env a1.typ a2.typ)
          params1 params2;
        unify env ret1 ret2
      | Ttuple tl1, Ttuple tl2 -> unify_list env tl1 tl2
      | Tconstr (p1, tl1, _), Tconstr (p2, tl2, _) when Path.same p1 p2 ->
        if !(umode ()) = Expression || not !(generate_equations ()) then
          unify_list env tl1 tl2
        else if !(assume_injective ()) then
          set_mode_pattern ~generate:true ~injective:false (fun () ->
              unify_list env tl1 tl2)
        else if
          in_current_module p1 (* || in_pervasives p1 *)
          || List.exists (expands_to_datatype !env) [t1'; t1; t2]
        then unify_list env tl1 tl2
        else
          let inj =
            try
              List.map Variance.(mem Inj) (Env.find_type p1 !env).type_variance
            with Not_found -> List.map (fun _ -> false) tl1
          in
          List.iter2
            (fun i (t1, t2) ->
              if i then unify env t1 t2
              else
                set_mode_pattern ~generate:false ~injective:false (fun () ->
                    let snap = snapshot () in
                    try unify env t1 t2
                    with Unify _ ->
                      backtrack snap;
                      reify env t1;
                      reify env t2))
            inj (List.combine tl1 tl2)
      | Tconstr (path, [], _), Tconstr (path', [], _)
        when is_instantiable !env path && is_instantiable !env path'
             && !(generate_equations ()) ->
        let[@local] ( > ) ((a : int), (b : int)) (c, d) =
          a > c || (a = c && b > d)
        in
        let source, destination =
          if find_newtype_level !env path > find_newtype_level !env path' then
            (path, t2')
          else (path', t1')
        in
        add_gadt_equation env source destination
      | Tconstr (path, [], _), _
        when is_instantiable !env path && !(generate_equations ()) ->
        reify env t2';
        add_gadt_equation env path t2'
      | _, Tconstr (path, [], _)
        when is_instantiable !env path && !(generate_equations ()) ->
        reify env t1';
        add_gadt_equation env path t1'
      | (Tconstr (_, _, _), _ | _, Tconstr (_, _, _)) when !(umode ()) = Pattern
        ->
        reify env t1';
        reify env t2';
        if !(generate_equations ()) then mcomp !env t1' t2'
      | Tobject fi1, Tobject fi2 -> unify_fields env fi1 fi2
      | Tvariant row1, Tvariant row2 -> (
        if !(umode ()) = Expression then unify_row env row1 row2
        else
          let snap = snapshot () in
          try unify_row env row1 row2
          with Unify _ ->
            backtrack snap;
            reify env t1';
            reify env t2';
            if !(generate_equations ()) then mcomp !env t1' t2')
      | Tnil, Tnil -> ()
      | Tpoly (t1, []), Tpoly (t2, []) -> unify env t1 t2
      | Tpoly (t1, tl1), Tpoly (t2, tl2) ->
        enter_poly !env (current_univar_pairs ()) t1 tl1 t2 tl2 (unify env)
      | Tpackage (p1, n1, tl1), Tpackage (p2, n2, tl2) -> (
        try
          unify_package !env (unify_list env) t1.level p1 n1 tl1 t2.level p2 n2
            tl2
        with Not_found ->
          if !(umode ()) = Expression then raise (Unify []);
          List.iter (reify env) (tl1 @ tl2)
          (* if !(generate_equations ()) then List.iter2 (mcomp !env) tl1 tl2 *)
        )
      | _, _ -> raise (Unify []));
      (* XXX Commentaires + changer "create_recursion"
         ||| Comments + change "create_recursion" *)
      if create_recursion then
        match t2.desc with
        | Tconstr (p, tl, abbrev) ->
          forget_abbrev abbrev p;
          let t2'' = expand_head_unif !env t2 in
          if not (closed_parameterized_type tl t2'') then
            link_type (repr t2) (repr t2')
        | _ -> () (* t2 has already been expanded by update_level *)
    with Unify trace ->
      t1'.desc <- d1;
      raise (Unify trace))

and unify_list env tl1 tl2 =
  if List.length tl1 <> List.length tl2 then raise (Unify []);
  List.iter2 (unify env) tl1 tl2

(* Build a fresh row variable for unification *)
and make_rowvar level use1 rest1 use2 rest2 =
  let set_name ty name =
    match ty.desc with
    | Tvar None ->
      log_type ty;
      ty.desc <- Tvar name
    | _ -> ()
  in
  let name =
    match (rest1.desc, rest2.desc) with
    | Tvar (Some _ as name1), Tvar (Some _ as name2) ->
      if rest1.level <= rest2.level then name1 else name2
    | Tvar (Some _ as name), _ ->
      if use2 then set_name rest2 name;
      name
    | _, Tvar (Some _ as name) ->
      if use1 then set_name rest2 name;
      name
    | _ -> None
  in
  if use1 then rest1 else if use2 then rest2 else newvar2 ?name level

and unify_fields env (ty1 : Types.type_expr) (ty2 : Types.type_expr) =
  (* Optimization *)
  let fields1, rest1 = flatten_fields ty1
  and fields2, rest2 = flatten_fields ty2 in
  let pairs, miss1, miss2 = associate_fields fields1 fields2 in
  let l1 = (repr ty1).level and l2 = (repr ty2).level in
  (* Sample openness before unifying the row tails below. [unify_mutability]
     requires this pre-unification state because tail unification can close an
     open row before the matching fields are processed. *)
  let open1 = is_Tvar (repr rest1) and open2 = is_Tvar (repr rest2) in
  let va = make_rowvar (Int.min l1 l2) (miss2 = []) rest1 (miss1 = []) rest2 in
  let d1 = rest1.desc and d2 = rest2.desc in
  try
    unify env (build_fields l1 miss1 va) rest2;
    unify env rest1 (build_fields l2 miss2 va);
    List.iter
      (fun (f1, f2) ->
        unify_mutability ~open1 ~open2 f1 f2;
        try
          if !(trace_gadt_instances ()) then update_level !env va.level f1.f_typ;
          unify env f1.f_typ f2.f_typ
        with Unify trace ->
          raise
            (Unify
               (( newty
                    (Tfield
                       {
                         name = f1.f_name;
                         mutability = f1.f_mut;
                         typ = f1.f_typ;
                         rest = newty Tnil;
                       }),
                  newty
                    (Tfield
                       {
                         name = f2.f_name;
                         mutability = f2.f_mut;
                         typ = f2.f_typ;
                         rest = newty Tnil;
                       }) )
               :: trace)))
      pairs
  with exn ->
    log_type rest1;
    rest1.desc <- d1;
    log_type rest2;
    rest2.desc <- d2;
    raise exn

and unify_mutability ~open1 ~open2 f1 f2 =
  (* [open1] and [open2] describe the rows before their tails were unified.
     Promotion and class merging operate on representatives, and are recorded
     on the ordinary type-checker trail. *)
  let r1 = mutability_ref_repr f1.f_mut and r2 = mutability_ref_repr f2.f_mut in
  if r1 != r2 then (
    (match (!r1, !r2) with
    | Mutability_value Immutable, Mutability_value Immutable
    | Mutability_value Mutable, Mutability_value Mutable ->
      ()
    | Mutability_value Immutable, Mutability_value Mutable ->
      if open1 then set_mutability r1 (Mutability_value Asttypes.Mutable)
      else raise (Unify [])
    | Mutability_value Mutable, Mutability_value Immutable ->
      if open2 then set_mutability r2 (Mutability_value Asttypes.Mutable)
      else raise (Unify [])
    | Mutability_link _, _ | _, Mutability_link _ -> assert false);
    (* Merge the two equivalence classes: linking the representatives makes
       every present and future member of either class share one state. *)
    set_mutability r2 (Mutability_link r1))

and unify_row env row1 row2 =
  let row1 = row_repr row1 and row2 = row_repr row2 in
  let rm1 = row_more row1 and rm2 = row_more row2 in
  if unify_eq rm1 rm2 then ()
  else
    let r1, r2, pairs = merge_row_fields row1.row_fields row2.row_fields in
    let fixed1 = row_fixed row1 and fixed2 = row_fixed row2 in
    let more =
      if fixed1 then rm1
      else if fixed2 then rm2
      else newty2 (Int.min rm1.level rm2.level) (Tvar None)
    in
    let fixed = fixed1 || fixed2
    and closed = row1.row_closed || row2.row_closed in
    let keep switch =
      List.for_all
        (fun (_, f1, f2) ->
          let f1, f2 = switch f1 f2 in
          row_field_repr f1 = Rabsent || row_field_repr f2 <> Rabsent)
        pairs
    in
    let empty fields =
      List.for_all (fun (_, f) -> row_field_repr f = Rabsent) fields
    in
    (* Check whether we are going to build an empty type *)
    if
      closed
      && (empty r1 || row2.row_closed)
      && (empty r2 || row1.row_closed)
      && List.for_all
           (fun (_, f1, f2) ->
             row_field_repr f1 = Rabsent || row_field_repr f2 = Rabsent)
           pairs
    then raise (Unify [(mkvariant [] true, mkvariant [] true)]);
    let name =
      if
        row1.row_name <> None
        && (row1.row_closed || empty r2)
        && ((not row2.row_closed) || (keep (fun f1 f2 -> (f1, f2)) && empty r1))
      then row1.row_name
      else if
        row2.row_name <> None
        && (row2.row_closed || empty r1)
        && ((not row1.row_closed) || (keep (fun f1 f2 -> (f2, f1)) && empty r2))
      then row2.row_name
      else None
    in
    let row0 =
      {
        row_fields = [];
        row_more = more;
        row_closed = closed;
        row_fixed = fixed;
        row_name = name;
      }
    in
    let set_more row rest =
      let rest =
        if closed then filter_row_fields row.row_closed rest else rest
      in
      (if
         (rest <> [] && (row.row_closed || row_fixed row))
         || (closed && row_fixed row && not row.row_closed)
       then
         let t1 = mkvariant [] true and t2 = mkvariant rest false in
         raise (Unify [(if row == row1 then (t1, t2) else (t2, t1))]));
      (* The following test is not principal... should rather use Tnil *)
      let rm = row_more row in
      (*if !(trace_gadt_instances ()) && rm.desc = Tnil then () else*)
      if !(trace_gadt_instances ()) then
        update_level !env rm.level (newgenty (Tvariant row));
      if row_fixed row then
        if more == rm then ()
        else if is_Tvar rm then link_type rm more
        else unify env rm more
      else
        let ty = newgenty (Tvariant {row0 with row_fields = rest}) in
        update_level !env rm.level ty;
        link_type rm ty
    in
    let md1 = rm1.desc and md2 = rm2.desc in
    try
      set_more row2 r1;
      set_more row1 r2;
      List.iter
        (fun (l, f1, f2) ->
          try unify_row_field env fixed1 fixed2 more l f1 f2
          with Unify trace ->
            raise
              (Unify
                 ((mkvariant [(l, f1)] true, mkvariant [(l, f2)] true) :: trace)))
        pairs;
      if static_row row1 then
        let rm = row_more row1 in
        if is_Tvar rm then link_type rm (newty2 rm.level Tnil)
    with exn ->
      log_type rm1;
      rm1.desc <- md1;
      log_type rm2;
      rm2.desc <- md2;
      raise exn

and unify_row_field env fixed1 fixed2 more l f1 f2 =
  let f1 = row_field_repr f1 and f2 = row_field_repr f2 in
  if f1 == f2 then ()
  else
    match (f1, f2) with
    | Rpresent (Some t1), Rpresent (Some t2) -> unify env t1 t2
    | Rpresent None, Rpresent None -> ()
    | Reither (c1, tl1, m1, e1), Reither (c2, tl2, m2, e2) ->
      if e1 == e2 then ()
      else if
        (fixed1 || fixed2)
        && (not (c1 || c2))
        && List.length tl1 = List.length tl2
      then (
        (* PR#7496 *)
        let f = Reither (c1 || c2, [], m1 || m2, ref None) in
        set_row_field e1 f;
        set_row_field e2 f;
        List.iter2 (unify env) tl1 tl2)
      else
        let redo =
          (not !(passive_variants ()))
          && (m1 || m2 || fixed1 || fixed2
             || !(rigid_variants ())
                && (List.length tl1 = 1 || List.length tl2 = 1))
          &&
          match tl1 @ tl2 with
          | [] -> false
          | t1 :: tl ->
            if c1 || c2 then raise (Unify []);
            List.iter (unify env t1) tl;
            !e1 <> None || !e2 <> None
        in
        if redo then unify_row_field env fixed1 fixed2 more l f1 f2
        else
          let tl1 = List.map repr tl1 and tl2 = List.map repr tl2 in
          let rec remq tl = function
            | [] -> []
            | ty :: tl' ->
              if List.memq ty tl then remq tl tl' else ty :: remq tl tl'
          in
          let tl2' = remq tl2 tl1 and tl1' = remq tl1 tl2 in
          (* PR#6744 *)
          let split_univars =
            List.partition (fun ty ->
                try
                  occur_univar !env ty;
                  true
                with Unify _ -> false)
          in
          let tl1', tlu1 = split_univars tl1'
          and tl2', tlu2 = split_univars tl2' in
          (match (tlu1, tlu2) with
          | [], [] -> ()
          | tu1 :: tlu1, _ :: _ ->
            (* Attempt to merge all the types containing univars *)
            if not !(passive_variants ()) then
              List.iter (unify env tu1) (tlu1 @ tlu2)
          | tu :: _, [] | [], tu :: _ -> occur_univar !env tu);
          (* Is this handling of levels really principal? *)
          List.iter (update_level !env (repr more).level) (tl1' @ tl2');
          let e = ref None in
          let f1' = Reither (c1 || c2, tl1', m1 || m2, e)
          and f2' = Reither (c1 || c2, tl2', m1 || m2, e) in
          set_row_field e1 f1';
          set_row_field e2 f2'
    | Reither (_, _, false, e1), Rabsent when not fixed1 -> set_row_field e1 f2
    | Rabsent, Reither (_, _, false, e2) when not fixed2 -> set_row_field e2 f1
    | Rabsent, Rabsent -> ()
    | Reither (false, tl, _, e1), Rpresent (Some t2) when not fixed1 -> (
      set_row_field e1 f2;
      update_level !env (repr more).level t2;
      try List.iter (fun t1 -> unify env t1 t2) tl
      with exn ->
        e1 := None;
        raise exn)
    | Rpresent (Some t1), Reither (false, tl, _, e2) when not fixed2 -> (
      set_row_field e2 f1;
      update_level !env (repr more).level t1;
      try List.iter (unify env t1) tl
      with exn ->
        e2 := None;
        raise exn)
    | Reither (true, [], _, e1), Rpresent None when not fixed1 ->
      set_row_field e1 f2
    | Rpresent None, Reither (true, [], _, e2) when not fixed2 ->
      set_row_field e2 f1
    | _ -> raise (Unify [])

let unify env ty1 ty2 =
  let snap = Btype.snapshot () in
  try unify env ty1 ty2
  with Unify trace ->
    undo_compress snap;
    raise (Unify (expand_trace !env trace))

let unify_gadt ~newtype_level:lev (env : Env.t ref) ty1 ty2 =
  try
    current_univar_pairs () := [];
    current_newtype_level () := Some lev;
    set_mode_pattern ~generate:true ~injective:true (fun () ->
        unify env ty1 ty2);
    current_newtype_level () := None;
    Type_pairs.clear (unify_eq_set ())
  with e ->
    current_newtype_level () := None;
    Type_pairs.clear (unify_eq_set ());
    raise e

let unify_var env t1 t2 =
  let t1 = repr t1 and t2 = repr t2 in
  if t1 == t2 then ()
  else
    match (t1.desc, t2.desc) with
    | Tvar _, Tconstr _ when deep_occur t1 t2 -> unify (ref env) t1 t2
    | Tvar _, _ -> (
      let reset_tracing = check_trace_gadt_instances env in
      try
        occur env t1 t2;
        update_level env t1.level t2;
        link_type t1 t2;
        reset_trace_gadt_instances reset_tracing
      with Unify trace ->
        reset_trace_gadt_instances reset_tracing;
        let expanded_trace = expand_trace env ((t1, t2) :: trace) in
        raise (Unify expanded_trace))
    | _ -> unify (ref env) t1 t2

let _ = unify' := unify_var

let unify_pairs env ty1 ty2 pairs =
  current_univar_pairs () := pairs;
  unify env ty1 ty2

let unify env ty1 ty2 = unify_pairs (ref env) ty1 ty2 []

(**** Special cases of unification ****)

let expand_head_trace env t =
  let reset_tracing = check_trace_gadt_instances env in
  let t = expand_head_unif env t in
  reset_trace_gadt_instances reset_tracing;
  t

(* Unify [t] with an n-ary arrow taking parameters with the given labels.
   Return the parameter types and the result type. *)
let filter_arrow_n ~env t (labels : arg_label list) =
  let t = expand_head_trace env t in
  match t.desc with
  | Tvar _ ->
    let lv = t.level in
    let params = List.map (fun l -> {lbl = l; typ = newvar2 lv}) labels in
    let t2 = newvar2 lv in
    link_type t (newty2 lv (Tarrow (params, t2)));
    (List.map (fun (p : Types.arg) -> p.typ) params, t2)
  | Tarrow (params, ret)
    when List.length params = List.length labels
         && List.for_all2
              (fun l (p : Types.arg) -> Asttypes.same_arg_label l p.lbl)
              labels params ->
    (List.map (fun (p : Types.arg) -> p.typ) params, ret)
  | _ -> raise (Unify [])

(* Used by [filter_method]. *)
let rec filter_method_field env name ty =
  let ty = expand_head_trace env ty in
  match ty.desc with
  | Tvar _ ->
    let level = ty.level in
    let ty1 = newvar2 level and ty2 = newvar2 level in
    let ty' =
      newty2 level
        (Tfield
           {
             name;
             mutability = ref (Mutability_value Asttypes.Immutable);
             typ = ty1;
             rest = ty2;
           })
    in
    link_type ty ty';
    ty1
  | Tfield {name = n; typ = ty1; rest = ty2} ->
    if n = name then ty1 else filter_method_field env name ty2
  | _ -> raise (Unify [])

type object_field_write_error = Owrite_missing | Owrite_not_mutable

(* Look up [name] for assignment in the object type [ty].
   - A [Mutable] field yields its type.
   - An [Immutable] field is promoted iff the row ends in a [Tvar], the
     same predicate [unify_mutability] uses.
     [object_row_is_structurally_open] also holds for rigid [Tunivar] and
     private-row [Tconstr] terminators. It cannot therefore gate promotion;
     in particular, ordinary copies of a private row share the declaration's
     mutability cell, so a write would later be saved as [@set] in the .cmi.
   - An absent field is added as [Mutable] through a [Tvar] rest; on a
     closed or private row the write is rejected as missing. *)
let filter_object_field_for_write env name ty :
    (type_expr, object_field_write_error) Result.t =
  let rec write_field ~can_promote ty =
    let ty = expand_head_trace env ty in
    match ty.desc with
    | Tvar _ ->
      let level = ty.level in
      let ty1 = newvar2 level and ty2 = newvar2 level in
      let ty' =
        newty2 level
          (Tfield
             {
               name;
               mutability = ref (Mutability_value Asttypes.Mutable);
               typ = ty1;
               rest = ty2;
             })
      in
      link_type ty ty';
      Ok ty1
    | Tfield ({name = n; mutability; typ} as f) ->
      if n = name then
        match mutability_repr mutability with
        | Asttypes.Mutable -> Ok typ
        | Immutable ->
          if can_promote then (
            set_mutability
              (mutability_ref_repr mutability)
              (Mutability_value Asttypes.Mutable);
            Ok typ)
          else Error Owrite_not_mutable
      else write_field ~can_promote f.rest
    | _ -> Error Owrite_missing
  in
  let ty = expand_head_trace env ty in
  match ty.desc with
  | Tvar _ ->
    let ty1 = newvar () in
    let ty' = newobj ty1 in
    update_level env ty.level ty';
    link_type ty ty';
    write_field ~can_promote:true ty1
  | Tobject f -> write_field ~can_promote:(is_Tvar (object_row ty)) f
  | _ -> Error Owrite_missing

(* Require a readable [name] field and return its type. If lookup reaches a
   [Tvar] row terminator, it can acquire the missing field. Rigid and closed
   rows cannot. This operation does not require or introduce write capability. *)
let filter_method env name ty =
  let ty = expand_head_trace env ty in
  match ty.desc with
  | Tvar _ ->
    let ty1 = newvar () in
    let ty' = newobj ty1 in
    update_level env ty.level ty';
    link_type ty ty';
    filter_method_field env name ty1
  | Tobject f -> filter_method_field env name f
  | _ -> raise (Unify [])

let moregen_occur env level ty =
  let rec occur ty =
    let ty = repr ty in
    if ty.level > level then (
      if is_Tvar ty && ty.level >= generic_level - 1 then raise Occur;
      ty.level <- pivot_level - ty.level;
      match ty.desc with
      | Tvariant row when static_row row -> iter_row occur row
      | _ -> iter_type_expr occur ty)
  in
  (try
     occur ty;
     unmark_type ty
   with Occur ->
     unmark_type ty;
     raise (Unify []));
  (* also check for free univars *)
  occur_univar env ty;
  update_level env level ty

let may_instantiate inst_nongen t1 =
  if inst_nongen then t1.level <> generic_level - 1
  else t1.level = generic_level

let rec moregen inst_nongen type_pairs env t1 t2 =
  if t1 == t2 then ()
  else
    let t1 = repr t1 in
    let t2 = repr t2 in
    if t1 == t2 then ()
    else
      try
        match (t1.desc, t2.desc) with
        | Tvar _, _ when may_instantiate inst_nongen t1 ->
          moregen_occur env t1.level t2;
          occur env t1 t2;
          link_type t1 t2
        | Tconstr (p1, [], _), Tconstr (p2, [], _) when Path.same p1 p2 -> ()
        | _ -> (
          let t1' = expand_head env t1 in
          let t2' = expand_head env t2 in
          (* Expansion may have changed the representative of the types... *)
          let t1' = repr t1' and t2' = repr t2' in
          if t1' == t2' then ()
          else
            try Type_pairs.find type_pairs (t1', t2')
            with Not_found -> (
              Type_pairs.add type_pairs (t1', t2') ();
              match (t1'.desc, t2'.desc) with
              | Tvar _, _ when may_instantiate inst_nongen t1' ->
                moregen_occur env t1'.level t2;
                link_type t1' t2
              | Tarrow (params1, ret1), Tarrow (params2, ret2)
                when List.length params1 = List.length params2
                     && List.for_all2
                          (fun (a1 : Types.arg) (a2 : Types.arg) ->
                            Asttypes.same_arg_label a1.lbl a2.lbl)
                          params1 params2 ->
                List.iter2
                  (fun (a1 : Types.arg) (a2 : Types.arg) ->
                    moregen inst_nongen type_pairs env a1.typ a2.typ)
                  params1 params2;
                moregen inst_nongen type_pairs env ret1 ret2
              | Ttuple tl1, Ttuple tl2 ->
                moregen_list inst_nongen type_pairs env tl1 tl2
              | Tconstr (p1, tl1, _), Tconstr (p2, tl2, _) when Path.same p1 p2
                ->
                moregen_list inst_nongen type_pairs env tl1 tl2
              | Tpackage (p1, n1, tl1), Tpackage (p2, n2, tl2) -> (
                try
                  unify_package env
                    (moregen_list inst_nongen type_pairs env)
                    t1'.level p1 n1 tl1 t2'.level p2 n2 tl2
                with Not_found -> raise (Unify []))
              | Tvariant row1, Tvariant row2 ->
                moregen_row inst_nongen type_pairs env row1 row2
              | Tobject fi1, Tobject fi2 ->
                moregen_fields inst_nongen type_pairs env fi1 fi2
              | Tfield _, Tfield _ ->
                (* Actually unused *)
                moregen_fields inst_nongen type_pairs env t1' t2'
              | Tnil, Tnil -> ()
              | Tpoly (t1, []), Tpoly (t2, []) ->
                moregen inst_nongen type_pairs env t1 t2
              | Tpoly (t1, tl1), Tpoly (t2, tl2) ->
                enter_poly env (current_univar_pairs ()) t1 tl1 t2 tl2
                  (moregen inst_nongen type_pairs env)
              | Tunivar _, Tunivar _ ->
                unify_univar t1' t2' !(current_univar_pairs ())
              | _, _ -> raise (Unify [])))
      with Unify trace -> raise (Unify ((t1, t2) :: trace))

and moregen_list inst_nongen type_pairs env tl1 tl2 =
  if List.length tl1 <> List.length tl2 then raise (Unify []);
  List.iter2 (moregen inst_nongen type_pairs env) tl1 tl2

and moregen_fields inst_nongen type_pairs env ty1 ty2 =
  let fields1, rest1 = flatten_fields ty1
  and fields2, rest2 = flatten_fields ty2 in
  let pairs, miss1, miss2 = associate_fields fields1 fields2 in
  if miss1 <> [] then raise (Unify []);
  moregen inst_nongen type_pairs env rest1
    (build_fields (repr ty2).level miss2 rest2);
  List.iter
    (fun (f1, f2) ->
      if mutability_repr f1.f_mut <> mutability_repr f2.f_mut then
        raise (Unify []);
      try moregen inst_nongen type_pairs env f1.f_typ f2.f_typ
      with Unify trace ->
        raise
          (Unify
             (( newty
                  (Tfield
                     {
                       name = f1.f_name;
                       mutability = f1.f_mut;
                       typ = f1.f_typ;
                       rest = rest2;
                     }),
                newty
                  (Tfield
                     {
                       name = f2.f_name;
                       mutability = f2.f_mut;
                       typ = f2.f_typ;
                       rest = rest2;
                     }) )
             :: trace)))
    pairs

and moregen_row inst_nongen type_pairs env row1 row2 =
  let row1 = row_repr row1 and row2 = row_repr row2 in
  let rm1 = repr row1.row_more and rm2 = repr row2.row_more in
  if rm1 == rm2 then ()
  else
    let may_inst =
      (is_Tvar rm1 && may_instantiate inst_nongen rm1) || rm1.desc = Tnil
    in
    let r1, r2, pairs = merge_row_fields row1.row_fields row2.row_fields in
    let r1, r2 =
      if row2.row_closed then
        (filter_row_fields may_inst r1, filter_row_fields false r2)
      else (r1, r2)
    in
    if r1 <> [] || (row1.row_closed && ((not row2.row_closed) || r2 <> [])) then
      raise (Unify []);
    (match (rm1.desc, rm2.desc) with
    | Tunivar _, Tunivar _ -> unify_univar rm1 rm2 !(current_univar_pairs ())
    | Tunivar _, _ | _, Tunivar _ -> raise (Unify [])
    | _ when static_row row1 -> ()
    | _ when may_inst ->
      let ext =
        newgenty (Tvariant {row2 with row_fields = r2; row_name = None})
      in
      moregen_occur env rm1.level ext;
      link_type rm1 ext
    | Tconstr _, Tconstr _ -> moregen inst_nongen type_pairs env rm1 rm2
    | _ -> raise (Unify []));
    List.iter
      (fun (_l, f1, f2) ->
        let f1 = row_field_repr f1 and f2 = row_field_repr f2 in
        if f1 == f2 then ()
        else
          match (f1, f2) with
          | Rpresent (Some t1), Rpresent (Some t2) ->
            moregen inst_nongen type_pairs env t1 t2
          | Rpresent None, Rpresent None -> ()
          | Reither (false, tl1, _, e1), Rpresent (Some t2) when may_inst ->
            set_row_field e1 f2;
            List.iter (fun t1 -> moregen inst_nongen type_pairs env t1 t2) tl1
          | Reither (c1, tl1, _, e1), Reither (c2, tl2, m2, e2) ->
            if e1 != e2 then (
              if c1 && not c2 then raise (Unify []);
              set_row_field e1 (Reither (c2, [], m2, e2));
              if List.length tl1 = List.length tl2 then
                List.iter2 (moregen inst_nongen type_pairs env) tl1 tl2
              else
                match tl2 with
                | t2 :: _ ->
                  List.iter
                    (fun t1 -> moregen inst_nongen type_pairs env t1 t2)
                    tl1
                | [] -> if tl1 <> [] then raise (Unify []))
          | Reither (true, [], _, e1), Rpresent None when may_inst ->
            set_row_field e1 f2
          | Reither (_, _, _, e1), Rabsent when may_inst -> set_row_field e1 f2
          | Rabsent, Rabsent -> ()
          | _ -> raise (Unify []))
      pairs

(* Must empty univar_pairs first *)
let moregen inst_nongen type_pairs env patt subj =
  current_univar_pairs () := [];
  moregen inst_nongen type_pairs env patt subj

(*
   Non-generic variable can be instantiated only if [inst_nongen] is
   true. So, [inst_nongen] should be set to false if the subject might
   contain non-generic variables (and we do not want them to be
   instantiated).
   Usually, the subject is given by the user, and the pattern
   is unimportant.  So, no need to propagate abbreviations.
*)
let moregeneral env inst_nongen pat_sch subj_sch =
  let old_level = !(current_level ()) in
  current_level () := generic_level - 1;
  (*
     Generic variables are first duplicated with [instance].  So,
     their levels are lowered to [generic_level - 1].  The subject is
     then copied with [duplicate_type].  That way, its levels won't be
     changed.
  *)
  let subj = duplicate_type (instance env subj_sch) in
  current_level () := generic_level;
  (* Duplicate generic variables *)
  let patt = instance env pat_sch in
  let res =
    try
      moregen inst_nongen (Type_pairs.create 13) env patt subj;
      true
    with Unify _ -> false
  in
  current_level () := old_level;
  res

(* Alternative approach: "rigidify" a type scheme,
   and check validity after unification *)
(* Simpler, no? *)

let rec rigidify_rec vars ty =
  let ty = repr ty in
  if ty.level >= lowest_level then (
    ty.level <- pivot_level - ty.level;
    match ty.desc with
    | Tvar _ -> if not (List.memq ty !vars) then vars := ty :: !vars
    | Tvariant row ->
      let row = row_repr row in
      let more = repr row.row_more in
      (if is_Tvar more && not (row_fixed row) then
         let more' = newty2 more.level more.desc in
         let row' =
           {row with row_fixed = true; row_fields = []; row_more = more'}
         in
         link_type more (newty2 ty.level (Tvariant row')));
      iter_row (rigidify_rec vars) row;
      (* only consider the row variable if the variant is not static *)
      if not (static_row row) then rigidify_rec vars (row_more row)
    | _ -> iter_type_expr (rigidify_rec vars) ty)

let rigidify ty =
  let vars = ref [] in
  rigidify_rec vars ty;
  unmark_type ty;
  !vars

let all_distinct_vars env vars =
  let tyl = ref [] in
  List.for_all
    (fun ty ->
      let ty = expand_head env ty in
      if List.memq ty !tyl then false
      else (
        tyl := ty :: !tyl;
        is_Tvar ty))
    vars

let matches env ty ty' =
  let snap = snapshot () in
  let vars = rigidify ty in
  cleanup_abbrev ();
  let ok =
    try
      unify env ty ty';
      all_distinct_vars env vars
    with Unify _ -> false
  in
  backtrack snap;
  ok

(*********************************************)
(*  Equivalence between parameterized types  *)
(*********************************************)

let expand_head_rigid env ty =
  let old = !(rigid_variants ()) in
  rigid_variants () := true;
  let ty' = expand_head env ty in
  rigid_variants () := old;
  ty'

let normalize_subst subst =
  if
    List.exists
      (function
        | {desc = Tlink _}, _ | _, {desc = Tlink _} -> true
        | _ -> false)
      !subst
  then subst := List.map (fun (t1, t2) -> (repr t1, repr t2)) !subst

let rec eqtype rename type_pairs subst env t1 t2 =
  if t1 == t2 then ()
  else
    let t1 = repr t1 in
    let t2 = repr t2 in
    if t1 == t2 then ()
    else
      try
        match (t1.desc, t2.desc) with
        | Tvar _, Tvar _ when rename -> (
          try
            normalize_subst subst;
            if List.assq t1 !subst != t2 then raise (Unify [])
          with Not_found ->
            if List.exists (fun (_, t) -> t == t2) !subst then raise (Unify []);
            subst := (t1, t2) :: !subst)
        | Tconstr (p1, [], _), Tconstr (p2, [], _) when Path.same p1 p2 -> ()
        | _ -> (
          let t1' = expand_head_rigid env t1 in
          let t2' = expand_head_rigid env t2 in
          (* Expansion may have changed the representative of the types... *)
          let t1' = repr t1' and t2' = repr t2' in
          if t1' == t2' then ()
          else
            try Type_pairs.find type_pairs (t1', t2')
            with Not_found -> (
              Type_pairs.add type_pairs (t1', t2') ();
              match (t1'.desc, t2'.desc) with
              | Tvar _, Tvar _ when rename -> (
                try
                  normalize_subst subst;
                  if List.assq t1' !subst != t2' then raise (Unify [])
                with Not_found ->
                  if List.exists (fun (_, t) -> t == t2') !subst then
                    raise (Unify []);
                  subst := (t1', t2') :: !subst)
              | Tarrow (params1, ret1), Tarrow (params2, ret2)
                when List.length params1 = List.length params2
                     && List.for_all2
                          (fun (a1 : Types.arg) (a2 : Types.arg) ->
                            Asttypes.same_arg_label a1.lbl a2.lbl)
                          params1 params2 ->
                List.iter2
                  (fun (a1 : Types.arg) (a2 : Types.arg) ->
                    eqtype rename type_pairs subst env a1.typ a2.typ)
                  params1 params2;
                eqtype rename type_pairs subst env ret1 ret2
              | Ttuple tl1, Ttuple tl2 ->
                eqtype_list rename type_pairs subst env tl1 tl2
              | Tconstr (p1, tl1, _), Tconstr (p2, tl2, _) when Path.same p1 p2
                ->
                eqtype_list rename type_pairs subst env tl1 tl2
              | Tpackage (p1, n1, tl1), Tpackage (p2, n2, tl2) -> (
                try
                  unify_package env
                    (eqtype_list rename type_pairs subst env)
                    t1'.level p1 n1 tl1 t2'.level p2 n2 tl2
                with Not_found -> raise (Unify []))
              | Tvariant row1, Tvariant row2 ->
                eqtype_row rename type_pairs subst env row1 row2
              | Tobject fi1, Tobject fi2 ->
                eqtype_fields rename type_pairs subst env fi1 fi2
              | Tfield _, Tfield _ ->
                (* Actually unused *)
                eqtype_fields rename type_pairs subst env t1' t2'
              | Tnil, Tnil -> ()
              | Tpoly (t1, []), Tpoly (t2, []) ->
                eqtype rename type_pairs subst env t1 t2
              | Tpoly (t1, tl1), Tpoly (t2, tl2) ->
                enter_poly env (current_univar_pairs ()) t1 tl1 t2 tl2
                  (eqtype rename type_pairs subst env)
              | Tunivar _, Tunivar _ ->
                unify_univar t1' t2' !(current_univar_pairs ())
              | _, _ -> raise (Unify [])))
      with Unify trace -> raise (Unify ((t1, t2) :: trace))

and eqtype_list rename type_pairs subst env tl1 tl2 =
  if List.length tl1 <> List.length tl2 then raise (Unify []);
  List.iter2 (eqtype rename type_pairs subst env) tl1 tl2

and eqtype_fields rename type_pairs subst env ty1 ty2 : unit =
  let fields1, rest1 = flatten_fields ty1 in
  let fields2, rest2 = flatten_fields ty2 in
  (* First check if same row => already equal *)
  let same_row =
    rest1 == rest2
    || Type_pairs.mem type_pairs (rest1, rest2)
    || (rename && List.mem (rest1, rest2) !subst)
  in
  if same_row then ()
  else
    (* Try expansion, needed when called from Includecore.type_manifest *)
    match expand_head_rigid env rest2 with
    | {desc = Tobject ty2} -> eqtype_fields rename type_pairs subst env ty1 ty2
    | _ ->
      let pairs, miss1, miss2 = associate_fields fields1 fields2 in
      eqtype rename type_pairs subst env rest1 rest2;
      if miss1 <> [] || miss2 <> [] then raise (Unify []);
      List.iter
        (fun (f1, f2) ->
          if mutability_repr f1.f_mut <> mutability_repr f2.f_mut then
            raise (Unify []);
          try eqtype rename type_pairs subst env f1.f_typ f2.f_typ
          with Unify trace ->
            raise
              (Unify
                 (( newty
                      (Tfield
                         {
                           name = f1.f_name;
                           mutability = f1.f_mut;
                           typ = f1.f_typ;
                           rest = rest2;
                         }),
                    newty
                      (Tfield
                         {
                           name = f2.f_name;
                           mutability = f2.f_mut;
                           typ = f2.f_typ;
                           rest = rest2;
                         }) )
                 :: trace)))
        pairs

and eqtype_row rename type_pairs subst env row1 row2 =
  (* Try expansion, needed when called from Includecore.type_manifest *)
  match expand_head_rigid env (row_more row2) with
  | {desc = Tvariant row2} -> eqtype_row rename type_pairs subst env row1 row2
  | _ ->
    let row1 = row_repr row1 and row2 = row_repr row2 in
    let r1, r2, pairs = merge_row_fields row1.row_fields row2.row_fields in
    if
      row1.row_closed <> row2.row_closed
      || ((not row1.row_closed) && (r1 <> [] || r2 <> []))
      || filter_row_fields false (r1 @ r2) <> []
    then raise (Unify []);
    if not (static_row row1) then
      eqtype rename type_pairs subst env row1.row_more row2.row_more;
    List.iter
      (fun (_, f1, f2) ->
        match (row_field_repr f1, row_field_repr f2) with
        | Rpresent (Some t1), Rpresent (Some t2) ->
          eqtype rename type_pairs subst env t1 t2
        | Reither (c1, [], _, _), Reither (c2, [], _, _) when c1 = c2 -> ()
        | Reither (c1, t1 :: tl1, _, _), Reither (c2, t2 :: tl2, _, _)
          when c1 = c2 ->
          eqtype rename type_pairs subst env t1 t2;
          if List.length tl1 = List.length tl2 then
            (* if same length allow different types (meaning?) *)
            List.iter2 (eqtype rename type_pairs subst env) tl1 tl2
          else (
            (* otherwise everything must be equal *)
            List.iter (eqtype rename type_pairs subst env t1) tl2;
            List.iter (fun t1 -> eqtype rename type_pairs subst env t1 t2) tl1)
        | Rpresent None, Rpresent None -> ()
        | Rabsent, Rabsent -> ()
        | _ -> raise (Unify []))
      pairs

(* Must empty univar_pairs first *)
let eqtype_list rename type_pairs subst env tl1 tl2 =
  current_univar_pairs () := [];
  let snap = Btype.snapshot () in
  try
    eqtype_list rename type_pairs subst env tl1 tl2;
    backtrack snap
  with exn ->
    backtrack snap;
    raise exn

(* Two modes: with or without renaming of variables *)
let equal env rename tyl1 tyl2 =
  try
    eqtype_list rename (Type_pairs.create 11) (ref []) env tyl1 tyl2;
    true
  with Unify _ -> false

(*************************)
(*  Class type matching  *)
(*************************)

(***************)
(*  Subtyping  *)
(***************)

(**** Build a subtype of a given type. ****)

(* build_subtype:
   [visited] traces traversed object and variant types
   [loops] is a mapping from variables to variables, to reproduce
     positive loops
   [posi] true if the current variance is positive
   [level] number of expansions/enlargement allowed on this branch *)

let warn_key =
  Request_local.new_key (fun () ->
      ref false (* whether double coercion might do better *))
let warn () = Domain.DLS.get warn_key
let pred_expand n = if n mod 2 = 0 && n > 0 then pred n else n
let pred_enlarge n = if n mod 2 = 1 then pred n else n

type change = Unchanged | Equiv | Changed [@@immediate]

let[@inline] max (c1 : change) (c2 : change) : change =
  Obj.magic (Int.max (Obj.magic c1 : int) (Obj.magic c2 : int))
let collect l = List.fold_left (fun c1 (_, c2) -> max c1 c2) Unchanged l

let rec filter_visited = function
  | [] -> []
  | {desc = Tobject _ | Tvariant _} :: _ as l -> l
  | _ :: l -> filter_visited l

let memq_warn t visited =
  if List.memq t visited then (
    warn () := true;
    true)
  else false

let rec lid_of_path = function
  | Path.Pident id -> Longident.Lident (Ident.name id)
  | Path.Pdot (p1, s, _) -> Longident.Ldot (lid_of_path p1, s)
  (* Applicative-functor application paths (Path.Papply) are produced
     internally (applicative functors are on by default) even though ReScript's
     surface syntax cannot reference such a path directly. Render the
     application by name (e.g. "F(Arg)") rather than aborting, so any diagnostic
     that reaches here degrades gracefully instead of crashing the compiler. *)
  | Path.Papply _ as p -> Longident.Lident (Path.name p)

let has_constr_row' env t = has_constr_row (expand_abbrev env t)

let rec build_subtype env visited loops posi level t =
  let t = repr t in
  match t.desc with
  | Tvar _ ->
    if posi then
      try
        let t' = List.assq t loops in
        warn () := true;
        (t', Equiv)
      with Not_found -> (t, Unchanged)
    else (t, Unchanged)
  | Tarrow (params, ret) ->
    if memq_warn t visited then (t, Unchanged)
    else
      let visited = t :: visited in
      let params' =
        List.map
          (fun (arg : Types.arg) ->
            let t1, c1 =
              build_subtype env visited loops (not posi) level arg.typ
            in
            ({arg with typ = t1}, c1))
          params
      in
      let t2, c2 = build_subtype env visited loops posi level ret in
      let c = List.fold_left (fun acc (_, c1) -> max acc c1) c2 params' in
      if c > Unchanged then (newty (Tarrow (List.map fst params', t2)), c)
      else (t, Unchanged)
  | Ttuple tlist ->
    if memq_warn t visited then (t, Unchanged)
    else
      let visited = t :: visited in
      let tlist' =
        List.map (build_subtype env visited loops posi level) tlist
      in
      let c = collect tlist' in
      if c > Unchanged then (newty (Ttuple (List.map fst tlist')), c)
      else (t, Unchanged)
  | Tconstr (p, _, _)
    when level > 0 && generic_abbrev env p && safe_abbrev env t
         && not (has_constr_row' env t) ->
    let t' = repr (expand_abbrev env t) in
    let level' = pred_expand level in
    let t'', c = build_subtype env visited loops posi level' t' in
    if c > Unchanged then (t'', c) else (t, Unchanged)
  | Tconstr (p, tl, _abbrev) -> (
    if
      (* Must check recursion on constructors, since we do not always
         expand them *)
      memq_warn t visited
    then (t, Unchanged)
    else
      let visited = t :: visited in
      try
        let decl = Env.find_type p env in
        if
          level = 0 && generic_abbrev env p && safe_abbrev env t
          && not (has_constr_row' env t)
        then warn () := true;
        let tl' =
          List.map2
            (fun v t ->
              let co, cn = Variance.get_upper v in
              if cn then
                if co then (t, Unchanged)
                else build_subtype env visited loops (not posi) level t
              else if co then build_subtype env visited loops posi level t
              else (newvar (), Changed))
            decl.type_variance tl
        in
        let c = collect tl' in
        if c > Unchanged then (newconstr p (List.map fst tl'), c)
        else (t, Unchanged)
      with Not_found -> (t, Unchanged))
  | Tvariant row ->
    let row = row_repr row in
    if memq_warn t visited || not (static_row row) then (t, Unchanged)
    else
      let level' = pred_enlarge level in
      let visited =
        t :: (if level' < level then [] else filter_visited visited)
      in
      let fields = filter_row_fields false row.row_fields in
      let fields =
        List.map
          (fun ((l, f) as orig) ->
            match row_field_repr f with
            | Rpresent None ->
              if posi then ((l, Reither (true, [], false, ref None)), Unchanged)
              else (orig, Unchanged)
            | Rpresent (Some t) ->
              let t', c = build_subtype env visited loops posi level' t in
              let f =
                if posi && level > 0 then Reither (false, [t'], false, ref None)
                else Rpresent (Some t')
              in
              ((l, f), c)
            | _ -> assert false)
          fields
      in
      let c = collect fields in
      let row =
        {
          row_fields = List.map fst fields;
          row_more = newvar ();
          row_closed = posi;
          row_fixed = false;
          row_name = (if c > Unchanged then None else row.row_name);
        }
      in
      (newty (Tvariant row), Changed)
  | Tobject t1 ->
    if memq_warn t visited || object_row_is_structurally_open t1 then
      (t, Unchanged)
    else
      let level' = pred_enlarge level in
      let visited =
        t :: (if level' < level then [] else filter_visited visited)
      in
      let t1', c = build_subtype env visited loops posi level' t1 in
      if c > Unchanged then (newty (Tobject t1'), c) else (t, Unchanged)
  | Tfield ({typ = t1; rest = t2} as f) ->
    let t1', c1 =
      match mutability_repr f.mutability with
      | Asttypes.Mutable ->
        (* Do not enlarge a mutable field's type. The unification performed
           after enlargement will then require the source and target field
           types to be equivalent. *)
        (t1, Unchanged)
      | Immutable -> build_subtype env visited loops posi level t1
    in
    let t2', c2 = build_subtype env visited loops posi level t2 in
    let c = max c1 c2 in
    if c > Unchanged then
      ( newty
          (Tfield
             {
               f with
               (* The enlarged type is an approximation, not a view of the
                  declared type: it gets its own unlinked cell, so trial
                  unification can never promote the declared target or the
                  coercion result through it. *)
               mutability =
                 ref (Mutability_value (mutability_repr f.mutability));
               typ = t1';
               rest = t2';
             }),
        c )
    else (t, Unchanged)
  | Tnil ->
    if posi then
      let v = newvar () in
      (v, Changed)
    else (
      warn () := true;
      (t, Unchanged))
  | Tsubst _ | Tlink _ -> assert false
  | Tpoly (t1, tl) ->
    let t1', c = build_subtype env visited loops posi level t1 in
    if c > Unchanged then (newty (Tpoly (t1', tl)), c) else (t, Unchanged)
  | Tunivar _ | Tpackage _ -> (t, Unchanged)

let enlarge_type env ty =
  warn () := false;
  (* [level = 4] allows 2 expansions involving objects/variants *)
  let ty', _ = build_subtype env [] [] true 4 ty in
  (ty', !(warn ()))

(**** Check whether a type is a subtype of another type. ****)

(*
    During the traversal, a trace of visited types is maintained. It
    is printed in case of error.
    Constraints (pairs of types that must be equals) are accumulated
    rather than being enforced straight. Indeed, the result would
    otherwise depend on the order in which these constraints are
    enforced.
    A function enforcing these constraints is returned. That way, type
    variables can be bound to their actual values before this function
    is called (see Typecore).
    Only well-defined abbreviations are expanded (hence the tests
    [generic_abbrev ...]).
*)

let subtypes_key = Request_local.new_key (fun () -> Type_pairs.create 17)
let subtypes () = Domain.DLS.get subtypes_key

let subtype_error env trace =
  raise (Subtype (expand_trace env (List.rev trace), [], None))

let extract_concrete_typedecl_opt env t =
  match extract_concrete_typedecl env t with
  | v -> Some v
  | exception Not_found -> None

(* Whether [t2] is a private record or variant that [t1], another type, would
   be coerced into *)
let coerces_into_private_type env t1 t2 =
  match extract_concrete_typedecl_opt env t2 with
  | Some
      ( p2,
        _,
        {type_private = Private; type_kind = Type_record _ | Type_variant _} )
    -> (
    match extract_concrete_typedecl_opt env t1 with
    | Some (p1, _, _) -> not (Path.same p1 p2)
    | None -> true)
  | Some _ | None -> false

(* The explanation when [bool] or [unit] is coerced to or from another type,
   or a variant and an abstract type are coerced to each other, like
   [Date.t :> t] *)
let other_type_coercion_context env t1 t2 =
  let kind t =
    match extract_concrete_typedecl_opt env t with
    | Some (_, p, _) when Variant_coercion.is_bool_or_unit p -> `Bool_or_unit p
    | Some (p, _, {type_kind = Type_variant _ as kind}) -> `Variant (p, kind)
    | Some _ -> `Other
    | None -> (
      match (repr (expand_head env t)).desc with
      | Tconstr (p, _, _) -> `Abstract p
      | _ -> `Other)
  in
  match (kind t1, kind t2) with
  | `Bool_or_unit typename, _ | _, `Bool_or_unit typename ->
    Some (Coercion_with_bool_or_unit {typename})
  | `Abstract left_typename, `Variant (right_typename, right_type_kind) ->
    Some
      (Different_type_kinds
         {
           left_typename;
           right_typename;
           left_type_kind = Type_abstract;
           right_type_kind;
         })
  | `Variant (left_typename, left_type_kind), `Abstract right_typename ->
    Some
      (Different_type_kinds
         {
           left_typename;
           right_typename;
           left_type_kind;
           right_type_kind = Type_abstract;
         })
  | (`Abstract _ | `Variant _ | `Other), (`Abstract _ | `Variant _ | `Other) ->
    None

(* Whether a variant constructor coerces to the same-named constructor of the
   target variant, and if not, whether the error can say why *)
type constructor_coercion =
  | Coerces
  | Fails_with of subtype_context
  | Fails_unexplained

(* We use the expand_head_opt version of expand_head to get access
   to the manifest type of private abbreviations. *)
let rec get_unboxed_type_representation env ty fuel =
  if fuel < 0 then None
  else
    let ty = repr (expand_head_opt env ty) in
    match ty.desc with
    | Tconstr (p, args, _) -> (
      match Env.find_type p env with
      | exception Not_found -> Some ty
      | {type_representation = Boxed} -> Some ty
      | {
       type_params;
       type_kind =
         ( Type_record ([{ld_type = ty2; _}], _)
         | Type_variant ([{cd_args = Cstr_tuple [ty2]; _}], _)
         | Type_variant ([{cd_args = Cstr_record [{ld_type = ty2; _}]; _}], _) );
      } ->
        get_unboxed_type_representation env
          (apply env type_params ty2 args)
          (fuel - 1)
      | {type_kind = Type_abstract} ->
        None
        (* This case can occur when checking a recursive unboxed type
           declaration. *)
      | _ -> assert false (* only the above can be unboxed *))
    | _ -> Some ty

let get_unboxed_type_representation env ty =
  (* Do not give too much fuel: PR#7424 *)
  get_unboxed_type_representation env ty 100

(* Whether a closed polymorphic variant whose constructors have no payload is
   a subtype of [ty]: of int when all constructors are numbers (#1, #2), of
   string when none is. A row with type variables is not supported. *)
let variant_is_subtype env (row_desc : row_desc) (ty : type_expr) =
  let is_base_type base_ty_path =
    let ty = expand_head_opt env (correct_levels ty) in
    let ty =
      match ty.desc with
      | Tconstr (p, _, _) -> (
        match Env.find_type p env with
        | {type_representation = Unboxed} -> (
          match get_unboxed_type_representation env ty with
          | None -> ty
          | Some ty2 -> ty2)
        | _ -> ty
        | exception Not_found -> ty)
      | _ -> ty
    in
    match ty.desc with
    | Tconstr (p, _, _) -> Path.same p base_ty_path
    | _ -> false
  in
  match row_desc with
  | {row_closed = true; row_fields = (name, (Rabsent | Rpresent None)) :: rest}
    ->
    if Ext_string.is_valid_hash_number name then
      List.for_all
        (function
          | name, (Rabsent | Rpresent None) ->
            Ext_string.is_valid_hash_number name
          | _ -> false)
        rest
      && is_base_type Predef.path_int
    else
      List.for_all
        (function
          | name, (Rabsent | Rpresent None) ->
            not (Ext_string.is_valid_hash_number name)
          | _ -> false)
        rest
      && is_base_type Predef.path_string
  | _ -> false

(* Which steps [subtype_rec] may take from one type to a different one *)
type subtype_steps =
  | All_steps  (** Every coercion [:>] knows *)
  | Same_classes
      (** Only between two class types that state the same classes, each
          naming a class; everything else has to unify *)

(* The class of the values of [t] and its declared superclasses, nearest
   first: what the first declaration on its expansion chain that states a
   shape says, as [Variant_layout.recognized_as] reads it. *)
let class_of env t =
  let rec walk fuel t =
    match (repr t).desc with
    | Tconstr (path, _, _) when fuel > 0 -> (
      match Env.find_type path env with
      | {type_shape = Recognized_as (InstanceType (Class {name; ancestors}))} ->
        Some (name, ancestors)
      | {type_shape = Recognized_as _ | Never_undefined} -> None
      | {type_shape = Unstated} | (exception Not_found) -> (
        match try_expand_once_opt env t with
        | expanded -> walk (fuel - 1) expanded
        | exception Cannot_expand -> None))
    | _ -> None
  in
  walk 100 t

(* Whether [t] is nothing but a class: its declaration carries [@instanceOf]
   itself, and is abstract or a private abbreviation of a type that names
   another class, of which it declares a subclass. Every instance of the class
   is then a value of [t]. A declaration with a record, an object or another
   abstract type behind it, one that has its class only from the type it
   abbreviates, as [@notUndefined type t = private element] does, or one that
   restates that class, as [@instanceOf("Element") type t = private element]
   does, has values that only its own module makes. *)
let rec names_class ?(fuel = 100) env t =
  match (repr t).desc with
  | Tconstr (path, [], _) when fuel > 0 -> (
    match Env.find_type path env with
    | {type_kind = Type_abstract; type_attributes; type_manifest; type_private}
      -> (
      match Runtime_attributes.process_runtime_annotation type_attributes with
      | Some (Instance_of name) -> (
        match type_manifest with
        | None -> true
        | Some body -> (
          let body = expand_head env body in
          type_private = Private
          && names_class ~fuel:(fuel - 1) env body
          &&
          match class_of env body with
          | Some (superclass, _) -> superclass <> name
          | None -> false))
      | Some (Not_undefined | Type_of _) | None -> false)
    | _ -> false
    | exception Not_found -> false)
  | _ -> false

(* K(t) in UntaggedVariants.md, from [class_of env t]: the class of a class
   type and the superclasses its declaration states *)
let stated_classes (name, ancestors) = name :: ancestors

(* A class of a relative module, as in [@module("./shapes.js")], is found
   from the file that declares the type. The path alone does not say which
   file that is, so two declarations with the same path may name two classes. *)
let class_of_relative_module (name : Variant_runtime.Instance.class_name) =
  match name.module_ with
  | Some module_ -> External_ffi_types.is_package_relative_path module_
  | None -> false

(* What the class rule says of [(t1 :> t2)] *)
type class_coercion =
  | Stated  (** [t1] states every class [t2] states: the coercion holds *)
  | Not_stated of {
      source:
        Variant_runtime.Instance.class_name
        * Variant_runtime.Instance.class_name list;
      target:
        Variant_runtime.Instance.class_name
        * Variant_runtime.Instance.class_name list;
      missing: Variant_runtime.Instance.class_name list;
    }  (** [missing], nonempty: the classes [t2] states and [t1] does not *)
  | Relative_module of Variant_runtime.Instance.class_name
      (** [t1] states the classes of [t2] as written, but this one is of a
          relative module, which no other declaration is known to state *)

(* The class rule for [t1] a class type and [t2] that names a class, see
   [names_class]; [None] where it does not apply. *)
let class_coercion env t1 t2 =
  match (class_of env t1, class_of env t2) with
  | Some source, Some target when names_class env t2 -> (
    let source_classes = stated_classes source in
    match
      List.filter
        (fun c -> not (List.mem c source_classes))
        (stated_classes target)
    with
    | _ :: _ as missing -> Some (Not_stated {source; target; missing})
    | [] -> (
      match List.find_opt class_of_relative_module (stated_classes target) with
      | Some relative -> Some (Relative_module relative)
      | None -> Some Stated))
  | _ -> None

let rec subtype_rec ~steps env trace t1 t2 cstrs =
  let t1 = repr t1 in
  let t2 = repr t2 in
  if t1 == t2 then cstrs
  else
    try
      Type_pairs.find (subtypes ()) (t1, t2);
      cstrs
    with Not_found -> (
      Type_pairs.add (subtypes ()) (t1, t2) ();
      match (t1.desc, t2.desc) with
      | Tvar _, _ | _, Tvar _ ->
        (trace, t1, t2, !(current_univar_pairs ()), None) :: cstrs
      | Tarrow (params1, ret1), Tarrow (params2, ret2)
        when List.length params1 = List.length params2
             && List.for_all2
                  (fun (a1 : Types.arg) (a2 : Types.arg) ->
                    Asttypes.same_arg_label a1.lbl a2.lbl)
                  params1 params2 ->
        let cstrs =
          List.fold_left2
            (fun cstrs (a1 : Types.arg) (a2 : Types.arg) ->
              subtype_rec ~steps env
                ((a2.typ, a1.typ) :: trace)
                a2.typ a1.typ cstrs)
            cstrs params1 params2
        in
        subtype_rec ~steps env ((ret1, ret2) :: trace) ret1 ret2 cstrs
      | Ttuple tl1, Ttuple tl2 ->
        (* TODO(subtype-errors) Tuple as context *)
        subtype_list ~steps env trace tl1 tl2 cstrs
      | Tconstr (p1, [], _), Tconstr (p2, [], _) when Path.same p1 p2 -> cstrs
      | Tconstr (p1, _tl1, _abbrev1), _
        when generic_abbrev env p1 && safe_abbrev env t1 ->
        subtype_rec ~steps env trace (expand_abbrev env t1) t2 cstrs
      | _, Tconstr (p2, _tl2, _abbrev2)
        when generic_abbrev env p2 && safe_abbrev env t2 ->
        subtype_rec ~steps env trace t1 (expand_abbrev env t2) cstrs
      | Tconstr (p1, tl1, _), Tconstr (p2, tl2, _) when Path.same p1 p2 -> (
        try
          let decl = Env.find_type p1 env in
          List.fold_left2
            (fun cstrs v (t1, t2) ->
              let co, cn = Variance.get_upper v in
              if co then
                if cn then
                  (* Invariant type argument: check both ways *)
                  if
                    subtype_rec ~steps env ((t1, t2) :: trace) t1 t2 [] = []
                    && subtype_rec ~steps env ((t2, t1) :: trace) t2 t1 [] = []
                  then cstrs
                  else
                    ( trace,
                      newty2 t1.level (Ttuple [t1]),
                      newty2 t2.level (Ttuple [t2]),
                      !(current_univar_pairs ()),
                      None )
                    :: cstrs
                else subtype_rec ~steps env ((t1, t2) :: trace) t1 t2 cstrs
              else if cn then
                subtype_rec ~steps env ((t2, t1) :: trace) t2 t1 cstrs
              else if steps = Same_classes then
                (* [:>] may change an unused parameter, such as the tag of a
                   phantom type; equality may not *)
                subtype_rec ~steps env ((t1, t2) :: trace) t1 t2 cstrs
              else cstrs)
            cstrs decl.type_variance (List.combine tl1 tl2)
        with Not_found ->
          (trace, t1, t2, !(current_univar_pairs ()), None) :: cstrs)
      | Tconstr (_, [], _), Tconstr (_, [], _)
        when steps = Same_classes
             && class_coercion env t1 t2 = Some Stated
             && class_coercion env t2 t1 = Some Stated ->
        cstrs
      | _ when steps = Same_classes ->
        (trace, t1, t2, !(current_univar_pairs ()), None) :: cstrs
      | Tconstr (p1, [], _), Tconstr (p2, [], _)
        when match class_coercion env t1 t2 with
             | Some (Stated | Not_stated _) -> true
             (* The declaration of the class itself is reached through the
                abbreviations below *)
             | Some (Relative_module _) -> not (generic_private_abbrev env p1)
             | None -> false -> (
        (* A class type coerces to another when it states every class the
           other states. Where the two types must be equal (an invariant
           parameter, a mutable field) the check runs both ways, which two
           declarations stating the same classes pass. *)
        let refused context =
          (trace, t1, t2, !(current_univar_pairs ()), Some context) :: cstrs
        in
        match class_coercion env t1 t2 with
        | Some Stated | None -> cstrs
        | Some
            (Not_stated
               {
                 source = source_class, source_ancestors;
                 target = target_class, target_ancestors;
                 missing;
               }) ->
          refused
            (Class_not_stated
               {
                 source = p1;
                 source_class;
                 source_ancestors;
                 target = p2;
                 target_class;
                 target_ancestors;
                 missing;
               })
        | Some (Relative_module class_name) ->
          refused (Class_of_relative_module {target = p2; class_name}))
      | Tconstr (p1, _, _), _ when generic_private_abbrev env p1 ->
        subtype_rec ~steps env trace (expand_abbrev_opt env t1) t2 cstrs
      | Tconstr (p, [], _), _ when Path.same p Predef.path_unknown ->
        (* Only [unknown] itself coerces to and from [unknown] *)
        (trace, t1, t2, !(current_univar_pairs ()), Some Coercion_from_unknown)
        :: cstrs
      | _, Tconstr (p, [], _) when Path.same p Predef.path_unknown ->
        (trace, t1, t2, !(current_univar_pairs ()), Some Coercion_to_unknown)
        :: cstrs
      | _, Tconstr _ when coerces_into_private_type env t1 t2 ->
        (* Only the module defining a private record or variant builds its
           values; a coercion from another type would build one anywhere *)
        let typename =
          match extract_concrete_typedecl_opt env t2 with
          | Some (p2, _, _) -> p2
          | None -> assert false
        in
        ( trace,
          t1,
          t2,
          !(current_univar_pairs ()),
          Some (Coercion_into_private_type {typename}) )
        :: cstrs
      | Tconstr (p1, [], _), Tconstr (p2, [], _)
        when Path.same p1 Predef.path_int && Path.same p2 Predef.path_float ->
        (* Int can always be coerced to float *)
        cstrs
      | Tconstr (path, [], _), Tconstr (_, [], _)
        when Variant_coercion.can_coerce_primitive path
             && extract_concrete_typedecl_opt env t2
                |> Variant_coercion.can_try_coerce_variant_to_primitive_opt
                |> Option.is_some -> (
        (* type coercion for primitives (int/float/string) to elgible unboxed variants:
           - must be unboxed
           - must have a constructor case with a supported and matching primitive payload *)
        match
          Variant_coercion.can_try_coerce_variant_to_primitive_opt
            (extract_concrete_typedecl_opt env t2)
        with
        | Some (p, constructors, unboxed) -> (
          (* A catch-all case like [String(string)] holds the primitive, and
             only an unboxed variant represents it as the primitive itself *)
          let covered =
            Variant_coercion.variant_has_case_covering_type constructors
              ~path_is_same_fn:(fun p -> Path.same p path)
          in
          match (covered, unboxed) with
          | true, true -> cstrs
          | true, false ->
            ( trace,
              t1,
              t2,
              !(current_univar_pairs ()),
              Some
                (Coercion_target_variant_not_unboxed
                   {variant_name = p; primitive = path}) )
            :: cstrs
          | false, _ ->
            ( trace,
              t1,
              t2,
              !(current_univar_pairs ()),
              Some
                (Coercion_target_variant_does_not_cover_type
                   {variant_name = p; primitive = path; unboxed}) )
            :: cstrs)
        | None ->
          (* Unclear when this case actually happens. *)
          ( trace,
            t1,
            t2,
            !(current_univar_pairs ()),
            Some (Generic {error_code = "VCPMMVD"}) )
          :: cstrs)
      | Tconstr (_, [], _), Tconstr (path, [], _)
        when Variant_coercion.can_coerce_primitive path
             && extract_concrete_typedecl_opt env t1
                |> Variant_coercion.can_try_coerce_variant_to_primitive_opt
                |> Option.is_some -> (
        (* type coercion for variants to primitives *)
        match
          Variant_coercion.can_try_coerce_variant_to_primitive_opt
            (extract_concrete_typedecl_opt env t1)
        with
        | Some (p, constructors, unboxed) ->
          let runtime_representation_issues =
            constructors
            |> Variant_coercion
               .variant_has_same_runtime_representation_as_target
                 ~target_path:path ~unboxed
          in
          if List.length runtime_representation_issues <> 0 then
            ( trace,
              t1,
              t2,
              !(current_univar_pairs ()),
              Some
                (Variant_constructor_runtime_representation_mismatch
                   {issues = runtime_representation_issues; variant_name = p})
            )
            :: cstrs
          else cstrs
        | None -> (trace, t1, t2, !(current_univar_pairs ()), None) :: cstrs)
      | Tconstr (_, [], _), Tconstr (_, [], _) -> (
        (* type coercion for variants and records *)
        match
          (extract_concrete_typedecl env t1, extract_concrete_typedecl env t2)
        with
        | (_, p1, _), (_, p2, _)
          when Variant_coercion.is_bool_or_unit p1
               || Variant_coercion.is_bool_or_unit p2 ->
          (* No other type coerces to or from [bool] or [unit], and the
             variant errors below would describe them as variants *)
          ( trace,
            t1,
            t2,
            !(current_univar_pairs ()),
            Some
              (Coercion_with_bool_or_unit
                 {
                   typename =
                     (if Variant_coercion.is_bool_or_unit p1 then p1 else p2);
                 }) )
          :: cstrs
        | ( ( p1,
              _,
              {
                type_kind = Type_variant (c1, layout_ref1);
                type_representation = type_representation1;
              } ),
            ( p2,
              _,
              {
                type_kind = Type_variant (c2, layout_ref2);
                type_representation = type_representation2;
              } ) ) -> (
          let layout1 = Variant_runtime.get_layout layout_ref1 in
          let layout2 = Variant_runtime.get_layout layout_ref2 in
          let configuration1 =
            Variant_coercion.runtime_configuration
              ~type_representation:type_representation1 ~layout:layout1
          in
          let configuration2 =
            Variant_coercion.runtime_configuration
              ~type_representation:type_representation2 ~layout:layout2
          in
          match
            Variant_coercion.variant_configuration_can_be_coerced configuration1
              configuration2
          with
          | Error issue ->
            ( trace,
              t1,
              t2,
              !(current_univar_pairs ()),
              Some
                (Variant_configurations_mismatch
                   {left_variant_name = p1; right_variant_name = p2; issue}) )
            :: cstrs
          | Ok () ->
            let c2_constructor_names = c2 |> List.map (fun c -> c.cd_id.name) in
            let incompatible_constructor_names =
              c1
              |> List.filter_map (fun c ->
                  if List.mem c.cd_id.name c2_constructor_names then None
                  else Some c.cd_id.name)
            in
            if incompatible_constructor_names <> [] then
              ( trace,
                t1,
                t2,
                !(current_univar_pairs ()),
                Some
                  (Variant_configurations_mismatch
                     {
                       left_variant_name = p1;
                       right_variant_name = p2;
                       issue =
                         Incompatible_constructor_count
                           {constructor_names = incompatible_constructor_names};
                     }) )
              :: cstrs
            else
              let constructor_map = Hashtbl.create (List.length c2) in
              c2
              |> List.iteri (fun position (c : Types.constructor_declaration) ->
                  Hashtbl.add constructor_map (Ident.name c.cd_id) (c, position));
              let constructor_coercions =
                c1
                |> List.mapi
                     (fun position1 (c : Types.constructor_declaration) ->
                       let constructor_name = Ident.name c.cd_id in
                       let payload_mismatch payloads =
                         Fails_with
                           (Variant_constructor_payload_mismatch
                              {
                                left_variant_name = p1;
                                right_variant_name = p2;
                                constructor_name;
                                payloads;
                              })
                       in
                       (* The tags agree, or the error names both *)
                       let check_tags position2 coerce_payloads =
                         let left_tag =
                           Variant_runtime.constructor_tag layout1 position1
                         in
                         let right_tag =
                           Variant_runtime.constructor_tag layout2 position2
                         in
                         if
                           Variant_coercion.variant_representation_matches
                             left_tag right_tag
                         then coerce_payloads ()
                         else
                           Fails_with
                             (Variant_constructor_tag_mismatch
                                {
                                  left_variant_name = p1;
                                  right_variant_name = p2;
                                  constructor_name;
                                  left_tag;
                                  right_tag;
                                })
                       in
                       (* Whether payload types [tl1] coerce to [tl2] *)
                       let payloads_coerce tl1 tl2 =
                         match subtype_list ~steps env trace tl1 tl2 cstrs with
                         | lst -> List.length lst = List.length cstrs
                         | exception _ -> false
                       in
                       match
                         (c, Hashtbl.find_opt constructor_map constructor_name)
                       with
                       | ( {Types.cd_args = Cstr_record fields1},
                           Some
                             ({Types.cd_args = Cstr_record fields2}, position2)
                         ) ->
                         check_tags position2 (fun () ->
                             let violations, tl1, tl2 =
                               Record_coercion.check_record_fields fields1
                                 fields2
                             in
                             match violations with
                             | [] ->
                               if payloads_coerce tl1 tl2 then Coerces
                               else payload_mismatch None
                             | violations ->
                               (* The inline record types are named like the
                                  compiler prints them, e.g. [v1.A]. *)
                               let inline_record_name p =
                                 Path.Pdot (p, constructor_name, Path.nopos)
                               in
                               Fails_with
                                 (Record_fields_mismatch
                                    {
                                      left_record_name = inline_record_name p1;
                                      right_record_name = inline_record_name p2;
                                      issues = violations;
                                    }))
                       | ( {Types.cd_args = Cstr_tuple tl1},
                           Some ({Types.cd_args = Cstr_tuple tl2}, position2) )
                         ->
                         check_tags position2 (fun () ->
                             if payloads_coerce tl1 tl2 then Coerces
                             else payload_mismatch (Some (tl1, tl2)))
                       | _, Some _ ->
                         (* An inline record on one side, a tuple on the
                            other *)
                         payload_mismatch None
                       | _, None ->
                         (* Reported above as a missing constructor *)
                         Fails_unexplained)
              in
              if
                List.for_all
                  (function
                    | Coerces -> true
                    | Fails_with _ | Fails_unexplained -> false)
                  constructor_coercions
              then cstrs
              else
                (* Report the first failure the error can explain *)
                let context =
                  List.find_map
                    (function
                      | Fails_with context -> Some context
                      | Coerces | Fails_unexplained -> None)
                    constructor_coercions
                in
                (trace, t1, t2, !(current_univar_pairs ()), context) :: cstrs)
        | ( (p1, _, {type_kind = Type_record (fields1, repr1)}),
            (p2, _, {type_kind = Type_record (fields2, repr2)}) ) ->
          let same_repr =
            match (repr1, repr2) with
            (* Not between [Record_array] and [Record_regular]: an object is
               no array, and an array coerced to an object record would
               still pass for the array case of an untagged variant *)
            | Record_regular, Record_regular | Record_array, Record_array ->
              true (* handled in the fields checks *)
            | Record_unboxed b1, Record_unboxed b2 -> b1 = b2
            | Record_inlined _, Record_inlined _ -> repr1 = repr2
            | Record_extension, Record_extension -> true
            | _ -> false
          in
          if same_repr then
            let violations, tl1, tl2 =
              Record_coercion.check_record_fields fields1 fields2
            in
            if violations <> [] then
              ( trace,
                t1,
                t2,
                !(current_univar_pairs ()),
                Some
                  (Record_fields_mismatch
                     {
                       left_record_name = p1;
                       right_record_name = p2;
                       issues = violations;
                     }) )
              :: cstrs
            else subtype_list ~steps env trace tl1 tl2 cstrs
          else
            ( trace,
              t1,
              t2,
              !(current_univar_pairs ()),
              match (repr1, repr2) with
              | Record_regular, Record_array ->
                Some
                  (Record_array_mismatch
                     {array_record_name = p2; object_record_name = p1})
              | Record_array, Record_regular ->
                Some
                  (Record_array_mismatch
                     {array_record_name = p1; object_record_name = p2})
              | _ -> None (* TODO(subtype-errors) Record representation *) )
            :: cstrs
        | (p1, _, {type_kind = tk1}), (p2, _, {type_kind = tk2}) ->
          ( trace,
            t1,
            t2,
            !(current_univar_pairs ()),
            Some
              (Different_type_kinds
                 {
                   left_typename = p1;
                   right_typename = p2;
                   left_type_kind = tk1;
                   right_type_kind = tk2;
                 }) )
          :: cstrs
        | exception Not_found ->
          ( trace,
            t1,
            t2,
            !(current_univar_pairs ()),
            other_type_coercion_context env t1 t2 )
          :: cstrs)
      (* | (_, Tconstr(p2, _, _)) when generic_private_abbrev false env p2 ->
         subtype_rec ~steps env trace t1 (expand_abbrev_opt env t2) cstrs *)
      | Tobject f1, Tobject f2
        when is_Tvar (object_row f1) && is_Tvar (object_row f2) ->
        (* Same row variable implies same object. *)
        (trace, t1, t2, !(current_univar_pairs ()), None) :: cstrs
      | Tobject f1, Tobject f2 -> subtype_fields ~steps env trace f1 f2 cstrs
      | Tvariant row1, Tvariant row2 -> (
        try subtype_row ~steps env trace row1 row2 cstrs
        with Exit ->
          (trace, t1, t2, !(current_univar_pairs ()), None) :: cstrs)
      | Tvariant {row_closed = true; row_fields}, Tconstr (_, [], _)
        when extract_concrete_typedecl_opt env t2
             |> Variant_coercion.can_try_coerce_polyvariant_to_variant -> (
        (* TODO(subtype-errors) Polyvariant to variant *)
        match extract_concrete_typedecl env t2 with
        | ( _,
            _,
            {
              type_kind = Type_variant (variant_constructors, layout_ref);
              type_representation;
            } ) -> (
          let layout = Variant_runtime.get_layout layout_ref in
          let {Variant_runtime.unboxed} =
            Variant_coercion.runtime_configuration ~type_representation ~layout
          in
          match
            Variant_coercion.can_coerce_polyvariant_to_variant ~row_fields
              ~variant_constructors ~unboxed
          with
          | Ok _ -> cstrs
          | Error _ ->
            (trace, t1, t2, !(current_univar_pairs ()), None) :: cstrs)
        | _ -> (trace, t1, t2, !(current_univar_pairs ()), None) :: cstrs)
      | Tvariant v, _ when variant_is_subtype env (row_repr v) t2 -> cstrs
      | Tpoly (u1, []), Tpoly (u2, []) ->
        subtype_rec ~steps env trace u1 u2 cstrs
      | Tpoly (u1, tl1), Tpoly (u2, []) ->
        let _, u1' = instance_poly ~fixed:false tl1 u1 in
        subtype_rec ~steps env trace u1' u2 cstrs
      | Tpoly (u1, tl1), Tpoly (u2, tl2) -> (
        try
          enter_poly env (current_univar_pairs ()) u1 tl1 u2 tl2 (fun t1 t2 ->
              subtype_rec ~steps env trace t1 t2 cstrs)
        with Unify _ ->
          (trace, t1, t2, !(current_univar_pairs ()), None) :: cstrs)
      | Tpackage (p1, nl1, tl1), Tpackage (p2, nl2, tl2) -> (
        try
          let ntl1 = complete_type_list env nl2 t1.level (Mty_ident p1) nl1 tl1
          and ntl2 =
            complete_type_list env nl1 t2.level (Mty_ident p2) nl2 tl2
              ~allow_absent:true
          in
          let cstrs' =
            List.map
              (fun (n2, t2) ->
                (trace, List.assoc n2 ntl1, t2, !(current_univar_pairs ()), None))
              ntl2
          in
          if eq_package_path env p1 p2 then cstrs' @ cstrs
          else
            (* need to check module subtyping *)
            let snap = Btype.snapshot () in
            try
              List.iter (fun (_, t1, t2, _, _) -> unify env t1 t2) cstrs';
              if !package_subtype env p1 nl1 tl1 p2 nl2 tl2 then (
                Btype.backtrack snap;
                cstrs' @ cstrs)
              else raise (Unify [])
            with Unify _ ->
              Btype.backtrack snap;
              raise Not_found
        with Not_found ->
          (trace, t1, t2, !(current_univar_pairs ()), None) :: cstrs)
      | _, _ -> (trace, t1, t2, !(current_univar_pairs ()), None) :: cstrs)

and subtype_list ~steps env trace tl1 tl2 cstrs =
  if List.length tl1 <> List.length tl2 then subtype_error env trace;
  List.fold_left2
    (fun cstrs t1 t2 -> subtype_rec ~steps env ((t1, t2) :: trace) t1 t2 cstrs)
    cstrs tl1 tl2

and subtype_fields ~steps env trace ty1 ty2 cstrs =
  (* Assume that either rest1 or rest2 is not Tvar *)
  let fields1, rest1 = flatten_fields ty1 in
  let fields2, rest2 = flatten_fields ty2 in
  let pairs, miss1, miss2 = associate_fields fields1 fields2 in
  let cstrs =
    if rest2.desc = Tnil then cstrs
    else if miss1 = [] then
      subtype_rec ~steps env ((rest1, rest2) :: trace) rest1 rest2 cstrs
    else
      ( trace,
        build_fields (repr ty1).level miss1 rest1,
        rest2,
        !(current_univar_pairs ()),
        None )
      :: cstrs
  in
  let cstrs =
    if miss2 = [] then cstrs
    else
      ( trace,
        rest1,
        build_fields (repr ty2).level miss2 (newvar ()),
        !(current_univar_pairs ()),
        None )
      :: cstrs
  in
  List.fold_left
    (fun cstrs (f1, f2) ->
      (* These fields are always present *)
      match mutability_repr f2.f_mut with
      | Asttypes.Immutable ->
        (* Read-only target: covariant; a mutable source just forgets its
           write permission. *)
        subtype_rec ~steps env
          ((f1.f_typ, f2.f_typ) :: trace)
          f1.f_typ f2.f_typ cstrs
      | Mutable ->
        (* A writable target requires equivalent field types. Add a deferred
           unification constraint over transient one-field fragments. The
           source fragment retains [rest1], allowing [unify_fields] to observe
           whether the source row was open before it unifies the tails and, if
           so, promote the field. These fragments borrow the existing cells;
           they are consumed by deferred constraint enforcement and must not
           be copied, generalized, or persisted. *)
        let src =
          newty
            (Tfield
               {
                 name = f1.f_name;
                 mutability = f1.f_mut;
                 typ = f1.f_typ;
                 rest = rest1;
               })
        in
        let tgt =
          newty
            (Tfield
               {
                 name = f2.f_name;
                 mutability = f2.f_mut;
                 typ = f2.f_typ;
                 rest = newvar ();
               })
        in
        (trace, src, tgt, !(current_univar_pairs ()), None) :: cstrs)
    cstrs pairs

and subtype_row ~steps env trace row1 row2 cstrs =
  let row1 = row_repr row1 and row2 = row_repr row2 in
  let r1, r2, pairs = merge_row_fields row1.row_fields row2.row_fields in
  let more1 = repr row1.row_more and more2 = repr row2.row_more in
  match (more1.desc, more2.desc) with
  | Tconstr (p1, _, _), Tconstr (p2, _, _) when Path.same p1 p2 ->
    subtype_rec ~steps env ((more1, more2) :: trace) more1 more2 cstrs
  | (Tvar _ | Tconstr _ | Tnil), (Tvar _ | Tconstr _ | Tnil)
    when row1.row_closed && r1 = [] ->
    List.fold_left
      (fun cstrs (_, f1, f2) ->
        match (row_field_repr f1, row_field_repr f2) with
        | (Rpresent None | Reither (true, _, _, _)), Rpresent None -> cstrs
        | Rpresent (Some t1), Rpresent (Some t2) ->
          subtype_rec ~steps env ((t1, t2) :: trace) t1 t2 cstrs
        | Reither (false, t1 :: _, _, _), Rpresent (Some t2) ->
          subtype_rec ~steps env ((t1, t2) :: trace) t1 t2 cstrs
        | Rabsent, _ -> cstrs
        | _ -> raise Exit)
      cstrs pairs
  | Tunivar _, Tunivar _
    when row1.row_closed = row2.row_closed && r1 = [] && r2 = [] ->
    let cstrs =
      subtype_rec ~steps env ((more1, more2) :: trace) more1 more2 cstrs
    in
    List.fold_left
      (fun cstrs (_, f1, f2) ->
        match (row_field_repr f1, row_field_repr f2) with
        | Rpresent None, Rpresent None
        | Reither (true, [], _, _), Reither (true, [], _, _)
        | Rabsent, Rabsent ->
          cstrs
        | Rpresent (Some t1), Rpresent (Some t2)
        | Reither (false, [t1], _, _), Reither (false, [t2], _, _) ->
          subtype_rec ~steps env ((t1, t2) :: trace) t1 t2 cstrs
        | _ -> raise Exit)
      cstrs pairs
  | _ -> raise Exit

let subtype env ty1 ty2 =
  Type_pairs.clear (subtypes ());
  current_univar_pairs () := [];
  (* Build constraint set. *)
  let cstrs = subtype_rec ~steps:All_steps env [(ty1, ty2)] ty1 ty2 [] in
  Type_pairs.clear (subtypes ());
  (* Enforce constraints. *)
  function
  | () ->
    List.iter
      (function
        | trace0, t1, t2, pairs, ctx -> (
          try unify_pairs (ref env) t1 t2 pairs
          with Unify trace ->
            raise
              (Subtype
                 ( expand_trace env (List.rev trace0),
                   List.tl (List.tl trace),
                   ctx ))))
      (List.rev cstrs)

(* Whether two types are equal up to class types that state the same classes,
   each naming a class: one coerces to the other with [:>] in both directions
   and everywhere inside another type. The types are left as they were when
   the answer is no. *)
let equal_up_to_class_declarations env t1 t2 =
  let snapshot = Btype.snapshot () and levels = save_levels () in
  Type_pairs.clear (subtypes ());
  current_univar_pairs () := [];
  match
    let cstrs = subtype_rec ~steps:Same_classes env [(t1, t2)] t1 t2 [] in
    Type_pairs.clear (subtypes ());
    List.iter
      (fun (_, t1, t2, pairs, _) -> unify_pairs (ref env) t1 t2 pairs)
      (List.rev cstrs)
  with
  | () -> true
  | exception (Unify _ | Subtype _) ->
    Type_pairs.clear (subtypes ());
    Btype.backtrack snapshot;
    set_levels levels;
    false

(* Whether an expression of type [ty] is accepted, without a written [:>],
   where [expected] is and the two do not unify: both are class types and
   [(ty :> expected)] holds, or the two are equal up to class declarations.
   Inside another type a class type that states more classes is not accepted:
   a written coercion says what is meant there. The types are left as they
   were when the answer is no. *)
let coerces_between_class_declarations env ty expected =
  let class_type t =
    match t.desc with
    | Tconstr (_, [], _) -> class_of env t <> None
    | _ -> false
  in
  let source = expand_head env ty and target = expand_head env expected in
  class_type source && class_type target
  &&
  (Type_pairs.clear (subtypes ());
   let cstrs = subtype_rec ~steps:All_steps env [] source target [] in
   Type_pairs.clear (subtypes ());
   cstrs = [])
  || equal_up_to_class_declarations env ty expected

(*******************)
(*  Miscellaneous  *)
(*******************)

(* Utility for printing. The resulting type is not used in computation. *)
let rec unalias_object ty =
  let ty = repr ty in
  match ty.desc with
  | Tfield f -> newty2 ty.level (Tfield {f with rest = unalias_object f.rest})
  | Tvar _ | Tnil -> newty2 ty.level ty.desc
  | Tunivar _ -> ty
  | Tconstr _ -> newvar2 ty.level
  | _ -> assert false

let unalias ty =
  let ty = repr ty in
  match ty.desc with
  | Tvar _ | Tunivar _ -> ty
  | Tvariant row ->
    let row = row_repr row in
    let more = row.row_more in
    newty2 ty.level (Tvariant {row with row_more = newty2 more.level more.desc})
  | Tobject ty -> newty2 ty.level (Tobject (unalias_object ty))
  | _ -> newty2 ty.level ty.desc

(* Check whether an abbreviation expands to itself. *)
let cyclic_abbrev env id ty =
  let rec check_cycle seen ty =
    let ty = repr ty in
    match ty.desc with
    | Tconstr (p, _tl, _abbrev) -> (
      (match p with
        | Path.Pident p -> Ident.same p id
        | _ -> false)
      || List.memq ty seen
      ||
      try check_cycle (ty :: seen) (expand_abbrev_opt env ty) with
      | Cannot_expand -> false
      | Unify _ -> true)
    | _ -> false
  in
  check_cycle [] ty

(* Check for non-generalizable type variables *)
exception Non_closed0
let visited_key = Request_local.new_key (fun () -> ref Type_set.empty)
let visited () = Domain.DLS.get visited_key

let rec closed_schema_rec env ty =
  let ty = repr ty in
  if Type_set.mem ty !(visited ()) then ()
  else (
    visited () := Type_set.add ty !(visited ());
    match ty.desc with
    | Tvar _ when ty.level <> generic_level -> raise Non_closed0
    | Tconstr _ -> (
      let old = !(visited ()) in
      try iter_type_expr (closed_schema_rec env) ty
      with Non_closed0 -> (
        try
          visited () := old;
          closed_schema_rec env (try_expand_head try_expand_safe env ty)
        with Cannot_expand -> raise Non_closed0))
    | Tfield {typ = t1; rest = t2} ->
      closed_schema_rec env t1;
      closed_schema_rec env t2
    | Tvariant row ->
      let row = row_repr row in
      iter_row (closed_schema_rec env) row;
      if not (static_row row) then closed_schema_rec env row.row_more
    | _ -> iter_type_expr (closed_schema_rec env) ty)

(* Return whether all variables of type [ty] are generic. *)
let closed_schema env ty =
  visited () := Type_set.empty;
  try
    closed_schema_rec env ty;
    visited () := Type_set.empty;
    true
  with Non_closed0 ->
    visited () := Type_set.empty;
    false

(* Normalize a type before printing, saving... *)
(* Cannot use mark_type because deep_occur uses it too *)
let rec normalize_type_rec env visited ty =
  let ty = repr ty in
  if not (Type_set.mem ty !visited) then (
    visited := Type_set.add ty !visited;
    let tm = row_of_type ty in
    (if (not (is_Tconstr ty)) && is_constr_row ~allow_ident:false tm then
       match tm.desc with
       (* PR#7348 *)
       | Tconstr (Path.Pdot (m, i, pos), tl, _abbrev) ->
         let i' = String.sub i 0 (String.length i - 4) in
         log_type ty;
         ty.desc <- Tconstr (Path.Pdot (m, i', pos), tl, ref Mnil)
       | _ -> assert false
     else
       match ty.desc with
       | Tvariant row ->
         let row = row_repr row in
         let fields =
           List.map
             (fun (l, f0) ->
               let f = row_field_repr f0 in
               ( l,
                 match f with
                 | Reither (b, ty :: (_ :: _ as tyl), m, e) ->
                   let tyl' =
                     List.fold_left
                       (fun tyl ty ->
                         if
                           List.exists
                             (fun ty' -> equal env false [ty] [ty'])
                             tyl
                         then tyl
                         else ty :: tyl)
                       [ty] tyl
                   in
                   if f != f0 || List.length tyl' < List.length tyl then
                     Reither (b, List.rev tyl', m, e)
                   else f
                 | _ -> f ))
             row.row_fields
         in
         let fields =
           List.sort
             (fun (p, _) (q, _) -> compare p q)
             (List.filter (fun (_, fi) -> fi <> Rabsent) fields)
         in
         log_type ty;
         ty.desc <- Tvariant {row with row_fields = fields}
       | Tobject fi ->
         let fi = repr fi in
         if fi.level < lowest_level then ()
         else
           let fields, row = flatten_fields fi in
           let fi' = build_fields fi.level fields row in
           log_type ty;
           fi.desc <- fi'.desc
       | _ -> ());
    iter_type_expr (normalize_type_rec env visited) ty)

let normalize_type env ty = normalize_type_rec env (ref Type_set.empty) ty

(*************************)
(*  Remove dependencies  *)
(*************************)

(*
   Variables are left unchanged. Other type nodes are duplicated, with
   levels set to generic level.
   We cannot use Tsubst here, because unification may be called by
   expand_abbrev.
*)

let nondep_hash_key = Request_local.new_key (fun () -> Type_hash.create 47)
let nondep_hash () = Domain.DLS.get nondep_hash_key
let nondep_variants_key = Request_local.new_key (fun () -> Type_hash.create 17)
let nondep_variants () = Domain.DLS.get nondep_variants_key
let clear_hash () =
  Type_hash.clear (nondep_hash ());
  Type_hash.clear (nondep_variants ())

let with_nondep_copy_session f =
  (* [nondep_type_rec] cannot use [Tsubst] because abbreviation expansion can
     unify while the copy is in progress. Mutability cells may nevertheless be
     temporarily linked by [copy_type_desc]. Semantic operations follow their
     representatives, so any such unification updates the copy under
     construction; the source link is restored when this session ends. *)
  with_copy_session (fun () ->
      match f () with
      | result ->
        clear_hash ();
        result
      | exception exn ->
        clear_hash ();
        raise exn)

let rec nondep_type_rec env id ty =
  match ty.desc with
  | Tvar _ | Tunivar _ -> ty
  | Tlink ty -> nondep_type_rec env id ty
  | _ -> (
    try Type_hash.find (nondep_hash ()) ty
    with Not_found ->
      let ty' = newgenvar () in
      (* Stub *)
      Type_hash.add (nondep_hash ()) ty ty';
      ty'.desc <-
        (match ty.desc with
        | Tconstr (p, tl, _abbrev) ->
          if Path.isfree id p then
            try
              Tlink
                (nondep_type_rec env id
                   (expand_abbrev env (newty2 ty.level ty.desc)))
              (*
                 The [Tlink] is important. The expanded type may be a
                 variable, or may not be completely copied yet
                 (recursive type), so one cannot just take its
                 description.
               *)
            with Cannot_expand | Unify _ -> raise Not_found
          else Tconstr (p, List.map (nondep_type_rec env id) tl, ref Mnil)
        | Tpackage (p, nl, tl) when Path.isfree id p ->
          let p' = normalize_package_path env p in
          if Path.isfree id p' then raise Not_found;
          Tpackage (p', nl, List.map (nondep_type_rec env id) tl)
        | Tobject t1 -> Tobject (nondep_type_rec env id t1)
        | Tvariant row -> (
          let row = row_repr row in
          let more = repr row.row_more in
          (* We must keep sharing according to the row variable *)
          try
            let ty2 = Type_hash.find (nondep_variants ()) more in
            (* This variant type has been already copied *)
            Type_hash.add (nondep_hash ()) ty ty2;
            Tlink ty2
          with Not_found -> (
            (* Register new type first for recursion *)
            Type_hash.add (nondep_variants ()) more ty';
            let static = static_row row in
            let more' = if static then newgenty Tnil else more in
            (* Return a new copy *)
            let row = copy_row (nondep_type_rec env id) true row true more' in
            match row.row_name with
            | Some (p, _tl) when Path.isfree id p ->
              Tvariant {row with row_name = None}
            | _ -> Tvariant row))
        | _ -> copy_type_desc (nondep_type_rec env id) ty.desc);
      ty')

let nondep_type env id ty =
  with_nondep_copy_session (fun () -> nondep_type_rec env id ty)

let () = nondep_type' := nondep_type

let unroll_abbrev id tl ty =
  let ty = repr ty and path = Path.Pident id in
  if is_Tvar ty || List.exists (deep_occur ty) tl || is_object_type path then ty
  else
    let ty' = newty2 ty.level ty.desc in
    link_type ty (newty2 ty.level (Tconstr (path, tl, ref Mnil)));
    ty'

(* Preserve sharing inside type declarations. *)
let nondep_type_decl env mid id is_covariant decl =
  with_nondep_copy_session (fun () ->
      let params = List.map (nondep_type_rec env mid) decl.type_params in
      let tk =
        try map_kind (nondep_type_rec env mid) decl.type_kind
        with Not_found when is_covariant -> Type_abstract
      and tm =
        try
          match decl.type_manifest with
          | None -> None
          | Some ty ->
            Some (unroll_abbrev id params (nondep_type_rec env mid ty))
        with Not_found when is_covariant -> None
      in
      let priv =
        match tm with
        | Some ty when Btype.has_constr_row ty -> Private
        | _ -> decl.type_private
      in
      {
        type_params = params;
        type_arity = decl.type_arity;
        type_kind = tk;
        type_manifest = tm;
        type_private = priv;
        type_variance = decl.type_variance;
        type_newtype_level = None;
        type_loc = decl.type_loc;
        type_attributes = decl.type_attributes;
        type_immediate = decl.type_immediate;
        type_representation = decl.type_representation;
        type_shape = decl.type_shape;
        type_inlined_types = decl.type_inlined_types;
      })

(* Preserve sharing inside extension constructors. *)
let nondep_extension_constructor env mid ext =
  with_nondep_copy_session (fun () ->
      let type_path, type_params =
        if Path.isfree mid ext.ext_type_path then
          let ty =
            newgenty
              (Tconstr (ext.ext_type_path, ext.ext_type_params, ref Mnil))
          in
          let ty' = nondep_type_rec env mid ty in
          match (repr ty').desc with
          | Tconstr (p, tl, _) -> (p, tl)
          | _ -> raise Not_found
        else
          let type_params =
            List.map (nondep_type_rec env mid) ext.ext_type_params
          in
          (ext.ext_type_path, type_params)
      in
      let args =
        map_type_expr_cstr_args (nondep_type_rec env mid) ext.ext_args
      in
      let ret_type = Option.map (nondep_type_rec env mid) ext.ext_ret_type in
      {
        ext_type_path = type_path;
        ext_type_params = type_params;
        ext_args = args;
        ext_ret_type = ret_type;
        ext_private = ext.ext_private;
        ext_attributes = ext.ext_attributes;
        ext_loc = ext.ext_loc;
        ext_is_exception = ext.ext_is_exception;
        ext_identity = ext.ext_identity;
      })

let same_constr env t1 t2 =
  let t1 = expand_head env t1 in
  let t2 = expand_head env t2 in
  match (t1.desc, t2.desc) with
  | Tconstr (p1, _, _), Tconstr (p2, _, _) -> Path.same p1 p2
  | _ -> false

let () = Env.same_constr := same_constr

let maybe_pointer_type env typ =
  match (repr typ).desc with
  | Tconstr (p, _args, _abbrev) -> (
    try
      let type_decl = Env.find_type p env in
      not type_decl.type_immediate
    with Not_found ->
      true
      (* This can happen due to e.g. missing -I options,
         causing some .cmi files to be unavailable.
         Maybe we should emit a warning. *)
    )
  | Tvariant row ->
    let row = Btype.row_repr row in
    (* if all labels are devoid of arguments, not a pointer *)
    (not row.row_closed)
    || List.exists
         (function
           | _, (Rpresent (Some _) | Reither (false, _, _, _)) -> true
           | _ -> false)
         row.row_fields
  | _ -> true

let get_arity env typ =
  match (expand_head env typ).desc with
  | Tarrow (params, _) -> Some (List.length params)
  | _ -> None

module For_test = struct
  let previous_env_is_empty () = !(previous_env ()) == Env.empty
end
