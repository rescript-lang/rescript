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

(* Printing functions *)

open Misc
open Ctype
open Format
open Longident
open Path
open Asttypes
open Types
open Btype
open Outcometree

type printing_context = {inlined_types: type_inlined_type list}

(* Print a long identifier *)

let rec longident ppf = function
  | Lident s -> pp_print_string ppf s
  | Ldot (p, s) -> fprintf ppf "%a.%s" longident p s

(* Print an identifier *)

let unique_names_key = Request_local.new_key (fun () -> ref Ident.empty)
let unique_names () = Domain.DLS.get unique_names_key

let ident_name id =
  try Ident.find_same id !(unique_names ()) with Not_found -> Ident.name id

let add_unique id =
  try ignore (Ident.find_same id !(unique_names ()))
  with Not_found ->
    unique_names () :=
      Ident.add id (Ident.unique_toplevel_name id) !(unique_names ())

let ident ppf id = pp_print_string ppf (ident_name id)

(* Print a path *)

let ident_pervasives = Ident.create_persistent "Pervasives"
let ident_stdlib = Ident.create_persistent "Stdlib"
let printing_env_key = Request_local.new_key (fun () -> ref Env.empty)
let printing_env () = Domain.DLS.get printing_env_key
let non_shadowed_pervasive_or_stdlib = function
  | Pdot (Pident id, s, _pos) as path -> (
    (Ident.same id ident_pervasives || Ident.same id ident_stdlib)
    &&
      try Path.same path (Env.lookup_type (Lident s) !(printing_env ()))
      with Not_found -> true)
  | _ -> false

let rec tree_of_path = function
  | Pident id -> Oide_ident (ident_name id)
  | Pdot (_, s, _pos) as path when non_shadowed_pervasive_or_stdlib path ->
    Oide_ident s
  | Pdot (p, s, _pos) when String.starts_with (Path.name p) ~prefix:"Stdlib_" ->
    let path_name = Path.name p in
    let ident_without_stdlib_prefix =
      String.sub path_name 7 (String.length path_name - 7)
    in
    Oide_dot (Oide_ident ident_without_stdlib_prefix, s)
  | Pdot (p, s, _pos) -> Oide_dot (tree_of_path p, s)
  | Papply (p1, p2) -> Oide_apply (tree_of_path p1, tree_of_path p2)

let rec path ppf = function
  | Pident id -> ident ppf id
  | Pdot (_, s, _pos) as path when non_shadowed_pervasive_or_stdlib path ->
    pp_print_string ppf s
  | Pdot (p, s, _pos) ->
    path ppf p;
    pp_print_char ppf '.';
    pp_print_string ppf s
  | Papply (p1, p2) -> fprintf ppf "%a(%a)" path p1 path p2

let rec string_of_out_ident = function
  | Oide_ident s -> s
  | Oide_dot (id, s) -> String.concat "." [string_of_out_ident id; s]
  | Oide_apply (id1, id2) ->
    String.concat ""
      [string_of_out_ident id1; "("; string_of_out_ident id2; ")"]

let string_of_path p = string_of_out_ident (tree_of_path p)

(* Print a recursive annotation *)

let tree_of_rec = function
  | Trec_not -> Orec_not
  | Trec_first -> Orec_first
  | Trec_next -> Orec_next

let string_of_label = function
  | Nolabel -> ""
  | Labelled {txt} -> txt
  | Optional {txt} -> "?" ^ txt

(* Print a raw type expression, with sharing *)

let raw_list pr ppf = function
  | [] -> fprintf ppf "[]"
  | a :: l ->
    fprintf ppf "@[<1>[%a%t]@]" pr a (fun ppf ->
        List.iter (fun x -> fprintf ppf ";@,%a" pr x) l)

let rec safe_repr v = function
  | {desc = Tlink t} when not (List.memq t v) -> safe_repr (t :: v) t
  | t -> t

let rec list_of_memo = function
  | Mnil -> []
  | Mcons (_priv, p, _t1, _t2, rem) -> p :: list_of_memo rem
  | Mlink rem -> list_of_memo !rem

let print_name ppf = function
  | None -> fprintf ppf "None"
  | Some name -> fprintf ppf "\"%s\"" name

let visited_key = Request_local.new_key (fun () -> ref [])
let visited () = Domain.DLS.get visited_key
let rec raw_type ppf ty =
  let ty = safe_repr [] ty in
  if List.memq ty !(visited ()) then fprintf ppf "{id=%d}" ty.id
  else (
    visited () := ty :: !(visited ());
    fprintf ppf "@[<1>{id=%d;level=%d;desc=@,%a}@]" ty.id ty.level raw_type_desc
      ty.desc)

and raw_type_list tl = raw_list raw_type tl

and raw_type_desc ppf = function
  | Tvar name -> fprintf ppf "Tvar %a" print_name name
  | Tarrow (params, ret) ->
    fprintf ppf "@[<hov1>Tarrow(%a,@,%a)@]"
      (raw_list (fun ppf (arg : Types.arg) ->
           fprintf ppf "@[\"%s\":%a@]" (string_of_label arg.lbl) raw_type
             arg.typ))
      params raw_type ret
  | Ttuple tl -> fprintf ppf "@[<1>Ttuple@,%a@]" raw_type_list tl
  | Tconstr (p, tl, abbrev) ->
    fprintf ppf "@[<hov1>Tconstr(@,%a,@,%a,@,%a)@]" path p raw_type_list tl
      (raw_list path) (list_of_memo !abbrev)
  | Tobject t -> fprintf ppf "@[<hov1>Tobject@,%a@]" raw_type t
  | Tfield {name = f; mutability; typ = t1; rest = t2} ->
    fprintf ppf "@[<hov1>Tfield(@,%s,@,%s,@,%a,@;<0 -1>%a)@]" f
      (match Btype.mutability_repr mutability with
      | Mutable -> "mutable"
      | Immutable -> "immutable")
      raw_type t1 raw_type t2
  | Tnil -> fprintf ppf "Tnil"
  | Tlink t -> fprintf ppf "@[<1>Tlink@,%a@]" raw_type t
  | Tsubst t -> fprintf ppf "@[<1>Tsubst@,%a@]" raw_type t
  | Tunivar name -> fprintf ppf "Tunivar %a" print_name name
  | Tpoly (t, tl) ->
    fprintf ppf "@[<hov1>Tpoly(@,%a,@,%a)@]" raw_type t raw_type_list tl
  | Tvariant row ->
    fprintf ppf
      "@[<hov1>{@[%s@,%a;@]@ @[%s@,%a;@]@ %s%B;@ %s%B;@ @[<1>%s%t@]}@]"
      "row_fields="
      (raw_list (fun ppf (l, f) -> fprintf ppf "@[%s,@ %a@]" l raw_field f))
      row.row_fields "row_more=" raw_type row.row_more "row_closed="
      row.row_closed "row_fixed=" row.row_fixed "row_name="
      (fun ppf ->
        match row.row_name with
        | None -> fprintf ppf "None"
        | Some (p, tl) -> fprintf ppf "Some(@,%a,@,%a)" path p raw_type_list tl)
  | Tpackage (p, _, tl) ->
    fprintf ppf "@[<hov1>Tpackage(@,%a@,%a)@]" path p raw_type_list tl

and raw_field ppf = function
  | Rpresent None -> fprintf ppf "Rpresent None"
  | Rpresent (Some t) -> fprintf ppf "@[<1>Rpresent(Some@,%a)@]" raw_type t
  | Reither (c, tl, m, e) ->
    fprintf ppf "@[<hov1>Reither(%B,@,%a,@,%B,@,@[<1>ref%t@])@]" c raw_type_list
      tl m (fun ppf ->
        match !e with
        | None -> fprintf ppf " None"
        | Some f -> fprintf ppf "@,@[<1>(%a)@]" raw_field f)
  | Rabsent -> fprintf ppf "Rabsent"

let raw_type_expr ppf t =
  visited () := [];
  raw_type ppf t;
  visited () := []

(* Normalize paths *)

type param_subst = Id | Nth of int | Map of int list

let is_nth = function
  | Nth _ -> true
  | _ -> false

let compose l1 = function
  | Id -> Map l1
  | Map l2 -> Map (List.map (List.nth l1) l2)
  | Nth n -> Nth (List.nth l1 n)

let apply_subst s1 tyl =
  if tyl = [] then []
    (* cf. PR#7543: Typemod.type_package doesn't respect type constructor arity *)
  else
    match s1 with
    | Nth n1 -> [List.nth tyl n1]
    | Map l1 -> List.map (List.nth tyl) l1
    | Id -> tyl

type best_path = Paths of Path.t list | Best of Path.t

let printing_depth_key = Request_local.new_key (fun () -> ref 0)
let printing_depth () = Domain.DLS.get printing_depth_key
let printing_cont_key =
  Request_local.new_key (fun () -> ref ([] : Env.iter_cont list))
let printing_cont () = Domain.DLS.get printing_cont_key
let printing_old_key = Request_local.new_key (fun () -> ref Env.empty)
let printing_old () = Domain.DLS.get printing_old_key
let printing_pers_key = Request_local.new_key (fun () -> ref Concr.empty)
let printing_pers () = Domain.DLS.get printing_pers_key
module Path_map = Map.Make (Path)
let printing_map_key = Request_local.new_key (fun () -> ref Path_map.empty)
let printing_map () = Domain.DLS.get printing_map_key

let same_type t t' = repr t == repr t'

let rec index l x =
  match l with
  | [] -> raise Not_found
  | a :: l -> if x == a then 0 else 1 + index l x

let rec uniq = function
  | [] -> true
  | a :: l -> (not (List.memq a l)) && uniq l

let rec normalize_type_path ?(cache = false) env p =
  try
    let params, ty, _ = Env.find_type_expansion p env in
    let params = List.map repr params in
    match repr ty with
    | {desc = Tconstr (p1, tyl, _)} ->
      let tyl = List.map repr tyl in
      if List.length params = List.length tyl && List.for_all2 ( == ) params tyl
      then normalize_type_path ~cache env p1
      else if cache || List.length params <= List.length tyl || not (uniq tyl)
      then (p, Id)
      else
        let l1 = List.map (index params) tyl in
        let p2, s2 = normalize_type_path ~cache env p1 in
        (p2, compose l1 s2)
    | ty -> (p, Nth (index params ty))
  with Not_found -> (Env.normalize_path None env p, Id)

let penalty s =
  if s <> "" && s.[0] = '_' then 10
  else
    try
      for i = 0 to String.length s - 2 do
        if s.[i] = '_' && s.[i + 1] = '_' then raise Exit
      done;
      1
    with Exit -> 10

let rec path_size = function
  | Pident id -> (penalty (Ident.name id), -Ident.binding_time id)
  | Pdot (p, _, _) ->
    let l, b = path_size p in
    (1 + l, b)
  | Papply (p1, p2) ->
    let l, b = path_size p1 in
    (l + fst (path_size p2), b)

let same_printing_env env =
  let used_pers = Env.used_persistent () in
  Env.same_types !(printing_old ()) env
  && Concr.equal !(printing_pers ()) used_pers

let set_printing_env env =
  printing_env () := env;
  if
    !((Clflags.current ()).real_paths)
    || !(printing_env ()) == Env.empty
    || same_printing_env env
  then ()
  else (
    (* printf "Reset printing_map@."; *)
    printing_old () := env;
    printing_pers () := Env.used_persistent ();
    printing_map () := Path_map.empty;
    printing_depth () := 0;
    (* printf "Recompute printing_map.@."; *)
    let cont =
      Env.iter_types
        (fun p (p', _decl) ->
          let p1, s1 = normalize_type_path env p' ~cache:true in
          (* Format.eprintf "%a -> %a = %a@." path p path p' path p1 *)
          if s1 = Id then
            try
              let r = Path_map.find p1 !(printing_map ()) in
              match !r with
              | Paths l -> r := Paths (p :: l)
              | Best p' -> r := Paths [p; p']
              (* assert false *)
            with Not_found ->
              printing_map () :=
                Path_map.add p1 (ref (Paths [p])) !(printing_map ()))
        env
    in
    printing_cont () := [cont])

let wrap_printing_env env f =
  set_printing_env env;
  Misc.try_finally f (fun () -> set_printing_env Env.empty)

let wrap_printing_env env f = Env.without_cmis (wrap_printing_env env) f

let is_unambiguous path env =
  let l = Env.find_shadowed_types path env in
  List.exists (Path.same path) l
  ||
  (* concrete paths are ok *)
  match l with
  | [] -> true
  | p :: rem ->
    (* allow also coherent paths:  *)
    let normalize p = fst (normalize_type_path ~cache:true env p) in
    let p' = normalize p in
    List.for_all (fun p -> Path.same (normalize p) p') rem
    ||
    (* also allow repeatedly defining and opening (for toplevel) *)
    let id = lid_of_path p in
    List.for_all (fun p -> lid_of_path p = id) rem
    && Path.same p (Env.lookup_type id env)

let rec get_best_path r =
  match !r with
  | Best p' -> p'
  | Paths [] -> raise Not_found
  | Paths l ->
    r := Paths [];
    List.iter
      (fun p ->
        (* Format.eprintf "evaluating %a@." path p; *)
        match !r with
        | Best p' when path_size p >= path_size p' -> ()
        | _ -> if is_unambiguous p !(printing_env ()) then r := Best p)
        (* else Format.eprintf "%a ignored as ambiguous@." path p *)
      l;
    get_best_path r

let best_type_path p =
  if !((Clflags.current ()).real_paths) || !(printing_env ()) == Env.empty then
    (p, Id)
  else
    let p', s = normalize_type_path !(printing_env ()) p in
    let get_path () = get_best_path (Path_map.find p' !(printing_map ())) in
    while
      !(printing_cont ()) <> []
      &&
        try fst (path_size (get_path ())) > !(printing_depth ())
        with Not_found -> true
    do
      printing_cont () := List.map snd (Env.run_iter_cont !(printing_cont ()));
      incr (printing_depth ())
    done;
    let p'' = try get_path () with Not_found -> p' in
    (* Format.eprintf "%a = %a -> %a@." path p path p' path p''; *)
    (p'', s)

(* Print a type expression *)

let names_key =
  Request_local.new_key (fun () -> ref ([] : (type_expr * string) list))
let names () = Domain.DLS.get names_key
let name_counter_key = Request_local.new_key (fun () -> ref 0)
let name_counter () = Domain.DLS.get name_counter_key
let named_vars_key = Request_local.new_key (fun () -> ref ([] : string list))
let named_vars () = Domain.DLS.get named_vars_key

let weak_counter_key = Request_local.new_key (fun () -> ref 1)
let weak_counter () = Domain.DLS.get weak_counter_key
let weak_var_map_key = Request_local.new_key (fun () -> ref Type_map.empty)
let weak_var_map () = Domain.DLS.get weak_var_map_key
let named_weak_vars_key = Request_local.new_key (fun () -> ref String_set.empty)
let named_weak_vars () = Domain.DLS.get named_weak_vars_key

let reset_names () =
  names () := [];
  name_counter () := 0;
  named_vars () := []
let add_named_var ty =
  match ty.desc with
  | Tvar (Some name) | Tunivar (Some name) ->
    if List.mem name !(named_vars ()) then ()
    else named_vars () := name :: !(named_vars ())
  | _ -> ()

let name_is_already_used name =
  List.mem name !(named_vars ())
  || List.exists (fun (_, name') -> name = name') !(names ())
  || String_set.mem name !(named_weak_vars ())

let rec new_name () =
  let name =
    if !(name_counter ()) < 26 then
      String.make 1 (Char.chr (97 + !(name_counter ())))
    else
      String.make 1 (Char.chr (97 + (!(name_counter ()) mod 26)))
      ^ string_of_int (!(name_counter ()) / 26)
  in
  incr (name_counter ());
  if name_is_already_used name then new_name () else name

let rec new_weak_name ty () =
  let name = "weak" ^ string_of_int !(weak_counter ()) in
  incr (weak_counter ());
  if name_is_already_used name then new_weak_name ty ()
  else (
    named_weak_vars () := String_set.add name !(named_weak_vars ());
    weak_var_map () := Type_map.add ty name !(weak_var_map ());
    name)

let name_of_type name_generator t =
  (* We've already been through repr at this stage, so t is our representative
     of the union-find class. *)
  try List.assq t !(names ())
  with Not_found -> (
    try Type_map.find t !(weak_var_map ())
    with Not_found ->
      let name =
        match t.desc with
        | Tvar (Some name) | Tunivar (Some name) ->
          (* Some part of the type we've already printed has assigned another
           * unification variable to that name. We want to keep the name, so try
           * adding a number until we find a name that's not taken. *)
          let current_name = ref name in
          let i = ref 0 in
          while
            List.exists (fun (_, name') -> !current_name = name') !(names ())
          do
            current_name := name ^ string_of_int !i;
            i := !i + 1
          done;
          !current_name
        | _ ->
          (* No name available, create a new one *)
          name_generator ()
      in
      (* Exception for type declarations *)
      if name <> "_" then names () := (t, name) :: !(names ());
      name)

let check_name_of_type t = ignore (name_of_type new_name t)

let remove_names tyl =
  let tyl = List.map repr tyl in
  names () := List.filter (fun (ty, _) -> not (List.memq ty tyl)) !(names ())

let visited_objects_key =
  Request_local.new_key (fun () -> ref ([] : type_expr list))
let visited_objects () = Domain.DLS.get visited_objects_key
let aliased_key = Request_local.new_key (fun () -> ref ([] : type_expr list))
let aliased () = Domain.DLS.get aliased_key
let delayed_key = Request_local.new_key (fun () -> ref ([] : type_expr list))
let delayed () = Domain.DLS.get delayed_key

let add_delayed t =
  if not (List.memq t !(delayed ())) then delayed () := t :: !(delayed ())

let is_aliased ty = List.memq (proxy ty) !(aliased ())
let add_alias ty =
  let px = proxy ty in
  if not (is_aliased px) then (
    aliased () := px :: !(aliased ());
    add_named_var px)

let aliasable ty =
  match ty.desc with
  | Tvar _ | Tunivar _ | Tpoly _ -> false
  | Tconstr (p, _, _) -> not (is_nth (snd (best_type_path p)))
  | _ -> true

let namable_row row =
  row.row_name <> None
  && List.for_all
       (fun (_, f) ->
         match row_field_repr f with
         | Reither (c, l, _, _) ->
           row.row_closed && if c then l = [] else List.length l = 1
         | _ -> true)
       row.row_fields

let rec mark_loops_rec visited ty =
  let ty = repr ty in
  let px = proxy ty in
  if List.memq px visited && aliasable ty then add_alias px
  else
    let visited = px :: visited in
    match ty.desc with
    | Tvar _ -> add_named_var ty
    | Tarrow (params, ret) ->
      List.iter (fun (arg : Types.arg) -> mark_loops_rec visited arg.typ) params;
      mark_loops_rec visited ret
    | Ttuple tyl -> List.iter (mark_loops_rec visited) tyl
    | Tconstr (p, tyl, _) ->
      let _p', s = best_type_path p in
      List.iter (mark_loops_rec visited) (apply_subst s tyl)
    | Tpackage (_, _, tyl) -> List.iter (mark_loops_rec visited) tyl
    | Tvariant row -> (
      if List.memq px !(visited_objects ()) then add_alias px
      else
        let row = row_repr row in
        if not (static_row row) then
          visited_objects () := px :: !(visited_objects ());
        match row.row_name with
        | Some (_p, tyl) when namable_row row ->
          List.iter (mark_loops_rec visited) tyl
        | _ -> iter_row (mark_loops_rec visited) row)
    | Tobject fi ->
      if List.memq px !(visited_objects ()) then add_alias px
      else (
        if object_row_is_structurally_open ty then
          visited_objects () := px :: !(visited_objects ());
        let fields, _ = flatten_fields fi in
        List.iter (fun {Ctype.f_typ} -> mark_loops_rec visited f_typ) fields)
    | Tfield {typ = ty1; rest = ty2} ->
      mark_loops_rec visited ty1;
      mark_loops_rec visited ty2
    | Tnil -> ()
    | Tsubst ty -> mark_loops_rec visited ty
    | Tlink _ -> fatal_error "Printtyp.mark_loops_rec (2)"
    | Tpoly (ty, tyl) ->
      List.iter (fun t -> add_alias t) tyl;
      mark_loops_rec visited ty
    | Tunivar _ -> add_named_var ty

let mark_loops ty =
  normalize_type Env.empty ty;
  mark_loops_rec [] ty

let reset_loop_marks () =
  visited_objects () := [];
  aliased () := [];
  delayed () := []

let reset () =
  unique_names () := Ident.empty;
  reset_names ();
  reset_loop_marks ()

let reset_and_mark_loops ty =
  reset ();
  mark_loops ty

let reset_and_mark_loops_list tyl =
  reset ();
  List.iter mark_loops tyl

let filter_params tyl =
  let params =
    List.fold_left
      (fun tyl ty ->
        let ty = repr ty in
        if List.memq ty tyl then Btype.newgenty (Tsubst ty) :: tyl
        else ty :: tyl)
      [] tyl
  in
  List.rev params

let mark_loops_constructor_arguments = function
  | Cstr_tuple l -> List.iter mark_loops l
  | Cstr_record l -> List.iter (fun l -> mark_loops l.ld_type) l

let find_inlined_type name (printing_context : printing_context option) =
  match printing_context with
  | None -> None
  | Some {inlined_types} ->
    inlined_types
    |> List.find_opt (fun inlined_type ->
        match inlined_type with
        | Record {type_name} -> type_name = name)

(* Disabled in classic mode when printing an unification error *)

let rec tree_of_typexp ?(printing_context : printing_context option) sch ty =
  let ty = repr ty in
  let px = proxy ty in
  if List.mem_assq px !(names ()) && not (List.memq px !(delayed ())) then
    let mark = is_non_gen sch ty in
    let name = name_of_type (if mark then new_weak_name ty else new_name) px in
    Otyp_var (mark, name)
  else
    let pr_typ () =
      match ty.desc with
      | Tvar _ ->
        (*let lev =
          if is_non_gen sch ty then "/" ^ string_of_int ty.level else "" in*)
        let non_gen = is_non_gen sch ty in
        let name_gen = if non_gen then new_weak_name ty else new_name in
        Otyp_var (non_gen, name_of_type name_gen ty)
      | Tarrow (params, ret) ->
        let args =
          List.map
            (fun (arg : Types.arg) ->
              let t1 =
                if is_optional arg.lbl then
                  match (repr arg.typ).desc with
                  | Tconstr (path, [ty], _)
                    when Path.same path Predef.path_option ->
                    tree_of_typexp ?printing_context sch ty
                  | _ -> Otyp_stuff "<hidden>"
                else tree_of_typexp ?printing_context sch arg.typ
              in
              (Asttypes.to_noloc arg.lbl, t1))
            params
        in
        Otyp_arrow (args, tree_of_typexp ?printing_context sch ret)
      | Ttuple tyl -> Otyp_tuple (tree_of_typlist ?printing_context sch tyl)
      | Tconstr (p, _tyl, _abbrev)
        when printing_context
             |> find_inlined_type (Path.name p)
             |> Option.is_some -> (
        match
          find_inlined_type (Path.name p) printing_context |> Option.get
        with
        | Record {labels} ->
          (* Print inlined records as actual inlined record structures, not a reference to the inlined type only. *)
          Otyp_record (List.map (tree_of_label ?printing_context) labels))
      | Tconstr (p, tyl, _abbrev) ->
        let p', s = best_type_path p in
        let tyl' = apply_subst s tyl in
        if is_nth s && not (tyl' = []) then
          tree_of_typexp ?printing_context sch (List.hd tyl')
        else
          Otyp_constr
            (tree_of_path p', tree_of_typlist ?printing_context sch tyl')
      | Tvariant row -> (
        let row = row_repr row in
        let fields =
          if row.row_closed then
            List.filter
              (fun (_, f) -> row_field_repr f <> Rabsent)
              row.row_fields
          else row.row_fields
        in
        let present =
          List.filter
            (fun (_, f) ->
              match row_field_repr f with
              | Rpresent _ -> true
              | _ -> false)
            fields
        in
        let all_present = List.length present = List.length fields in
        match row.row_name with
        | Some (p, tyl) when namable_row row ->
          let p', s = best_type_path p in
          let id = tree_of_path p' in
          let args =
            tree_of_typlist ?printing_context sch (apply_subst s tyl)
          in
          let out_variant =
            if is_nth s then List.hd args else Otyp_constr (id, args)
          in
          if row.row_closed && all_present then out_variant
          else
            let non_gen = is_non_gen sch px in
            let tags =
              if all_present then None else Some (List.map fst present)
            in
            Otyp_variant (non_gen, Ovar_typ out_variant, row.row_closed, tags)
        | _ ->
          let non_gen =
            (not (row.row_closed && all_present)) && is_non_gen sch px
          in
          let fields =
            List.map (tree_of_row_field ?printing_context sch) fields
          in
          let tags =
            if all_present then None else Some (List.map fst present)
          in
          Otyp_variant (non_gen, Ovar_fields fields, row.row_closed, tags))
      | Tobject fi -> tree_of_typobject ?printing_context sch fi
      | Tnil | Tfield _ -> tree_of_typobject ?printing_context sch ty
      | Tsubst ty -> tree_of_typexp ?printing_context sch ty
      | Tlink _ -> fatal_error "Printtyp.tree_of_typexp"
      | Tpoly (ty, []) -> tree_of_typexp ?printing_context sch ty
      | Tpoly (ty, tyl) ->
        (*let print_names () =
          List.iter (fun (_, name) -> prerr_string (name ^ " ")) !(names ());
          prerr_string "; " in *)
        let tyl = List.map repr tyl in
        if tyl = [] then tree_of_typexp ?printing_context sch ty
        else
          let old_delayed = !(delayed ()) in
          (* Make the names delayed, so that the real type is
             printed once when used as proxy *)
          List.iter add_delayed tyl;
          let tl = List.map (name_of_type new_name) tyl in
          let tr = Otyp_poly (tl, tree_of_typexp ?printing_context sch ty) in
          (* Forget names when we leave scope *)
          remove_names tyl;
          delayed () := old_delayed;
          tr
      | Tunivar _ -> Otyp_var (false, name_of_type new_name ty)
      | Tpackage (p, n, tyl) ->
        let n =
          List.map (fun li -> String.concat "." (Longident.flatten li)) n
        in
        Otyp_module (Path.name p, n, tree_of_typlist ?printing_context sch tyl)
    in
    if List.memq px !(delayed ()) then
      delayed () := List.filter (( != ) px) !(delayed ());
    if is_aliased px && aliasable ty then (
      check_name_of_type px;
      Otyp_alias (pr_typ (), name_of_type new_name px))
    else pr_typ ()

and tree_of_row_field ?printing_context sch (l, f) =
  match row_field_repr f with
  | Rpresent None | Reither (true, [], _, _) -> (l, false, [])
  | Rpresent (Some ty) -> (l, false, [tree_of_typexp ?printing_context sch ty])
  | Reither (c, tyl, _, _) ->
    if c (* contradiction: constant constructor with an argument *) then
      (l, true, tree_of_typlist ?printing_context sch tyl)
    else (l, false, tree_of_typlist ?printing_context sch tyl)
  | Rabsent -> (l, false, [] (* actually, an error *))

and tree_of_typlist ?printing_context sch tyl =
  List.map ((tree_of_typexp ?printing_context) sch) tyl

and tree_of_typobject ?printing_context sch fi =
  let fields, rest = flatten_fields fi in
  let present_fields =
    List.map
      (fun {f_name; f_mut; f_typ} ->
        (f_name, Btype.mutability_repr f_mut = Asttypes.Mutable, f_typ))
      fields
  in
  let sorted_fields =
    List.sort (fun (n, _, _) (n', _, _) -> String.compare n n') present_fields
  in
  let fields, rest =
    tree_of_typfields ?printing_context sch rest sorted_fields
  in
  Otyp_object (fields, rest)

and is_non_gen sch ty = sch && is_Tvar ty && ty.level <> generic_level

and tree_of_typfields ?printing_context sch rest = function
  | [] ->
    let rest =
      match rest.desc with
      | Tvar _ | Tunivar _ -> Some (is_non_gen sch rest)
      | Tconstr _ -> Some false
      | Tnil -> None
      | _ -> fatal_error "typfields (1)"
    in
    ([], rest)
  | (s, mut, t) :: l ->
    let field = (s, mut, tree_of_typexp ?printing_context sch t) in
    let fields, rest = tree_of_typfields ?printing_context sch rest l in
    (field :: fields, rest)

and tree_of_type_decl id decl =
  reset ();

  let inlined_types = decl.type_inlined_types in
  let printing_context = {inlined_types} in
  let params = filter_params decl.type_params in

  (match decl.type_manifest with
  | Some ty ->
    let vars = free_variables ty in
    List.iter
      (function
        | {desc = Tvar (Some "_")} as ty ->
          if List.memq ty vars then ty.desc <- Tvar None
        | _ -> ())
      params
  | None -> ());

  List.iter add_alias params;
  List.iter mark_loops params;
  List.iter check_name_of_type (List.map proxy params);
  let ty_manifest =
    match decl.type_manifest with
    | None -> None
    | Some ty ->
      let ty =
        (* Special hack to hide variant name *)
        match repr ty with
        | {desc = Tvariant row} -> (
          let row = row_repr row in
          match row.row_name with
          | Some (Pident id', _) when Ident.same id id' ->
            newgenty (Tvariant {row with row_name = None})
          | _ -> ty)
        | _ -> ty
      in
      mark_loops ty;
      Some ty
  in
  (match decl.type_kind with
  | Type_abstract -> ()
  | Type_variant (cstrs, _) ->
    List.iter
      (fun c ->
        mark_loops_constructor_arguments c.cd_args;
        Option.iter mark_loops c.cd_res)
      cstrs
  | Type_record (l, _rep) -> List.iter (fun l -> mark_loops l.ld_type) l
  | Type_open -> ());

  let type_param = function
    | Otyp_var (_, id) -> id
    | _ -> "?"
  in
  let type_defined decl =
    let abstr =
      match decl.type_kind with
      | Type_abstract ->
        decl.type_manifest = None || decl.type_private = Private
      | Type_record _ -> decl.type_private = Private
      | Type_variant (tll, _) ->
        decl.type_private = Private
        || List.exists (fun cd -> cd.cd_res <> None) tll
      | Type_open -> decl.type_manifest = None
    in
    let vari =
      List.map2
        (fun ty v ->
          if abstr || not (is_Tvar (repr ty)) then Variance.get_upper v
          else (true, true))
        decl.type_params decl.type_variance
    in
    ( Ident.name id,
      List.map2
        (fun ty cocn ->
          (type_param (tree_of_typexp ~printing_context false ty), cocn))
        params vari )
  in
  let tree_of_manifest ty1 =
    match ty_manifest with
    | None -> ty1
    | Some ty -> Otyp_manifest (tree_of_typexp ~printing_context false ty, ty1)
  in
  let name, args = type_defined decl in
  let constraints = tree_of_constraints ~printing_context params in
  let ty, priv, unboxed =
    match decl.type_kind with
    | Type_abstract -> (
      match ty_manifest with
      | None -> (Otyp_abstract, Public, decl.type_representation = Unboxed)
      | Some ty ->
        ( tree_of_typexp ~printing_context false ty,
          decl.type_private,
          decl.type_representation = Unboxed ))
    | Type_variant (cstrs, layout_ref) ->
      let layout = Variant_runtime.get_layout layout_ref in
      let {Variant_runtime.unboxed} =
        Variant_coercion.runtime_configuration
          ~type_representation:decl.type_representation ~layout
      in
      ( tree_of_manifest
          (Otyp_sum
             (List.mapi
                (fun position constructor ->
                  tree_of_constructor ~printing_context ~layout ~position
                    constructor)
                cstrs)),
        decl.type_private,
        unboxed )
    | Type_record (lbls, _rep) ->
      ( tree_of_manifest
          (Otyp_record (List.map (tree_of_label ~printing_context) lbls)),
        decl.type_private,
        decl.type_representation = Unboxed )
    | Type_open ->
      ( tree_of_manifest Otyp_open,
        decl.type_private,
        decl.type_representation = Unboxed )
  in
  let attributes =
    let flag set attribute = if set then [attribute] else [] in
    (* A malformed annotation was reported when the declaration was typed *)
    let stated process =
      try process decl.type_attributes with Runtime_attributes.Error _ -> None
    in
    List.concat
      [
        flag (Builtin_attributes.immediate decl.type_attributes) "@immediate";
        flag unboxed "@unboxed";
        (match stated Runtime_attributes.process_tag_name with
        | Some name ->
          [Printf.sprintf "@tag(\"%s\")" (String_literal.encode_js_string name)]
        | None -> []);
        (match
           stated (Runtime_attributes.process_runtime_annotation ?loc:None)
         with
        | Some annotation ->
          [Runtime_attributes.runtime_annotation_to_string annotation]
        | None -> []);
      ]
  in
  {
    otype_name = name;
    otype_params = args;
    otype_type = ty;
    otype_private = priv;
    otype_attributes = attributes;
    otype_cstrs = constraints;
  }

and tree_of_constructor_arguments ?printing_context = function
  | Cstr_tuple l -> tree_of_typlist ?printing_context false l
  | Cstr_record l -> [Otyp_record (List.map tree_of_label l)]

and tree_of_constructor ~printing_context ~layout ~position cd =
  let name = Ident.name cd.cd_id in
  (* The [@as] of a nullary case or of a tagged case with a payload sets its
     runtime tag; an untagged case is its payload *)
  let tagged =
    Runtime_attributes.is_nullary_variant cd.cd_args
    ||
    match Variant_runtime.constructor_at layout position with
    | Block (Tagged _) -> true
    | Block (Untagged _) | Constant _ -> false
  in
  let repr =
    if not tagged then None
    else
      let as_annotation = function
        | Variant_runtime.Null -> "@as(null)"
        | Undefined -> "@as(undefined)"
        | String s ->
          Printf.sprintf "@as(\"%s\")" (String_literal.encode_js_string s)
        | Int i -> Printf.sprintf "@as(%d)" i
        | Float f -> Printf.sprintf "@as(%s)" f
        | Bool b -> Printf.sprintf "@as(%b)" b
        | BigInt s -> Printf.sprintf "@as(%sn)" s
      in
      Option.map as_annotation cd.cd_runtime_tag
  in
  let arg () = tree_of_constructor_arguments ~printing_context cd.cd_args in
  match cd.cd_res with
  | None -> (name, arg (), None, repr)
  | Some res ->
    let nm = !(names ()) in
    names () := [];
    let ret = tree_of_typexp ~printing_context false res in
    let args = arg () in
    names () := nm;
    (name, args, Some ret, repr)

and tree_of_label ?printing_context l =
  let opt = l.ld_optional in
  let typ =
    match l.ld_type.desc with
    | Tconstr (p, [t1], _) when opt && Path.same p Predef.path_option -> t1
    | _ -> l.ld_type
  in
  ( Ident.name l.ld_id,
    l.ld_runtime_name,
    l.ld_mutable = Mutable,
    opt,
    tree_of_typexp ?printing_context false typ )

and tree_of_constraints ~printing_context params =
  List.fold_right
    (fun ty list ->
      let ty' = unalias ty in
      if proxy ty != proxy ty' then
        let tr = tree_of_typexp ~printing_context true ty in
        (tr, tree_of_typexp ~printing_context true ty') :: list
      else list)
    params []

let typexp sch ppf ty =
  Res_outcome_printer.print_out_type ppf (tree_of_typexp sch ty)

let type_expr ppf ty = typexp false ppf ty

and type_scheme ppf ty =
  reset_and_mark_loops ty;
  typexp true ppf ty

(* Maxence *)
let tree_of_type_scheme ty =
  reset_and_mark_loops ty;
  tree_of_typexp true ty

(* Print one type declaration *)

let tree_of_type_declaration id decl rs =
  Osig_type (tree_of_type_decl id decl, tree_of_rec rs)

let type_declaration id ppf decl =
  Res_outcome_printer.print_out_sig_item ppf
    (tree_of_type_declaration id decl Trec_not)

let constructor_arguments ppf a =
  let tys = tree_of_constructor_arguments a in
  Res_outcome_printer.print_out_type ppf (Otyp_tuple tys)

(* Print an extension declaration *)

let tree_of_extension_constructor id ext es =
  reset ();
  let ty_name = Path.name ext.ext_type_path in
  let ty_params = filter_params ext.ext_type_params in
  List.iter add_alias ty_params;
  List.iter mark_loops ty_params;
  List.iter check_name_of_type (List.map proxy ty_params);
  mark_loops_constructor_arguments ext.ext_args;
  Option.iter mark_loops ext.ext_ret_type;
  let type_param = function
    | Otyp_var (_, id) -> id
    | _ -> "?"
  in
  let ty_params =
    List.map (fun ty -> type_param (tree_of_typexp false ty)) ty_params
  in
  let name = Ident.name id in
  let args, ret =
    match ext.ext_ret_type with
    | None -> (tree_of_constructor_arguments ext.ext_args, None)
    | Some res ->
      let nm = !(names ()) in
      names () := [];
      let ret = tree_of_typexp false res in
      let args = tree_of_constructor_arguments ext.ext_args in
      names () := nm;
      (args, Some ret)
  in
  let ext =
    {
      oext_name = name;
      oext_type_name = ty_name;
      oext_type_params = ty_params;
      oext_args = args;
      oext_ret_type = ret;
      oext_repr = None;
      oext_private = ext.ext_private;
    }
  in
  let es =
    match es with
    | Text_first -> Oext_first
    | Text_next -> Oext_next
    | Text_exception -> Oext_exception
  in
  Osig_typext (ext, es)

let extension_constructor id ppf ext =
  Res_outcome_printer.print_out_sig_item ppf
    (tree_of_extension_constructor id ext Text_first)

(* Print a value declaration *)

let tree_of_value_description id decl =
  let id = Ident.name id in
  let ty = tree_of_type_scheme decl.val_type in
  let oval_prim =
    match decl.val_kind with
    | Val_prim p -> Some p
    | Val_reg -> None
  in
  Osig_value {oval_name = id; oval_type = ty; oval_prim; oval_attributes = []}

let value_description id ppf decl =
  Res_outcome_printer.print_out_sig_item ppf (tree_of_value_description id decl)

(* Print a module type *)

let wrap_env fenv ftree arg =
  let env = !(printing_env ()) in
  set_printing_env (fenv env);
  let tree = ftree arg in
  set_printing_env env;
  tree

let filter_rem_sig _item rem = ([], rem)

let dummy =
  {
    type_params = [];
    type_arity = 0;
    type_kind = Type_abstract;
    type_private = Public;
    type_manifest = None;
    type_variance = [];
    type_newtype_level = None;
    type_loc = Location.none;
    type_attributes = [];
    type_immediate = false;
    type_representation = Boxed;
    type_shape = Unstated;
    type_inlined_types = [];
  }

let hide_rec_items = function
  | Sig_type (id, _decl, rs) :: rem
    when rs = Trec_first && not !((Clflags.current ()).real_paths) ->
    let rec get_ids = function
      | Sig_type (id, _, Trec_next) :: rem -> id :: get_ids rem
      | _ -> []
    in
    let ids = id :: get_ids rem in
    set_printing_env
      (List.fold_right
         (fun id -> Env.add_type ~check:false (Ident.rename id) dummy)
         ids
         !(printing_env ()))
  | _ -> ()

let rec tree_of_modtype ?(ellipsis = false) = function
  | Mty_ident p -> Omty_ident (tree_of_path p)
  | Mty_signature sg ->
    Omty_signature (if ellipsis then [Osig_ellipsis] else tree_of_signature sg)
  | Mty_functor (param, ty_arg, ty_res) ->
    let res =
      match ty_arg with
      | None -> tree_of_modtype ~ellipsis ty_res
      | Some mty ->
        wrap_env
          (Env.add_module ~arg:true param mty)
          (tree_of_modtype ~ellipsis)
          ty_res
    in
    Omty_functor
      ( Ident.name param,
        Option.map (tree_of_modtype ~ellipsis:false) ty_arg,
        res )
  | Mty_alias (_, p) -> Omty_alias (tree_of_path p)

and tree_of_signature sg =
  wrap_env (fun env -> env) (tree_of_signature_rec !(printing_env ()) false) sg

and tree_of_signature_rec env' in_type_group = function
  | [] -> []
  | item :: rem as items ->
    let in_type_group =
      match (in_type_group, item) with
      | true, Sig_type (_, _, Trec_next) -> true
      | _, Sig_type (_, _, (Trec_not | Trec_first)) ->
        set_printing_env env';
        true
      | _ ->
        set_printing_env env';
        false
    in
    let sg, rem = filter_rem_sig item rem in
    hide_rec_items items;
    let trees = trees_of_sigitem item in
    let env' = Env.add_signature (item :: sg) env' in
    trees @ tree_of_signature_rec env' in_type_group rem

and trees_of_sigitem = function
  | Sig_value (id, decl) -> [tree_of_value_description id decl]
  | Sig_type (id, _, _) when is_row_name (Ident.name id) -> []
  | Sig_type (id, decl, rs) -> [tree_of_type_declaration id decl rs]
  | Sig_typext (id, ext, es) -> [tree_of_extension_constructor id ext es]
  | Sig_module (id, md, rs) ->
    let ellipsis =
      List.exists
        (function
          | {txt = "..."}, Parsetree.PStr [] -> true
          | _ -> false)
        md.md_attributes
    in
    [tree_of_module id md.md_type rs ~ellipsis]
  | Sig_modtype (id, decl) -> [tree_of_modtype_declaration id decl]

and tree_of_modtype_declaration id decl =
  let mty =
    match decl.mtd_type with
    | None -> Omty_abstract
    | Some mty -> tree_of_modtype mty
  in
  Osig_modtype (Ident.name id, mty)

and tree_of_module id ~ellipsis mty rs =
  Osig_module (Ident.name id, tree_of_modtype ~ellipsis mty, tree_of_rec rs)

let modtype ppf mty =
  Res_outcome_printer.print_out_module_type ppf (tree_of_modtype mty)
let modtype_declaration id ppf decl =
  Res_outcome_printer.print_out_sig_item ppf
    (tree_of_modtype_declaration id decl)

(* Print a signature body (used by -i when compiling a .ml) *)

let print_signature ppf tree =
  fprintf ppf "@[<v>%a@]" Res_outcome_printer.print_out_signature tree

let signature ppf sg = fprintf ppf "%a" print_signature (tree_of_signature sg)

(* Print an unification error *)

let same_path t t' =
  let t = repr t and t' = repr t' in
  t == t'
  ||
  match (t.desc, t'.desc) with
  | Tconstr (p, tl, _), Tconstr (p', tl', _) -> (
    let p1, s1 = best_type_path p and p2, s2 = best_type_path p' in
    match (s1, s2) with
    | Nth n1, Nth n2 when n1 = n2 -> true
    | (Id | Map _), (Id | Map _)
      when let env = !(printing_env ()) in
           (* A module alias names the same type as its target. *)
           Path.same
             (Env.normalize_path None env p1)
             (Env.normalize_path None env p2) ->
      let tl = apply_subst s1 tl and tl' = apply_subst s2 tl' in
      List.length tl = List.length tl' && List.for_all2 same_type tl tl'
    | _ -> false)
  | _ -> false

let type_expansion t ppf t' =
  if same_path t t' then (
    add_delayed (proxy t);
    type_expr ppf t)
  else
    let t' = if proxy t == proxy t' then unalias t' else t' in
    fprintf ppf "@[<2>%a@ =@ %a@]" type_expr t type_expr t'

let type_path_expansion tp ppf tp' =
  if Path.same tp tp' then path ppf tp
  else fprintf ppf "@[<2>%a@ =@ %a@]" path tp path tp'

let rec trace fst txt ppf = function
  | (t1, t1') :: (t2, t2') :: rem ->
    if not fst then fprintf ppf "@,";
    fprintf ppf "@[Type@;<1 2>%a@ %s@;<1 2>%a@] %a" (type_expansion t1) t1' txt
      (type_expansion t2) t2' (trace false txt) rem
  | _ -> ()

let rec filter_trace keep_last = function
  | [(_, t1'); (_, t2')] when is_Tvar t1' || is_Tvar t2' -> []
  | (t1, t1') :: (t2, t2') :: rem ->
    let rem' = filter_trace keep_last rem in
    if
      is_constr_row ~allow_ident:true t1'
      || is_constr_row ~allow_ident:true t2'
      || (same_path t1 t1' && same_path t2 t2' && not (keep_last && rem' = []))
    then rem'
    else (t1, t1') :: (t2, t2') :: rem'
  | _ -> []

let rec type_path_list ppf = function
  | [(tp, tp')] -> type_path_expansion tp ppf tp'
  | (tp, tp') :: rem ->
    fprintf ppf "%a@;<2 0>%a" (type_path_expansion tp) tp' type_path_list rem
  | [] -> ()

(* Hide variant name and var, to force printing the expanded type *)
let hide_variant_name t =
  match repr t with
  | {desc = Tvariant row} as t when (row_repr row).row_name <> None ->
    newty2 t.level
      (Tvariant
         {
           (row_repr row) with
           row_name = None;
           row_more = newvar2 (row_more row).level;
         })
  | _ -> t

let prepare_expansion (t, t') =
  let t' = hide_variant_name t' in
  mark_loops t;
  if not (same_path t t') then mark_loops t';
  (t, t')

let may_prepare_expansion compact (t, t') =
  match (repr t').desc with
  | (Tvariant _ | Tobject _) when compact ->
    mark_loops t;
    (t, t)
  | _ -> prepare_expansion (t, t')

let print_tags ppf fields =
  match fields with
  | [] -> ()
  | (t, _) :: fields ->
    fprintf ppf "%s" (Res_printer.polyvar_ident_to_string t);
    List.iter
      (fun (t, _) ->
        fprintf ppf ",@ %s" (Res_printer.polyvar_ident_to_string t))
      fields

let has_explanation t3 t4 =
  match (t3.desc, t4.desc) with
  | Tfield _, (Tnil | Tconstr _)
  | (Tnil | Tconstr _), Tfield _
  | Tnil, Tconstr _
  | Tconstr _, Tnil
  | _, Tvar _
  | Tvar _, _
  | Tvariant _, Tvariant _ ->
    true
  | ( Tfield {name = l; rest = {desc = Tnil}},
      Tfield {name = l'; rest = {desc = Tnil}} ) ->
    l = l'
  | _ -> false

let rec mismatch = function
  | (_, t) :: (_, t') :: rem -> (
    match mismatch rem with
    | Some _ as m -> m
    | None -> if has_explanation t t' then Some (t, t') else None)
  | [] -> None
  | _ -> assert false

let escape_explanation ppf p =
  match p with
  | Pident id -> (
    match Ctype.existential_constructor id with
    | Some constructor ->
      fprintf ppf
        "@,\
         @[%s is an existential type bound by the constructor %s.@ It is only \
         known in the scope of the pattern that matches %s.@]"
        (Ident.name id) constructor constructor
    | None ->
      fprintf ppf "@,@[The type constructor@;<1 2>%a@ would escape its scope@]"
        path p)
  | _ ->
    fprintf ppf "@,@[The type constructor@;<1 2>%a@ would escape its scope@]"
      path p

let explanation unif t3 t4 ppf =
  match (t3.desc, t4.desc) with
  | Ttuple [], Tvar _ | Tvar _, Ttuple [] ->
    fprintf ppf "@,Self type cannot escape its class"
  | Tconstr (p, _, _), Tvar _ when unif && t4.level < Path.binding_time p ->
    escape_explanation ppf p
  | Tvar _, Tconstr (p, _, _) when unif && t3.level < Path.binding_time p ->
    escape_explanation ppf p
  | Tvar _, Tunivar _ | Tunivar _, Tvar _ ->
    fprintf ppf "@,The universal variable %a would escape its scope" type_expr
      (if is_Tunivar t3 then t3 else t4)
  | Tvar _, _ | _, Tvar _ ->
    let t, t' = if is_Tvar t3 then (t3, t4) else (t4, t3) in
    if occur_in Env.empty t t' then
      fprintf ppf "@,@[<hov>The type variable %a occurs inside@ %a@]" type_expr
        t type_expr t'
    else
      fprintf ppf "@,@[<hov>This instance of %a is ambiguous:@ %s@]" type_expr
        t' "it would escape the scope of its equation"
  | ( Tfield {name = l; typ = f1; rest = {desc = Tnil}},
      Tfield {name = l'; typ = f2; rest = {desc = Tnil}} )
    when l = l' ->
    fprintf ppf
      "@,\
       @,\
       Types for field @{<info>\"%s\"@} are incompatible:@,\
       Field @{<info>\"%s\"@} in the passed object has type @{<error>%a@}, but \
       is expected to have type @{<info>%a@}."
      (String_literal.encode_js_string l)
      (String_literal.encode_js_string l)
      type_expr f1 type_expr f2
  | (Tnil | Tconstr _), Tfield {name = l; typ = f1} ->
    fprintf ppf
      "@,\
       @,\
       @[The first object is expected to have a field @{<info>\"%s\"@} of type \
       @{<info>%a@}, but it does not.@]"
      (String_literal.encode_js_string l)
      type_expr f1
  | Tfield {name = l; typ = f1}, (Tnil | Tconstr _) ->
    fprintf ppf
      "@,\
       @,\
       @[The second object is expected to have a field @{<info>\"%s\"@} of \
       type @{<info>%a@}, but it does not.@]"
      (String_literal.encode_js_string l)
      type_expr f1
  | Tnil, Tconstr _ | Tconstr _, Tnil ->
    fprintf ppf
      "@,@[The %s object type has an abstract row, it cannot be closed@]"
      (if t4.desc = Tnil then "first" else "second")
  | Tvariant row1, Tvariant row2 -> (
    let row1 = row_repr row1 and row2 = row_repr row2 in
    match
      (row1.row_fields, row1.row_closed, row2.row_fields, row2.row_closed)
    with
    | [], true, [], true ->
      fprintf ppf
        "@,\
         @,\
         These polymorphic variants are incompatible - they share no common \
         constructors."
    | [], true, (_ :: _ as fields), _ ->
      (* TODO(ai) Future opportunity to provide a way for an LLM to lookup the 
      full polyvariant type definitions if wanted.*)
      let constructors_txt =
        if List.length fields = 1 then "constructor" else "constructors"
      in
      fprintf ppf
        "@,\
         @,\
         The first polymorphic variant is @{<info>closed@} and doesn't include \
         the %s: @{<error>%a@}.@,\
         @,\
         Possible solutions:\n\
        \  - Either make the first variant @{<info>open@} so it can accept \
         additional constructors. To do this, make sure the type starts with \
         @{<info>[>@} instead of @{<info>[@}\n\
        \  - Or add the missing %s to it."
        constructors_txt print_tags fields constructors_txt
    | (_ :: _ as fields), _, [], true ->
      let constructors_txt =
        if List.length fields = 1 then "constructor" else "constructors"
      in
      fprintf ppf
        "@,\
         @,\
         The second polymorphic variant is @{<info>closed@} and doesn't \
         include the %s: @{<error>%a@}.@,\
         @,\
         Possible solutions:\n\
        \  - Either make the second variant @{<info>open@} so it can accept \
         additional constructors. To do this, make sure the type starts with \
         @{<info>[>@} instead of @{<info>[@}\n\
        \  - Or add the missing %s to it."
        constructors_txt print_tags fields constructors_txt
    | [(l1, _)], true, [(l2, _)], true when l1 = l2 ->
      fprintf ppf
        "@,\
         @,\
         Both polymorphic variants have the constructor @{<info>%s@}, but \
         their payload types are incompatible.@,\
         Make sure the payload types for @{<info>%s@} match exactly in both \
         polymorphic variants."
        (Res_printer.polyvar_ident_to_string l1)
        (Res_printer.polyvar_ident_to_string l1)
    | _ -> ())
  | _ -> ()

let warn_on_missing_def env ppf t =
  match t.desc with
  | Tconstr (p, _, _) -> (
    try ignore (Env.find_type p env : Types.type_declaration)
    with Not_found ->
      fprintf ppf
        "@,\
         @[%a is abstract because no corresponding cmi file was found in \
         path.@]"
        path p)
  | _ -> ()

let explanation unif mis ppf =
  match mis with
  | None -> ()
  | Some (t3, t4) -> explanation unif t3 t4 ppf

let ident_same_name id1 id2 =
  if Ident.equal id1 id2 && not (Ident.same id1 id2) then (
    add_unique id1;
    add_unique id2)

let rec path_same_name p1 p2 =
  match (p1, p2) with
  | Pident id1, Pident id2 -> ident_same_name id1 id2
  | Pdot (p1, s1, _), Pdot (p2, s2, _) when s1 = s2 -> path_same_name p1 p2
  | Papply (p1, p1'), Papply (p2, p2') ->
    path_same_name p1 p2;
    path_same_name p1' p2'
  | _ -> ()

let type_same_name t1 t2 =
  match ((repr t1).desc, (repr t2).desc) with
  | Tconstr (p1, _, _), Tconstr (p2, _, _) ->
    path_same_name (fst (best_type_path p1)) (fst (best_type_path p2))
  | _ -> ()

let rec trace_same_names = function
  | (t1, t1') :: (t2, t2') :: rem ->
    type_same_name t1 t2;
    type_same_name t1' t2';
    trace_same_names rem
  | _ -> ()

let unification_error env unif tr txt1 ppf txt2 =
  reset ();
  trace_same_names tr;
  let tr = List.map (fun (t, t') -> (t, hide_variant_name t')) tr in
  let mis = mismatch tr in
  match tr with
  | [] | _ :: [] -> assert false
  | t1 :: t2 :: tr -> (
    try
      let tr = filter_trace (mis = None) tr in
      let t1, t1' = may_prepare_expansion (tr = []) t1
      and t2, t2' = may_prepare_expansion (tr = []) t2 in
      let tr = List.map prepare_expansion tr in
      fprintf ppf "@[<v>@[%t@;<1 2>%a@ %t@;<1 2>%a@]%a%t@]" txt1
        (type_expansion t1) t1' txt2 (type_expansion t2) t2'
        (trace false "is not compatible with type")
        tr (explanation unif mis);
      if env <> Env.empty then (
        warn_on_missing_def env ppf t1;
        warn_on_missing_def env ppf t2)
    with exn -> raise exn)

let report_unification_error ppf env tr txt1 txt2 =
  wrap_printing_env env (fun () -> unification_error env true tr txt1 ppf txt2)

let super_type_expansion ~tag t ppf t' =
  let tag = Format.String_tag tag in
  if same_path t t' then (
    Format.pp_open_stag ppf tag;
    type_expr ppf t;
    Format.pp_close_stag ppf ())
  else
    let t' = if proxy t == proxy t' then unalias t' else t' in
    fprintf ppf "@[<2>";
    Format.pp_open_stag ppf tag;
    fprintf ppf "%a" type_expr t;
    Format.pp_close_stag ppf ();
    fprintf ppf "@ @{<dim>(defined as@}@ ";
    Format.pp_open_stag ppf tag;
    fprintf ppf "%a" type_expr t';
    Format.pp_close_stag ppf ();
    fprintf ppf "@{<dim>)@}";
    fprintf ppf "@]"

let super_trace ppf =
  let rec super_trace first_report ppf = function
    | (t1, t1') :: (t2, t2') :: rem ->
      fprintf ppf "@,@,@[<v 2>";
      if first_report then fprintf ppf "The incompatible parts:@,"
      else fprintf ppf "Further expanded:@,";
      fprintf ppf "@[<hov>%a@ vs@ %a@]%a"
        (super_type_expansion ~tag:"error" t1)
        t1'
        (super_type_expansion ~tag:"info" t2)
        t2' (super_trace false) rem;
      fprintf ppf "@]"
    | _ -> ()
  in
  super_trace true ppf

let super_unification_error ?print_extra_info unif tr txt1 ppf txt2 =
  reset ();
  trace_same_names tr;
  let tr = List.map (fun (t, t') -> (t, hide_variant_name t')) tr in
  let mis = mismatch tr in
  match tr with
  | [] | _ :: [] -> assert false
  | t1 :: t2 :: tr -> (
    try
      let tr = filter_trace (mis = None) tr in
      let t1, t1' = may_prepare_expansion (tr = []) t1
      and t2, t2' = may_prepare_expansion (tr = []) t2 in
      let tr = List.map prepare_expansion tr in
      fprintf ppf "@[<v 0>@[<hov 2>%t@ %a@]@,@[<hov 2>%t@ %a@]%a%t%t@]" txt1
        (super_type_expansion ~tag:"error" t1) t1' txt2
        (super_type_expansion ~tag:"info" t2)
        t2' super_trace tr (explanation unif mis) (fun ppf ->
          match print_extra_info with
          | None -> ()
          | Some f -> f ppf t1 t2)
    with exn -> raise exn)

let super_report_unification_error ?print_extra_info ppf env tr txt1 txt2 =
  wrap_printing_env env (fun () ->
      super_unification_error ?print_extra_info true tr txt1 ppf txt2)

let trace fst keep_last txt ppf tr =
  trace_same_names tr;
  try
    match tr with
    | t1 :: t2 :: tr' ->
      if fst then trace fst txt ppf (t1 :: t2 :: filter_trace keep_last tr')
      else trace fst txt ppf (filter_trace keep_last tr)
    | _ -> ()
  with exn -> raise exn

let print_variant_runtime_representation_issue ppf variant_name
    (issue : Variant_coercion.variant_runtime_representation_issue) =
  match issue with
  | Cannot_coerce_non_unboxed_with_payload {constructor_name; expected_typename}
    ->
    fprintf ppf
      "The constructor @{<info>%s@} of variant @{<info>%s@} has a payload, but \
       the variant itself is not unboxed. @ This means that the constructor \
       @{<info>%s@} will be encoded as an object at runtime, which is not \
       compatible with @{<info>%s@}."
      constructor_name (Path.name variant_name) constructor_name
      (Path.name expected_typename)
  | Inline_record_cannot_be_coerced {constructor_name} ->
    fprintf ppf
      "The constructor @{<info>%s@} of variant @{<info>%s@} has an inline \
       record as payload. Currently, inline records cannot be coerced."
      constructor_name (Path.name variant_name)
  | As_payload_not_elgible_for_coercion
      {constructor_name; as_payload; expected_typename} ->
    fprintf ppf
      "The constructor @{<info>%s@} of variant @{<info>%s@} has an \
       @{<info>@as@} payload that has a runtime representation of \
       @{<info>%s@}, which is not compatible with the expected @{<info>%s@}."
      constructor_name (Path.name variant_name)
      (Runtime_attributes.literal_tag_to_user_visible_string as_payload)
      (Path.name expected_typename)
  | Mismatched_unboxed_payload {constructor_name; expected_typename; payload} ->
    fprintf ppf
      "The constructor @{<info>%s@} of unboxed variant @{<info>%s@} has a \
       payload of type @{<info>%a@}, which is not compatible with \
       @{<info>%s@}."
      constructor_name (Path.name variant_name) type_expr payload
      (Path.name expected_typename)
  | Mismatched_as_payload {constructor_name; expected_typename; as_payload} ->
    fprintf ppf "The constructor @{<info>%s@} of variant @{<info>%s@} has "
      constructor_name (Path.name variant_name);
    (match as_payload with
    | None ->
      fprintf ppf
        "no @{<info>@as@} payload, which makes it a @{<info>string@} at \
         runtime."
    | Some payload ->
      fprintf ppf
        "an @{<info>@as@} payload that gives it the runtime type of \
         @{<info>%s@}."
        (Runtime_attributes.literal_tag_to_user_visible_string payload));
    fprintf ppf
      "@ That runtime representation is not compatible with the expected \
       runtime representation of @{<info>%s@}."
      (Path.name expected_typename)

let print_variant_configuration_issue ppf
    (issue : Variant_coercion.variant_configuration_issue) ~left_variant_name
    ~right_variant_name =
  match issue with
  | Unboxed_config_not_matching {left_unboxed; right_unboxed} ->
    fprintf ppf
      "@ The variants have different @{<info>@unboxed@} configurations.";
    let print_unboxed_status ppf unboxed name =
      fprintf ppf "@ - Variant @{<info>%s@} is @{<error>%s@}unboxed."
        (Path.name name)
        (if unboxed then "" else "not ")
    in
    print_unboxed_status ppf left_unboxed left_variant_name;
    print_unboxed_status ppf right_unboxed right_variant_name;
    fprintf ppf
      "@,\
       @ Fix this by making sure the variants either both have, or don't have, \
       the @{<info>@unboxed@} attribute."
  | Tag_name_not_matching {left_tag; right_tag} ->
    fprintf ppf "@ The variants have different @{<info>@tag@} configurations.";
    let print_tag ppf tag variant_name =
      match tag with
      | Some tag ->
        fprintf ppf "@ - @{<info>%s@} has tag @{<info>%s@}."
          (Path.name variant_name) tag
      | None ->
        fprintf ppf "@ - @{<info>%s@} has no explicit tag."
          (Path.name variant_name)
    in
    print_tag ppf left_tag left_variant_name;
    print_tag ppf right_tag right_variant_name;
    fprintf ppf
      "@,\
       @ Fix this by making sure the variants either have the exact same \
       @{<info>@tag@} configuration, or no @{<info>@tag@} at all."
  | Incompatible_constructor_count {constructor_names} ->
    let total_constructor_count = List.length constructor_names in
    let constructor_names_to_print =
      match constructor_names with
      | a :: b :: c :: _ -> [a; b; c]
      | names -> names
    in
    let not_printed_constructor_count =
      total_constructor_count - List.length constructor_names_to_print
    in
    fprintf ppf
      "@ @{<info>%s@} has %i constructor%s that @{<info>%s@} does not have: "
      (Path.name left_variant_name)
      total_constructor_count
      (if total_constructor_count = 1 then "" else "s")
      (Path.name right_variant_name);

    constructor_names_to_print
    |> List.iteri (fun index name ->
        if index = 0 then () else fprintf ppf ", ";
        fprintf ppf "@{<info>%s@}" name);
    if not_printed_constructor_count > 0 then
      fprintf ppf " (+%i more)" not_printed_constructor_count;

    fprintf ppf
      "@ Therefore, it is not possible for @{<info>%s@} to represent \
       @{<info>%s@}."
      (Path.name right_variant_name)
      (Path.name left_variant_name)

let print_record_field_subtype_violation ppf
    (issue : Record_coercion.record_field_subtype_violation) ~left_record_name
    ~right_record_name =
  match issue with
  | Optional_mismatch {label; left_optional; right_optional} -> (
    fprintf ppf "The field @{<info>%s@} " label;
    match (left_optional, right_optional) with
    | true, false ->
      fprintf ppf
        "is optional in record @{<info>%s@}, but is not optional in record \
         @{<info>%s@}"
        (Path.name left_record_name)
        (Path.name right_record_name)
    | false, true ->
      fprintf ppf
        "is not optional in record @{<info>%s@}, but is optional in record \
         @{<info>%s@}"
        (Path.name left_record_name)
        (Path.name right_record_name)
    | _ -> failwith "Invalid optional mismatch")
  | Field_runtime_name_mismatch {label; left_as; right_as} ->
    fprintf ppf "Field @{<info>%s@} runtime representation" label;
    (match left_as with
    | Some as_name ->
      fprintf ppf
        " is configured to be @{<info>\"%s\"@} (via the @as attribute)" as_name
    | None -> fprintf ppf " is @{<info>\"%s\"@}" label);
    fprintf ppf " in record @{<info>%s@}, but in record @{<info>%s@}"
      (Path.name left_record_name)
      (Path.name right_record_name);
    (match right_as with
    | Some as_name ->
      fprintf ppf
        " it is configured to be @{<info>\"%s\"@} (via the @as attribute)."
        as_name
    | None -> fprintf ppf " it is @{<info>\"%s\"@}." label);
    fprintf ppf " Runtime representations must match."
  | Field_missing {label} ->
    fprintf ppf
      "The field @{<info>%s@} is missing in record @{<info>%s@}, but present \
       in record @{<info>%s@}"
      label
      (Path.name left_record_name)
      (Path.name right_record_name)
  | Mutable_mismatch {label} ->
    fprintf ppf
      "The field @{<info>%s@} is mutable in record @{<info>%s@}, but not in \
       record @{<info>%s@}. A coercion can't make a field writable."
      label
      (Path.name right_record_name)
      (Path.name left_record_name)

(* Why a coercion between two class types ([@instanceOf]) is refused, for
   the class contexts of [Ctype.subtype_context]: one line a fact, each
   starting with a break, for a vertical box. Prints nothing for the other
   contexts. *)
let report_class_coercion ppf (ctx : Ctype.subtype_context) =
  match ctx with
  | Class_not_stated
      {
        source;
        source_class;
        source_ancestors;
        target;
        target_class;
        target_ancestors;
        missing;
      } ->
    let class_name = Variant_runtime.Instance.class_name_to_string in
    let names classes =
      match List.rev_map class_name classes with
      | [] -> ""
      | [c] -> c
      | last :: rev_rest ->
        String.concat ", " (List.rev rev_rest) ^ " and " ^ last
    in
    let describe path cls ancestors =
      fprintf ppf "@ @{<info>%s@} is the class %s" (Path.name path)
        (class_name cls);
      match ancestors with
      | [] -> fprintf ppf " and declares no superclass."
      | _ -> fprintf ppf ", a subclass of %s." (names ancestors)
    in
    describe source source_class source_ancestors;
    describe target target_class target_ancestors;
    fprintf ppf
      "@ A class type coerces to a class type when it states that type's class \
       and all its superclasses. %s does not state %s."
      (Path.name source) (names missing)
  | Class_of_relative_module {target; class_name} ->
    fprintf ppf
      "@ @{<info>%s@} is the class %s. A relative module path names a file \
       next to the one that declares the type, so another declaration with the \
       same path is not known to be the same class, and does not coerce to it."
      (Path.name target)
      (Variant_runtime.Instance.class_name_to_string class_name)
  | _ -> ()

let report_subtyping_error ppf env tr1 txt1 tr2 ctx =
  wrap_printing_env env (fun () ->
      reset ();
      let tr1 = List.map prepare_expansion tr1
      and tr2 = List.map prepare_expansion tr2 in
      fprintf ppf "@[<v>%a" (trace true (tr2 = []) txt1) tr1;
      (if tr2 = [] then fprintf ppf "@]"
       else
         let mis = mismatch tr2 in
         fprintf ppf "%a%t@]"
           (trace false (mis = None) "is not compatible with type")
           tr2 (explanation true mis));
      match ctx with
      | Some ctx -> (
        fprintf ppf "@,@,@[<v 2>";
        match ctx with
        | Generic {error_code} -> fprintf ppf "Error: %s" error_code
        | Coercion_target_variant_not_unboxed {variant_name; primitive} ->
          fprintf ppf
            "@ The variant @{<info>%s@} has a catch-all case for @{<info>%s@}, \
             but is not unboxed."
            (Path.name variant_name) (Path.name primitive)
        | Coercion_target_variant_does_not_cover_type
            {variant_name; primitive; unboxed} ->
          let primitive = Path.name primitive in
          fprintf ppf
            "@ The variant @{<info>%s@} %shas no catch-all case for \
             @{<info>%s@}, like @{<info>%s(%s)@}."
            (Path.name variant_name)
            (if unboxed then "" else "is not unboxed and ")
            primitive
            (String.capitalize_ascii primitive)
            primitive
        | Coercion_with_bool_or_unit {typename} ->
          fprintf ppf
            "@ @{<info>%s@} cannot be coerced to or from another type."
            (Path.name typename)
        | Coercion_from_unknown ->
          fprintf ppf
            "@ A value of type @{<info>unknown@} cannot be coerced to another \
             type. Check its type at runtime first, for example with \
             @{<info>Type.Classify.classify@}."
        | Coercion_to_unknown ->
          fprintf ppf "@ No other type can be coerced to @{<info>unknown@}."
        | Variant_constructor_runtime_representation_mismatch
            {variant_name; issues} ->
          List.iter
            (fun issue ->
              fprintf ppf "@ ";
              print_variant_runtime_representation_issue ppf variant_name issue)
            issues;
          (* Said once, however many constructors have the wrong literal *)
          List.find_map
            (function
              | Variant_coercion.Mismatched_as_payload {expected_typename} ->
                Some expected_typename
              | _ -> None)
            issues
          |> Option.iter (fun expected_typename ->
              fprintf ppf
                "@,\
                 @ Fix this by making sure all constructors in variant \
                 @{<info>%s@} have a runtime representation of @{<info>%s@}."
                (Path.name variant_name)
                (Path.name expected_typename))
        | Variant_constructor_tag_mismatch
            {
              left_variant_name;
              right_variant_name;
              constructor_name;
              left_tag;
              right_tag;
            } ->
          fprintf ppf
            "@ The constructor @{<info>%s@} is @{<info>%s@} at runtime in \
             @{<info>%s@}, but @{<info>%s@} in @{<info>%s@}."
            constructor_name
            (Variant_runtime.literal_to_string left_tag)
            (Path.name left_variant_name)
            (Variant_runtime.literal_to_string right_tag)
            (Path.name right_variant_name)
        | Variant_constructor_payload_mismatch
            {left_variant_name; right_variant_name; constructor_name; payloads}
          -> (
          match payloads with
          | Some (tl1, tl2) ->
            let constructor ppf tl =
              fprintf ppf "%s(%a)" constructor_name
                (Format.pp_print_list
                   ~pp_sep:(fun ppf () -> fprintf ppf ", ")
                   type_expr)
                tl
            in
            fprintf ppf
              "@ The constructor @{<info>%a@} of @{<info>%s@} cannot be \
               coerced to @{<info>%a@} of @{<info>%s@}."
              constructor tl1
              (Path.name left_variant_name)
              constructor tl2
              (Path.name right_variant_name)
          | None ->
            fprintf ppf
              "@ The payload of the constructor @{<info>%s@} in @{<info>%s@} \
               cannot be coerced to its payload in @{<info>%s@}."
              constructor_name
              (Path.name left_variant_name)
              (Path.name right_variant_name))
        | Variant_configurations_mismatch
            {left_variant_name; right_variant_name; issue} ->
          print_variant_configuration_issue ppf issue ~left_variant_name
            ~right_variant_name
        | Different_type_kinds
            {left_typename; right_typename; left_type_kind; right_type_kind} ->
          let type_kind_to_string = function
            | Type_abstract -> "an abstract type"
            | Type_record _ -> "a record"
            | Type_variant _ -> "a variant"
            | Type_open -> "an open type"
          in
          (* Named like types are printed, e.g. [Date.t] for [Stdlib_Date.t] *)
          let left_typename = string_of_path left_typename in
          let right_typename = string_of_path right_typename in
          fprintf ppf
            "@ The types of @{<info>%s@} and @{<info>%s@} are different:"
            left_typename right_typename;
          fprintf ppf "@ - @{<info>%s@} is %s" left_typename
            (type_kind_to_string left_type_kind);
          fprintf ppf "@ - @{<info>%s@} is %s" right_typename
            (type_kind_to_string right_type_kind)
        | Record_fields_mismatch {left_record_name; right_record_name; issues}
          ->
          fprintf ppf
            "@ The record @{<info>%s@} cannot be coerced to the record \
             @{<info>%s@} because:"
            (Path.name left_record_name)
            (Path.name right_record_name);
          List.iter
            (fun issue ->
              fprintf ppf "@ - ";
              print_record_field_subtype_violation ppf issue ~left_record_name
                ~right_record_name)
            issues
        | Coercion_into_private_type {typename} ->
          fprintf ppf
            "@ @{<info>%s@} is private: its values can only be built in the \
             module that defines it, so another type cannot be coerced to it."
            (Path.name typename)
        | (Class_not_stated _ | Class_of_relative_module _) as ctx ->
          report_class_coercion ppf ctx
        | Record_array_mismatch {array_record_name; object_record_name} ->
          fprintf ppf
            "@ The record @{<info>%s@} is represented as a JavaScript array \
             (its fields have the runtime names \"0\", \"1\", ...) and \
             @{<info>%s@} as an object, so neither can be coerced to the \
             other."
            (Path.name array_record_name)
            (Path.name object_record_name))
      | None -> ())

let report_ambiguous_type_error ppf env (tp0, tp0') tpl txt1 txt2 txt3 =
  wrap_printing_env env (fun () ->
      reset ();
      List.iter
        (fun (tp, tp') ->
          path_same_name tp0 tp;
          path_same_name tp0' tp')
        tpl;
      match tpl with
      | [] -> assert false
      | [(tp, tp')] ->
        fprintf ppf "@[%t@;<1 2>%a@ %t@;<1 2>%a@]" txt1 (type_path_expansion tp)
          tp' txt3 (type_path_expansion tp0) tp0'
      | _ ->
        fprintf ppf "@[%t@;<1 2>@[<hv>%a@]@ %t@;<1 2>%a@]" txt2 type_path_list
          tpl txt3 (type_path_expansion tp0) tp0')
