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

(* Typechecking for the core language *)

open Misc
open Asttypes
open Parsetree
open Types
open Typedtree
open Btype
open Ctype
open Error_message_utils

type error =
  | Polymorphic_label of Longident.t
  | Constructor_arity_mismatch of {
      name: Longident.t;
      constuctor: constructor_description;
      expected: int;
      provided: int;
    }
  | Label_mismatch of Longident.t * (type_expr * type_expr) list
  | Pattern_type_clash of (type_expr * type_expr) list
  | Or_pattern_type_clash of Ident.t * (type_expr * type_expr) list
  | Multiply_bound_variable of string
  | Orpat_vars of Ident.t * Ident.t list
  | Expr_type_clash of {
      trace: (type_expr * type_expr) list;
      context: type_clash_context option;
    }
  | Apply_non_function of type_expr
  | Apply_wrong_label of arg_label * type_expr
  | Label_multiply_defined of {
      label: string;
      jsx_component_info: jsx_prop_error_info option;
    }
  | Dict_key_multiply_defined of string
  | Record_syntax_on_dict_type of string
  | Labels_missing of {
      labels: string list;
      jsx_component_info: jsx_prop_error_info option;
    }
  | Label_not_mutable of Longident.t
  | Wrong_name of string * type_expr * string * Path.t * string * string list
  | Name_type_mismatch of
      string * Longident.t * (Path.t * Path.t) * (Path.t * Path.t) list
  | Undefined_method of type_expr * string * string list option
  | Object_field_not_mutable of type_expr * string
  | Private_type of type_expr
  | Not_subtype of
      Ctype.type_pairs * Ctype.type_pairs * Ctype.subtype_context option
  | Abstract_wrong_label of arg_label * type_expr
  | Scoping_let_module of string * type_expr
  | Not_a_variant_type of Longident.t
  | Less_general of string * (type_expr * type_expr) list
  | Modules_not_allowed
  | Cannot_infer_signature
  | Not_a_packed_module of type_expr
  | Unexpected_existential
  | Unqualified_gadt_pattern of Path.t * string
  | Invalid_interval
  | Invalid_for_loop_index
  | No_value_clauses
  | Exception_pattern_below_toplevel
  | Inlined_record_escape
  | Inlined_record_expected
  | Break_outside_loop
  | Continue_outside_loop
  | Break_out_of_finally
  | Continue_out_of_finally
  | Literal_overflow of string
  | Polyvar_literal_overflow
  | Unknown_literal of string * char
  | Invalid_string_escape_sequence
  | Illegal_letrec_pat
  | Empty_record_literal
  | Uncurried_arity_mismatch of {
      function_type: type_expr;
      expected_arity: int;
      provided_arity: int;
      provided_args: Asttypes.arg_label list;
      function_name: Longident.t option;
    }
  | Field_not_optional of string * type_expr
  | Type_params_not_supported of Longident.t
  | Field_access_on_dict_type
  | Jsx_not_enabled
  | Jsx_component_without_make of Longident.t
  | Jsx_unboxed_props of type_expr
  | Tagged_template_non_tag of type_expr
  | Record_rest of Typecore_record_rest.error

exception Error of Location.t * Env.t * error
exception Error_forward of Loc_report.error

(* Typemod fills these forward declarations during module initialization.
   The driver completes that initialization before requests run on domains;
   the callbacks are read-only during each request. *)

let type_module =
  ref
    (fun _env _md -> assert false
      : Env.t -> Parsetree.module_expr -> Typedtree.module_expr)

(* Forward declaration, to be filled in by Typemod.type_open *)

let type_open :
    (?used_slot:bool ref ->
    override_flag ->
    Env.t ->
    Location.t ->
    Longident.t loc ->
    Path.t * Env.t)
    ref =
  ref (fun ?used_slot:_ _ -> assert false)

(* Forward declaration, to be filled in by Typemod.type_package *)

let type_package = ref (fun _ -> assert false)

(* Forward declaration, to be filled in by Typemod.type_package *)

(*
  Saving and outputting type information.
  We keep these function names short, because they have to be
  called each time we create a record of type [Typedtree.expression]
  or [Typedtree.pattern] that will end up in the typed AST.
*)
let re node =
  Cmt_format.add_saved_type (Cmt_format.Partial_expression node);
  node
let rp node =
  Cmt_format.add_saved_type (Cmt_format.Partial_pattern node);
  node

type recarg = Allowed | Required | Rejected

(* Typing a request mutates these stacks while traversing expressions and
   patterns. A failed request must not leave them in another request. *)
type request_state = {
  loop_depth: int ref;
  (* Whether the innermost loop or function boundary is a finally block, which
     break and continue must not leave. *)
  in_finally: bool ref;
  newtype_level: int option ref;
  pattern_variables:
    (Ident.t * type_expr * string loc * Location.t * bool) list ref;
  pattern_force: (unit -> unit) list ref;
  allow_modules: bool ref;
  module_variables: (string loc * Location.t) list ref;
}

let fresh_state () =
  {
    loop_depth = ref 0;
    in_finally = ref false;
    newtype_level = ref None;
    pattern_variables = ref [];
    pattern_force = ref [];
    allow_modules = ref false;
    module_variables = ref [];
  }

let state_key = Request_local.new_key fresh_state
let state () = Domain.DLS.get state_key
let loop_depth_ref () = (state ()).loop_depth
let in_finally_ref () = (state ()).in_finally
let newtype_level_ref () = (state ()).newtype_level
let pattern_variables_ref () = (state ()).pattern_variables
let pattern_force_ref () = (state ()).pattern_force
let allow_modules_ref () = (state ()).allow_modules
let module_variables_ref () = (state ()).module_variables

let with_depth depth_ref f =
  let saved = !depth_ref in
  depth_ref := saved + 1;
  Misc.try_finally f (fun () -> depth_ref := saved)

let with_control_flow_boundary ~in_finally f =
  let saved_loop_depth = !(loop_depth_ref ()) in
  let saved_in_finally = !(in_finally_ref ()) in
  loop_depth_ref () := 0;
  in_finally_ref () := in_finally;
  Misc.try_finally f (fun () ->
      loop_depth_ref () := saved_loop_depth;
      in_finally_ref () := saved_in_finally)

(* A function body starts without enclosing loops. *)
let with_reset_control_flow f = with_control_flow_boundary ~in_finally:false f

let case lhs rhs = {c_lhs = lhs; c_guard = None; c_rhs = rhs}

(* Upper approximation of free identifiers on the parse tree *)

let iter_expression f e =
  let rec expr e =
    f e;
    match e.pexp_desc with
    | Pexp_braces {expr = inner} -> expr inner
    | Pexp_extension _ (* we don't iterate under extension point *) | Pexp_raw _
    | Pexp_todo _ | Pexp_ident _ | Pexp_constant _ ->
      ()
    | Pexp_fun {params; body} ->
      List.iter (fun {p_default} -> Option.iter expr p_default) params;
      expr body
    | Pexp_apply {funct = e; args = lel} ->
      expr e;
      List.iter (fun (_, e) -> expr e) lel
    | Pexp_regexp _ -> ()
    | Pexp_template {values} -> List.iter expr values
    | Pexp_tagged_template {tag; values} ->
      expr tag;
      List.iter expr values
    | Pexp_let (_, pel, e) ->
      expr e;
      List.iter binding pel
    | Pexp_match (e, pel) ->
      expr e;
      List.iter case pel
    | Pexp_try (e, pel, finally) ->
      expr e;
      List.iter case pel;
      Option.iter expr finally
    | Pexp_array args
    | Pexp_tuple args
    | Pexp_construct (_, {txt = args})
    | Pexp_variant (_, {txt = args}) ->
      List.iter expr args
    | Pexp_record (iel, eo) ->
      Option.iter expr eo;
      List.iter (fun {x = e} -> expr e) iel
    | Pexp_open (_, _, e)
    | Pexp_assert e
    | Pexp_constraint (e, _)
    | Pexp_coerce (e, _)
    | Pexp_letexception (_, e)
    | Pexp_object_get (e, _)
    | Pexp_field (e, _) ->
      expr e
    | Pexp_object_set (e1, _, e2) ->
      expr e1;
      expr e2
    | Pexp_array_get {array; index} ->
      expr array;
      expr index
    | Pexp_array_set {array; index; value} ->
      expr array;
      expr index;
      expr value
    | Pexp_object_literal fields -> List.iter (fun (_, e) -> expr e) fields
    | Pexp_while (e1, e2) | Pexp_sequence (e1, e2) | Pexp_setfield (e1, _, e2)
      ->
      expr e1;
      expr e2
    | Pexp_ifthenelse (e1, e2, eo) ->
      expr e1;
      expr e2;
      Option.iter expr eo
    | Pexp_ternary (e1, e2, e3) ->
      expr e1;
      expr e2;
      expr e3
    | Pexp_for (_, e1, e2, _, e3) ->
      expr e1;
      expr e2;
      expr e3
    | Pexp_for_of (_, e1, e2) | Pexp_for_await_of (_, e1, e2) ->
      expr e1;
      expr e2
    | Pexp_break | Pexp_continue -> ()
    | Pexp_letmodule (_, me, e) ->
      expr e;
      module_expr me
    | Pexp_pack me -> module_expr me
    | Pexp_dict entries ->
      List.iter
        (function
          | Pdict_entry (_, e) | Pdict_spread e -> expr e)
        entries
    | Pexp_spread (_, elements) ->
      List.iter
        (function
          | Pspread_item e | Pspread e -> expr e)
        elements
    | Pexp_await e -> expr e
    | Pexp_jsx_element _ ->
      raise (Error (e.pexp_loc, Env.empty, Jsx_not_enabled))
  and case {pc_lhs = _; pc_guard; pc_rhs} =
    Option.iter expr pc_guard;
    expr pc_rhs
  and binding x = expr x.pvb_expr
  and module_expr me =
    match me.pmod_desc with
    | Pmod_extension _ | Pmod_ident _ -> ()
    | Pmod_structure str -> List.iter structure_item str
    | Pmod_constraint (me, _) | Pmod_functor (_, _, me) | Pmod_await me ->
      module_expr me
    | Pmod_apply (me1, me2) ->
      module_expr me1;
      module_expr me2
    | Pmod_unpack e -> expr e
  and structure_item str =
    match str.pstr_desc with
    | Pstr_eval (e, _) -> expr e
    | Pstr_value (_, pel) -> List.iter binding pel
    | Pstr_primitive _ | Pstr_type _ | Pstr_typext _ | Pstr_exception _
    | Pstr_modtype _ | Pstr_open _ | Pstr_attribute _ | Pstr_extension _
    | Pstr_raw _ ->
      ()
    | Pstr_include {pincl_mod = me} | Pstr_module {pmb_expr = me} ->
      module_expr me
    | Pstr_recmodule l -> List.iter (fun x -> module_expr x.pmb_expr) l
  in

  expr e

let all_idents_cases el =
  let idents = Hashtbl.create 8 in
  let f = function
    | {pexp_desc = Pexp_ident {txt = Longident.Lident id; _}; _} ->
      Hashtbl.replace idents id ()
    | _ -> ()
  in
  List.iter
    (fun cp ->
      Option.iter (iter_expression f) cp.pc_guard;
      iter_expression f cp.pc_rhs)
    el;
  Hashtbl.fold (fun x () rest -> x :: rest) idents []

(* Typing of constants *)

let type_constant = function
  | Const_int _ -> instance_def (Predef.type_int ())
  | Const_char _ -> instance_def (Predef.type_char ())
  | Const_string _ -> instance_def (Predef.type_string ())
  | Const_float _ -> instance_def (Predef.type_float ())
  | Const_bigint _ -> instance_def (Predef.type_bigint ())

let constant : Parsetree.constant -> (Asttypes.constant, error) result =
  function
  | Pconst_integer (i, None) -> (
    try
      (* After the existing host-dependent literal parsing, pattern grouping
         and intervals must see Lambda's int32 value, so -0xFFFF_FFFF and 1
         are the same key. This does not change overflow diagnostics. *)
      let value = Misc.Int_literal_converter.int i in
      Ok (Const_int (Int32.to_int (Int32.of_int value)))
    with Failure _ -> Error (Literal_overflow "int"))
  | Pconst_integer (i, Some 'n') ->
    let sign, i = Bigint_utils.parse_bigint i in
    Ok (Const_bigint (sign, i))
  | Pconst_integer (i, Some c) -> Error (Unknown_literal (i, c))
  | Pconst_char {semantic} -> Ok (Const_char semantic)
  | Pconst_string payload ->
    Ok (Const_string (String_literal.string_semantic payload))
  | Pconst_float (f, None) -> Ok (Const_float f)
  | Pconst_float (f, Some c) -> Error (Unknown_literal (f, c))

let constant_or_raise env loc cst =
  match constant cst with
  | Ok c -> c
  | Error err -> raise (Error (loc, env, err))

(* A numeric polymorphic variant name is its own runtime value, so it has to
   fit the int32 range the name is emitted in. Checked here, where every label
   position is typed, so that decoding it downstream cannot fail. *)
let check_polyvar_name env loc name =
  if Ext_string.is_valid_hash_number name then
    match Int32.of_string_opt name with
    | Some _ -> ()
    | None -> raise (Error (loc, env, Polyvar_literal_overflow))

(* The type [ty option], created at the current level *)

let type_option ty = newty (Tconstr (Predef.path_option, [ty], ref Mnil))

let type_promise ty = newty (Tconstr (Predef.path_promise, [ty], ref Mnil))

let mkexp exp_desc exp_type exp_loc exp_env =
  {exp_desc; exp_type; exp_loc; exp_env; exp_extra = []; exp_attributes = []}

(* Which labels of a record a literal writes, indexed by [lbl_pos]. *)
let written_labels (lbl_all : label_description array) lbl_exp_list =
  let written = Array.make (Array.length lbl_all) false in
  List.iter (fun (_, lbl, _, _) -> written.(lbl.lbl_pos) <- true) lbl_exp_list;
  written

(* The fields of a [Texp_record]: the written ones, ordered by [lbl_pos]. *)
let record_fields lbl_exp_list =
  let fields =
    Array.of_list
      (List.map (fun (lid, lbl, exp, _) -> (lbl, lid, exp)) lbl_exp_list)
  in
  Array.sort
    (fun (l1, _, _) (l2, _, _) -> Int.compare l1.lbl_pos l2.lbl_pos)
    fields;
  fields

let option_none ty loc =
  let lid = Longident.Lident "None" and env = Env.initial_safe_string () in
  let cnone = Env.lookup_constructor lid env in
  mkexp (Texp_construct (mknoloc lid, cnone, [])) ty loc env

let option_some texp =
  let lid = Longident.Lident "Some" in
  let csome = Env.lookup_constructor lid (Env.initial_safe_string ()) in
  mkexp
    (Texp_construct (mknoloc lid, csome, [texp]))
    (type_option texp.exp_type)
    texp.exp_loc texp.exp_env

let extract_option_type env ty =
  match expand_head env ty with
  | {desc = Tconstr (path, [ty], _)} when Path.same path Predef.path_option ->
    ty
  | _ -> assert false

let extract_concrete_record env ty =
  match extract_concrete_typedecl env ty with
  | p0, p, {type_kind = Type_record (fields, repr)} -> (p0, p, fields, repr)
  | _ -> raise Not_found

let is_private_record_field env label =
  match extract_concrete_typedecl env label.lbl_res with
  | _, _, {type_kind = Type_record _; type_private = Private} -> true
  | _ -> false
  | exception Not_found -> false

let extract_concrete_variant env ty =
  match extract_concrete_typedecl env ty with
  | p0, p, {type_kind = Type_variant (cstrs, _)} -> (p0, p, cstrs)
  | p0, p, {type_kind = Type_open} -> (p0, p, [])
  | _ -> raise Not_found

let label_is_optional ld = ld.lbl_optional

let check_optional_attr env ld optional loc =
  let check_redundant () =
    if not (label_is_optional ld) then
      raise (Error (loc, env, Field_not_optional (ld.lbl_name, ld.lbl_res)));
    true
  in
  optional && check_redundant ()

(* unification inside type_pat*)
let unify_pat_types loc env ty ty' =
  try unify env ty ty'
  with Unify trace -> raise (Error (loc, env, Pattern_type_clash trace))

(* unification inside type_exp and type_expect *)
let unify_exp_types ~context loc env ty expected_ty =
  try unify env ty expected_ty
  with Unify trace ->
    raise (Error (loc, env, Expr_type_clash {trace; context}))

(* Like [unify_exp_types], but a private abbreviation such as [Generator.t]
   also unifies through its expansion, as an explicit [:>] would. A failure
   reports the type as written. *)
let unify_exp_types_through_private ~context loc env ty expected_ty =
  let snapshot = Btype.snapshot () and levels = Ctype.save_levels () in
  let restore () =
    Btype.backtrack snapshot;
    Ctype.set_levels levels
  in
  try unify_exp_types ~context loc env ty expected_ty
  with Error (_, _, Expr_type_clash _) as error -> (
    restore ();
    let expanded = Ctype.expand_head_opt env ty in
    if Btype.repr expanded == Btype.repr (Ctype.expand_head env ty) then
      raise error
    else
      try unify_exp_types ~context loc env expanded expected_ty
      with Error (_, _, Expr_type_clash _) ->
        restore ();
        raise error)

(* level at which to create the local type declarations *)
let get_newtype_level () =
  match !(newtype_level_ref ()) with
  | Some y -> y
  | None -> assert false

let unify_pat_types_gadt loc env ty ty' =
  let newtype_level =
    match !(newtype_level_ref ()) with
    | None -> assert false
    | Some x -> x
  in
  try unify_gadt ~newtype_level env ty ty'
  with Unify trace -> raise (Error (loc, !env, Pattern_type_clash trace))

(* Creating new conjunctive types is not allowed when typing patterns *)

let unify_pat env pat expected_ty =
  unify_pat_types pat.pat_loc env pat.pat_type expected_ty

(* make all Reither present in open variants *)
let finalize_variant pat =
  match pat.pat_desc with
  | Tpat_variant (tag, opat, r) -> (
    let row =
      match expand_head pat.pat_env pat.pat_type with
      | {desc = Tvariant row} ->
        r := row;
        row_repr row
      | _ -> assert false
    in
    match row_field tag row with
    | Rabsent -> () (* assert false *)
    | Reither (true, [], _, e) when not row.row_closed ->
      set_row_field e (Rpresent None)
    | Reither (false, ty :: tl, _, e) when not row.row_closed -> (
      set_row_field e (Rpresent (Some ty));
      match opat with
      | None -> assert false
      | Some pat -> List.iter (unify_pat pat.pat_env pat) (ty :: tl))
    | Reither (c, _l, true, e) when not (row_fixed row) ->
      set_row_field e (Reither (c, [], false, ref None))
    | _ -> ())
  | _ -> ()

let rec iter_pattern f p =
  f p;
  iter_pattern_desc (iter_pattern f) p.pat_desc

let has_variants p =
  try
    iter_pattern
      (function
        | {pat_desc = Tpat_variant _} -> raise Exit
        | _ -> ())
      p;
    false
  with Exit -> true

(* pattern environment *)
let reset_pattern allow =
  pattern_variables_ref () := [];
  pattern_force_ref () := [];
  allow_modules_ref () := allow;
  module_variables_ref () := []

let enter_variable ?(is_module = false) ?(is_as_variable = false) loc name ty =
  if
    List.exists
      (fun (id, _, _, _, _) -> Ident.name id = name.txt)
      !(pattern_variables_ref ())
  then raise (Error (loc, Env.empty, Multiply_bound_variable name.txt));
  let id = Ident.create name.txt in
  pattern_variables_ref () :=
    (id, ty, name, loc, is_as_variable) :: !(pattern_variables_ref ());
  if is_module then (
    (* Note: unpack patterns enter a variable of the same name *)
    if not !(allow_modules_ref ()) then
      raise (Error (loc, Env.empty, Modules_not_allowed));
    module_variables_ref () := (name, loc) :: !(module_variables_ref ()));
  id

let sort_pattern_variables vs =
  List.sort
    (fun (x, _, _, _, _) (y, _, _, _, _) ->
      compare (Ident.name x) (Ident.name y))
    vs

let enter_orpat_variables loc env p1_vs p2_vs =
  (* unify_vars operate on sorted lists *)
  let p1_vs = sort_pattern_variables p1_vs
  and p2_vs = sort_pattern_variables p2_vs in

  let rec unify_vars p1_vs p2_vs =
    let vars vs = List.map (fun (x, _t, _, _l, _a) -> x) vs in
    match (p1_vs, p2_vs) with
    | (x1, t1, _, _l1, _a1) :: rem1, (x2, t2, _, _l2, _a2) :: rem2
      when Ident.equal x1 x2 ->
      if x1 == x2 then unify_vars rem1 rem2
      else (
        (try unify env t1 t2
         with Unify trace ->
           raise (Error (loc, env, Or_pattern_type_clash (x1, trace))));
        (x2, x1) :: unify_vars rem1 rem2)
    | [], [] -> []
    | (x, _, _, _, _) :: _, [] -> raise (Error (loc, env, Orpat_vars (x, [])))
    | [], (y, _, _, _, _) :: _ -> raise (Error (loc, env, Orpat_vars (y, [])))
    | (x, _, _, _, _) :: _, (y, _, _, _, _) :: _ ->
      let err =
        if Ident.name x < Ident.name y then Orpat_vars (x, vars p2_vs)
        else Orpat_vars (y, vars p1_vs)
      in
      raise (Error (loc, env, err))
  in
  unify_vars p1_vs p2_vs

let rec build_as_type env p =
  match p.pat_desc with
  | Tpat_alias (p1, _, _) -> build_as_type env p1
  | Tpat_tuple pl ->
    let tyl = List.map (build_as_type env) pl in
    newty (Ttuple tyl)
  | Tpat_construct (_, cstr, pl) ->
    let keep = cstr.cstr_private = Private || cstr.cstr_existentials <> [] in
    if keep then p.pat_type
    else
      let tyl = List.map (build_as_type env) pl in
      let ty_args, ty_res = instance_constructor cstr in
      List.iter2
        (fun (p, ty) -> unify_pat env {p with pat_type = ty})
        (List.combine pl tyl) ty_args;
      ty_res
  | Tpat_variant (l, p', _) ->
    let ty = Option.map (build_as_type env) p' in
    newty
      (Tvariant
         {
           row_fields = [(l, Rpresent ty)];
           row_more = newvar ();
           row_name = None;
           row_fixed = false;
           row_closed = false;
         })
  | Tpat_record ([], _, _rest) ->
    (* Rest-only record patterns already carry the source record type. *)
    p.pat_type
  | Tpat_record (((_, lbl, _, _) :: _ as lpl), _, _rest) ->
    if lbl.lbl_private = Private then p.pat_type
    else
      let ty = newvar () in
      let ppl = List.map (fun (_, l, p, _) -> (l.lbl_pos, p)) lpl in
      let do_label lbl =
        let _, ty_arg, ty_res = instance_label false lbl in
        unify_pat env {p with pat_type = ty} ty_res;
        let refinable =
          lbl.lbl_mut = Immutable
          && List.mem_assoc lbl.lbl_pos ppl
          &&
          match (repr lbl.lbl_arg).desc with
          | Tpoly _ -> false
          | _ -> true
        in
        if refinable then
          let arg = List.assoc lbl.lbl_pos ppl in
          unify_pat env {arg with pat_type = build_as_type env arg} ty_arg
        else
          let _, ty_arg', ty_res' = instance_label false lbl in
          unify env ty_arg ty_arg';
          unify_pat env p ty_res'
      in
      Array.iter do_label lbl.lbl_all;
      ty
  | Tpat_or (p1, p2, row) -> (
    match row with
    | None ->
      let ty1 = build_as_type env p1 and ty2 = build_as_type env p2 in
      unify_pat env {p2 with pat_type = ty2} ty1;
      ty1
    | Some row ->
      let row = row_repr row in
      newty (Tvariant {row with row_closed = false; row_more = newvar ()}))
  | Tpat_any | Tpat_var _ | Tpat_constant _ | Tpat_interval _ | Tpat_dict _
  | Tpat_array _ ->
    p.pat_type

let build_or_pat env loc lid =
  let path, decl = Typetexp.find_type env lid.loc lid.txt in
  let tyl = List.map (fun _ -> newvar ()) decl.type_params in
  let row0 =
    let ty = expand_head env (newty (Tconstr (path, tyl, ref Mnil))) in
    match ty.desc with
    | Tvariant row when static_row row -> row
    | _ -> raise (Error (lid.loc, env, Not_a_variant_type lid.txt))
  in
  let pats, fields =
    List.fold_left
      (fun (pats, fields) (l, f) ->
        match row_field_repr f with
        | Rpresent None ->
          ((l, None) :: pats, (l, Reither (true, [], true, ref None)) :: fields)
        | Rpresent (Some ty) ->
          ( ( l,
              Some
                {
                  pat_desc = Tpat_any;
                  pat_loc = Location.none;
                  pat_env = env;
                  pat_type = ty;
                  pat_extra = [];
                  pat_attributes = [];
                } )
            :: pats,
            (l, Reither (false, [ty], true, ref None)) :: fields )
        | _ -> (pats, fields))
      ([], []) (row_repr row0).row_fields
  in
  let row =
    {
      row_fields = List.rev fields;
      row_more = newvar ();
      row_closed = false;
      row_fixed = false;
      row_name = Some (path, tyl);
    }
  in
  let ty = newty (Tvariant row) in
  let gloc = {loc with Location.loc_ghost = true} in
  let row' = ref {row with row_more = newvar ()} in
  let pats =
    List.map
      (fun (l, p) ->
        {
          pat_desc = Tpat_variant (l, p, row');
          pat_loc = gloc;
          pat_env = env;
          pat_type = ty;
          pat_extra = [];
          pat_attributes = [];
        })
      pats
  in
  match pats with
  | [] -> raise (Error (lid.loc, env, Not_a_variant_type lid.txt))
  | pat :: pats ->
    let r =
      List.fold_left
        (fun pat pat0 ->
          {
            pat_desc = Tpat_or (pat0, pat, Some row0);
            pat_extra = [];
            pat_loc = gloc;
            pat_env = env;
            pat_type = ty;
            pat_attributes = [];
          })
        pat pats
    in
    (path, rp {r with pat_loc = loc}, ty)

let extract_type_from_pat_variant_spread env lid expected_ty =
  let path, decl = Typetexp.find_type env lid.loc lid.txt in
  match decl with
  | {type_kind = Type_variant (constructors, _); type_params} ->
    if List.length type_params > 0 then
      raise (Error (lid.loc, env, Type_params_not_supported lid.txt));
    let ty = newgenty (Tconstr (path, [], ref Mnil)) in
    (try Ctype.subtype env ty expected_ty ()
     with Ctype.Subtype (tr1, tr2, ctx) ->
       raise (Error (lid.loc, env, Not_subtype (tr1, tr2, ctx))));
    (path, decl, constructors, ty)
  | _ -> raise (Error (lid.loc, env, Not_a_variant_type lid.txt))

let build_ppat_or_for_variant_spread pat env expected_ty =
  match pat with
  | {ppat_desc = Ppat_variant_spread lident} ->
    let _, _, constructors, ty =
      extract_type_from_pat_variant_spread !env lident expected_ty
    in
    let synthetic_or_patterns =
      constructors
      |> List.map (fun (c : Types.constructor_declaration) ->
          Ast_helper.Pat.mk
            ~attrs:[Variant_type_spread.mk_pat_from_variant_spread_attr ()]
            ~loc:lident.loc
            (Ppat_construct
               ( Location.mkloc
                   (Longident.Lident (Ident.name c.cd_id))
                   lident.loc,
                 {
                   loc = lident.loc;
                   txt =
                     (match c.cd_args with
                     | Cstr_tuple [] -> []
                     | _ -> [Ast_helper.Pat.any ()]);
                 } )))
      |> List.rev
    in
    let pat =
      match synthetic_or_patterns with
      | [] -> pat
      | p :: ps ->
        (* The constructors and the or-patterns grouping them are marked, so
           that the ones earlier cases already match aren't reported as
           unused. The root stands for the spread the user wrote: it's
           reported, at the spread, when all of it is unused. *)
        let root =
          List.fold_left
            (fun p1 p2 ->
              Ast_helper.Pat.or_ ~loc:lident.loc
                ~attrs:[Variant_type_spread.mk_pat_from_variant_spread_attr ()]
                p1 p2)
            p ps
        in
        {root with ppat_loc = pat.ppat_loc; ppat_attributes = []}
    in
    Some (pat, ty)
  | _ -> None

let maybe_expand_variant_spread_in_pattern pattern env expected_ty =
  match pattern.Parsetree.ppat_desc with
  | Ppat_variant_spread _ -> (
    match build_ppat_or_for_variant_spread pattern env expected_ty with
    | None -> assert false (* TODO: Fix. *)
    | Some (pattern, _) -> pattern)
  | _ -> pattern

(* Type paths *)

let rec expand_path env p =
  let decl = try Some (Env.find_type p env) with Not_found -> None in
  match decl with
  | Some {type_manifest = Some ty} -> (
    match repr ty with
    | {desc = Tconstr (p, _, _)} -> expand_path env p
    | _ -> p (* PR#6394: recursive module may introduce incoherent manifest *))
  | _ ->
    let p' = Env.normalize_path None env p in
    if Path.same p p' then p else expand_path env p'

let compare_type_path env tpath1 tpath2 =
  Path.same (expand_path env tpath1) (expand_path env tpath2)

let fprintf = Format.fprintf

let rec bottom_aliases = function
  | (_, one) :: (_, two) :: rest -> (
    match bottom_aliases rest with
    | Some types -> Some types
    | None -> Some (one, two))
  | _ -> None

let simple_conversions =
  [
    (("float", "int"), "Float.toInt");
    (("float", "string"), "Float.toString");
    (("int", "float"), "Int.toFloat");
    (("int", "string"), "Int.toString");
    (("string", "float"), "Float.fromString");
    (("string", "int"), "Int.fromString");
  ]

let print_simple_conversion ppf (actual, expected) =
  try
    let converter = List.assoc (actual, expected) simple_conversions in
    fprintf ppf
      "@,\
       @,\
       @[<v 2>You can convert @{<info>%s@} to @{<info>%s@} with @{<info>%s@}.@]"
      actual expected converter
  with Not_found -> ()

let print_simple_message ppf = function
  | "float", "int" ->
    fprintf ppf
      "@ If this is a literal, try a number without a trailing dot (e.g. \
       @{<info>20@})."
  | "int", "float" ->
    fprintf ppf
      "@ If this is a literal, try a number with a trailing dot (e.g. \
       @{<info>20.@})."
  | _ -> ()

let show_extra_help ppf _env trace =
  match bottom_aliases trace with
  | Some
      ( {Types.desc = Tconstr (actual_path, actual_args, _)},
        {desc = Tconstr (expected_path, expexted_args, _)} ) -> (
    match (actual_path, actual_args, expected_path, expexted_args) with
    | Pident {name = actual_name}, [], Pident {name = expected_name}, [] ->
      print_simple_conversion ppf (actual_name, expected_name);
      print_simple_message ppf (actual_name, expected_name)
    | _ -> ())
  | _ -> ()

let rec collect_missing_arguments env type1 type2 =
  match type1 with
  (* why do we use Ctype.matches here? Please see https://github.com/rescript-lang/rescript-compiler/pull/2554 *)
  | {Types.desc = Tarrow (params, ret)} when Ctype.matches env ret type2 ->
    Some (List.map (fun ({lbl; typ} : Types.arg) -> (lbl, typ)) params)
  | {desc = Tarrow (params, ret)} -> (
    match collect_missing_arguments env ret type2 with
    | Some res ->
      Some (List.map (fun ({lbl; typ} : Types.arg) -> (lbl, typ)) params @ res)
    | None -> None)
  | _ -> None

let print_expr_type_clash ~context env loc trace ppf =
  (* this is the most frequent error. We should do whatever we can to provide
      specific guidance to this generic error before giving up *)
  let bottom_aliases_result = bottom_aliases trace in
  let missing_arguments =
    match bottom_aliases_result with
    | Some (actual, expected) -> collect_missing_arguments env actual expected
    | None -> assert false
  in
  let print_arguments =
    Format.pp_print_list
      ~pp_sep:(fun ppf _ -> fprintf ppf ",@ ")
      (fun ppf (label, argtype) ->
        match label with
        | Asttypes.Nolabel -> fprintf ppf "@[%a@]" Printtyp.type_expr argtype
        | Labelled {txt = label} ->
          fprintf ppf "@[(~%s: %a)@]" label Printtyp.type_expr argtype
        | Optional {txt = label} ->
          fprintf ppf "@[(?%s: %a)@]" label Printtyp.type_expr argtype)
  in
  match missing_arguments with
  | Some [single_argument] ->
    (* btw, you can't say "final arguments". Intermediate labeled
        arguments might be the ones missing *)
    fprintf ppf "@[@{<info>This call is missing an argument@} of type@ %a@]"
      print_arguments [single_argument]
  | Some arguments ->
    fprintf ppf "@[<hv>@{<info>This call is missing arguments@} of type:@ %a@]"
      print_arguments arguments
  | None ->
    let missing_parameters =
      match bottom_aliases_result with
      | Some (actual, expected) -> collect_missing_arguments env expected actual
      | None -> assert false
    in
    (match missing_parameters with
    | Some [single_parameter] ->
      fprintf ppf
        "@[This value might need to be @{<info>wrapped in a function@ that@ \
         takes@ an@ extra@ parameter@}@ of@ type@ %a@]@,\
         @,"
        print_arguments [single_parameter];
      fprintf ppf "@[@{<info>Here's the original error message@}@]@,"
    | Some arguments ->
      fprintf ppf
        "@[This value seems to @{<info>need to be wrapped in a function that \
         takes extra@ arguments@}@ of@ type:@ @[<hv>%a@]@]@,\
         @,"
        print_arguments arguments;
      fprintf ppf "@[@{<info>Here's the original error message@}@]@,"
    | None -> ());

    Printtyp.super_report_unification_error ppf env trace
      (function
        | ppf -> error_type_text ppf context)
      (function ppf -> error_expected_type_text ppf context);
    print_extra_type_clash_help ~extract_concrete_typedecl ~env loc ppf
      bottom_aliases_result trace context;
    show_extra_help ppf env trace

let report_arity_mismatch ~arity_a ~arity_b ppf =
  fprintf ppf
    "This function is expected to have @{<info>%s@} %s, but%s has @{<error>%s@}"
    arity_b
    (if arity_b = "1" then "argument" else "arguments")
    (if int_of_string arity_a < int_of_string arity_b then " only" else "")
    arity_a

(* Records *)
let label_of_kind kind = if kind = "record" then "field" else "constructor"

module Name_choice (Name : sig
  type t
  val type_kind : string
  val get_name : t -> string
  val get_type : t -> type_expr
  val get_descrs : Env.type_descriptions -> t list
  val unbound_name_error :
    ?from_type:type_expr -> Env.t -> Longident.t loc -> 'a
end) =
struct
  open Name

  let get_type_path d =
    match (repr (get_type d)).desc with
    | Tconstr (p, _, _) -> p
    | _ -> assert false

  let lookup_from_type env tpath (lid : Longident.t loc) : Name.t =
    let descrs = get_descrs (Env.find_type_descrs tpath env) in
    Env.mark_type_used env (Path.last tpath) (Env.find_type tpath env);
    match lid.txt with
    | Longident.Lident s -> (
      try List.find (fun nd -> get_name nd = s) descrs
      with Not_found ->
        let names = List.map get_name descrs in
        raise
          (Error
             ( lid.loc,
               env,
               Wrong_name ("", newvar (), type_kind, tpath, s, names) )))
    | _ -> raise Not_found

  let rec unique eq acc = function
    | [] -> List.rev acc
    | x :: rem ->
      if List.exists (eq x) acc then unique eq acc rem
      else unique eq (x :: acc) rem

  let ambiguous_types env lbl others =
    let tpath = get_type_path lbl in
    let others = List.map (fun (lbl, _) -> get_type_path lbl) others in
    let tpaths = unique (compare_type_path env) [tpath] others in
    match tpaths with
    | [_] -> []
    | _ -> List.map Printtyp.string_of_path tpaths

  let disambiguate_by_type env tpath lbls =
    let check_type (lbl, _) =
      let lbl_tpath = get_type_path lbl in
      compare_type_path env tpath lbl_tpath
    in
    List.find check_type lbls

  let disambiguate ?(warn = Loc_report.prerr_warning)
      ?(check_lk = fun _ _ -> ()) ?(from_type : Types.type_expr option) ?scope
      lid env opath lbls =
    let scope =
      match scope with
      | None -> lbls
      | Some l -> l
    in
    let lbl =
      match opath with
      | None -> (
        match lbls with
        | [] -> unbound_name_error ?from_type env lid
        | (lbl, use) :: rest ->
          use ();
          let paths = ambiguous_types env lbl rest in
          if paths <> [] then
            warn lid.loc
              (Warnings.Ambiguous_name ([Longident.last lid.txt], paths, false));
          lbl)
      | Some (tpath0, tpath) -> (
        try
          let lbl, use = disambiguate_by_type env tpath scope in
          use ();
          lbl
        with Not_found -> (
          try
            let lbl = lookup_from_type env tpath lid in
            check_lk tpath lbl;
            lbl
          with Not_found ->
            if lbls = [] then unbound_name_error ?from_type env lid
            else
              let tp = (tpath0, expand_path env tpath) in
              let tpl =
                List.map
                  (fun (lbl, _) ->
                    let tp0 = get_type_path lbl in
                    let tp = expand_path env tp0 in
                    (tp0, tp))
                  lbls
              in
              raise
                (Error
                   ( lid.loc,
                     env,
                     Name_type_mismatch (type_kind, lid.txt, tp, tpl) ))))
    in
    lbl
end

(* Record syntax on a dict, e.g. [let d: dict<int> = {foo: 1}]: point to
   [dict{...}] *)
let check_no_record_syntax_on_dict env loc ty (fields : _ record_element list) =
  match ((expand_head env ty).desc, fields) with
  | Tconstr (path, _, _), {lid} :: _ when Path.same path Predef.path_dict ->
    raise
      (Error (loc, env, Record_syntax_on_dict_type (Longident.last lid.txt)))
  | _ -> ()

let wrap_disambiguate kind ty f x =
  try f x
  with Error (loc, env, Wrong_name ("", _, tk, tp, name, valid_names)) ->
    raise (Error (loc, env, Wrong_name (kind, ty, tk, tp, name, valid_names)))

module Label = Name_choice (struct
  type t = label_description
  let type_kind = "record"
  let get_name lbl = lbl.lbl_name

  let get_type lbl = lbl.lbl_res
  let get_descrs = snd
  let unbound_name_error = Typetexp.unbound_label_error
end)

(* [ids] are the fields of one record expression or pattern. Whether a
   candidate label fits them only depends on the label's record type, so the
   checks are done once per type ([lbl_all] is shared by its labels) rather
   than for every field, which would be quadratic in the number of fields. *)
let disambiguate_label_by_ids closed ids =
  let num_ids = List.length ids in
  let check_ids lbl_all =
    (* check that all ids are present *)
    let lbls = Hashtbl.create 8 in
    Array.iter (fun lbl -> Hashtbl.add lbls lbl.lbl_name ()) lbl_all;
    List.for_all (Hashtbl.mem lbls) ids
  in
  let mandatory_labels_are_present lbl_all =
    (* check that all mandatory labels are present *)
    let has_optional_labels = Array.exists label_is_optional lbl_all in
    if has_optional_labels then (
      let mandatory_lbls = ref 0 in
      lbl_all
      |> Array.iter (fun l ->
          if not (label_is_optional l) then incr mandatory_lbls);
      num_ids >= !mandatory_lbls)
    else num_ids = Array.length lbl_all
  in
  let checked = ref [] in
  let check lbl_all =
    match List.assq lbl_all !checked with
    | result -> result
    | exception Not_found ->
      let result =
        (check_ids lbl_all, (not closed) || mandatory_labels_are_present lbl_all)
      in
      checked := (lbl_all, result) :: !checked;
      result
  in
  fun labels ->
    let labels' =
      List.filter (fun (lbl, _) -> fst (check lbl.lbl_all)) labels
    in
    if labels' = [] then (false, labels)
    else
      let labels'' =
        List.filter (fun (lbl, _) -> snd (check lbl.lbl_all)) labels'
      in
      if labels'' = [] then (false, labels') else (true, labels'')

(* Only issue warnings once per record constructor/pattern *)
let disambiguate_record_elem_list loc closed env opath record_elem_list =
  let ids = List.map (fun {lid} -> Longident.last lid.txt) record_elem_list in
  let disambiguate_by_ids = disambiguate_label_by_ids closed ids in
  let w_amb = ref [] in
  let warn loc msg =
    let open Warnings in
    match msg with
    | Ambiguous_name ([s], l, _) -> w_amb := (s, l) :: !w_amb
    | _ -> Loc_report.prerr_warning loc msg
  in
  let process_label lid =
    (* Strategy for each field:
       * collect all the labels in scope for that name
       * if the type is known and principal, just eventually warn
         if the real label was not in scope
       * fail if there is no known type and no label found
       * otherwise use other fields to reduce the list of candidates
       * if there is no known type reduce it incrementally, so that
         there is still at least one candidate (for error message)
       * if the reduced list is valid, call Label.disambiguate
    *)
    let scope = Typetexp.find_all_labels env lid.loc lid.txt in
    if opath = None && scope = [] then Typetexp.unbound_label_error env lid;
    let ok, labels =
      match opath with
      | Some _ -> (true, scope) (* disambiguate only checks scope *)
      | _ -> disambiguate_by_ids scope
    in
    if ok then Label.disambiguate lid env opath labels ~warn ~scope
    else fst (List.hd labels)
    (* will fail later *)
  in
  let lbl_a_list =
    List.map
      (fun {lid; x; opt} -> (lid, process_label lid, x, opt))
      record_elem_list
  in
  (match List.rev !w_amb with
  | (_, types) :: _ as amb ->
    let paths =
      List.map (fun (_, lbl, _, _) -> Label.get_type_path lbl) lbl_a_list
    in
    let path = List.hd paths in
    if List.for_all (compare_type_path env path) (List.tl paths) then
      Loc_report.prerr_warning loc
        (Warnings.Ambiguous_name (List.map fst amb, types, true))
    else
      List.iter
        (fun (s, l) ->
          Loc_report.prerr_warning loc (Warnings.Ambiguous_name ([s], l, false)))
        amb
  | _ -> ());
  lbl_a_list

let rec find_record_qual = function
  | [] -> None
  | {lid = {txt = Longident.Ldot (modname, _)}} :: _ -> Some modname
  | _ :: rest -> find_record_qual rest

let map_fold_cont f xs k =
  List.fold_right
    (fun x k ys -> f x (fun y -> k (y :: ys)))
    xs
    (fun ys -> k (List.rev ys))
    []

let type_record_elem_list ?labels loc closed env type_lbl_a opath
    record_elem_list k =
  let lbl_a_list =
    match (record_elem_list, labels) with
    | {lid = {txt = Longident.Lident s}} :: _, Some labels
      when Hashtbl.mem labels s ->
      (* Special case for rebuilt syntax trees *)
      List.map
        (function
          | {lid; x = a; opt} -> (
            match lid.txt with
            | Longident.Lident s -> (lid, Hashtbl.find labels s, a, opt)
            | _ -> assert false))
        record_elem_list
    | _ ->
      let record_elem_list =
        match find_record_qual record_elem_list with
        | None -> record_elem_list
        | Some modname ->
          List.map
            (fun ({lid; x = a; opt} as el) ->
              match lid.txt with
              | Longident.Lident s ->
                {lid = {lid with txt = Longident.Ldot (modname, s)}; x = a; opt}
              | _ -> el)
            record_elem_list
      in
      disambiguate_record_elem_list loc closed env opath record_elem_list
  in
  (* Invariant: records are sorted in the typed tree *)
  let lbl_a_list =
    List.sort
      (fun (_, lbl1, _, _) (_, lbl2, _, _) -> compare lbl1.lbl_pos lbl2.lbl_pos)
      lbl_a_list
  in
  map_fold_cont type_lbl_a lbl_a_list k

(* Checks over the labels mentioned in a record pattern:
   no duplicate definitions (error); properly closed (warning) *)

let check_recordpat_labels ~get_jsx_component_error_info loc lbl_pat_list closed
    =
  match lbl_pat_list with
  | [] -> () (* should not happen *)
  | ((l : Longident.t loc), label1, _, _) :: _ ->
    let all = label1.lbl_all in
    let defined = Array.make (Array.length all) false in
    let check_defined (_, label, _, _) =
      if defined.(label.lbl_pos) then
        raise
          (Error
             ( l.loc,
               Env.empty,
               Label_multiply_defined
                 {
                   label = label.lbl_name;
                   jsx_component_info = get_jsx_component_error_info ();
                 } ))
      else defined.(label.lbl_pos) <- true
    in
    List.iter check_defined lbl_pat_list;
    if
      closed = Closed
      && Warnings.is_active (Warnings.Non_closed_record_pattern "")
    then (
      let undefined = ref [] in
      for i = 0 to Array.length all - 1 do
        if not defined.(i) then undefined := all.(i).lbl_name :: !undefined
      done;
      if !undefined <> [] then
        let u = String.concat ", " (List.rev !undefined) in
        Loc_report.prerr_warning loc (Warnings.Non_closed_record_pattern u))

(* Constructors *)

module Constructor = Name_choice (struct
  type t = constructor_description
  let type_kind = "variant"
  let get_name cstr = cstr.cstr_name
  let get_type cstr = cstr.cstr_res

  let get_descrs = fst
  let unbound_name_error = Typetexp.unbound_constructor_error
end)

(* unification of a type with a tconstr with
   freshly created arguments *)
let unify_head_only loc env ty constr =
  let _, ty_res = instance_constructor constr in
  match (repr ty_res).desc with
  | Tconstr (p, args, m) ->
    ty_res.desc <- Tconstr (p, List.map (fun _ -> newvar ()) args, m);
    enforce_constraints env ty_res;
    unify_pat_types loc env ty_res ty
  | _ -> assert false

(* Typing of patterns *)

(* Remember current state for backtracking.
   No variable information, as we only backtrack on
   patterns without variables (cf. assert statements). *)
type state = {snapshot: Btype.snapshot; levels: Ctype.levels; env: Env.t}
let save_state env =
  {snapshot = Btype.snapshot (); levels = Ctype.save_levels (); env = !env}
let set_state s env =
  Btype.backtrack s.snapshot;
  Ctype.set_levels s.levels;
  env := s.env

(* type_pat does not generate local constraints inside or patterns *)
type type_pat_mode =
  | Normal
  | Splitting_or (* splitting an or-pattern *)
  | Inside_or (* inside a non-split or-pattern *)
  | Split_or (* always split or-patterns *)

exception Need_backtrack

(* The parser preserves syntactic arguments for printing. Resolve their semantic
   grouping only after constructor disambiguation, retaining the historical
   equivalence of C(a, b) and C((a, b)), including for legacy PPX output. *)
let normalize_constructor_expr_args ~arity {Location.txt = sargs; loc} =
  match sargs with
  | [{pexp_desc = Pexp_tuple args}] when arity > 1 -> args
  | _ :: _ :: _ when arity = 1 -> [Ast_helper.Exp.tuple ~loc sargs]
  | sargs -> sargs

let normalize_constructor_pat_args ~arity {Location.txt = sargs; loc} =
  match sargs with
  | [{ppat_desc = Ppat_tuple args}] when arity > 1 -> args
  | _ :: _ :: _ when arity = 1 -> [Ast_helper.Pat.tuple ~loc sargs]
  | sargs -> sargs

(* A constructor of a counter-example rebuilt by [Parmatch.Conv] *)
let is_from_parmatch (pat : Parsetree.pattern) =
  match pat.ppat_desc with
  | Ppat_construct ({txt = Lident s}, _) ->
    String.length s >= 2 && s.[0] = '#' && s.[1] = '$'
  | _ -> false

(* The pattern of an optional field: [Some(pat)] *)
let wrap_some (pat : Parsetree.pattern) =
  let lid = mknoloc Longident.(Ldot (Lident "*predef*", "Some")) in
  Ast_helper.Pat.construct ~loc:pat.ppat_loc lid
    (Location.mkloc [pat] pat.ppat_loc)

(* type_pat propagates the expected type as well as maps for
   constructors and labels.
   Unification may update the typing environment. *)
(* constrs <> None => called from parmatch: backtrack on or-patterns
   explode > 0 => explode Ppat_any for gadts *)
let rec type_pat ~constrs ~labels ~no_existentials ~mode ~explode ~env sp
    expected_ty k =
  Builtin_attributes.warning_scope sp.ppat_attributes (fun () ->
      type_pat_aux ~constrs ~labels ~no_existentials ~mode ~explode ~env sp
        expected_ty k)

and type_pat_aux ~constrs ~labels ~no_existentials ~mode ~explode ~env sp
    expected_ty k =
  let sp = maybe_expand_variant_spread_in_pattern sp env expected_ty in
  let mode' = if mode = Splitting_or then Normal else mode in
  let type_pat ?(constrs = constrs) ?(labels = labels) ?(mode = mode')
      ?(explode = explode) =
    type_pat ~constrs ~labels ~no_existentials ~mode ~explode ~env
  in
  let loc = sp.ppat_loc in
  let rp k x : pattern = if constrs = None then k (rp x) else k x in
  match sp.ppat_desc with
  | Ppat_any ->
    let k' d =
      rp k
        {
          pat_desc = d;
          pat_loc = loc;
          pat_extra = [];
          pat_type = expected_ty;
          pat_attributes = sp.ppat_attributes;
          pat_env = !env;
        }
    in
    if explode > 0 then
      let sp, constrs, labels = Parmatch.ppat_of_type !env expected_ty in
      if sp.ppat_desc = Parsetree.Ppat_any then k' Tpat_any
      else if mode = Inside_or then raise Need_backtrack
      else
        let explode =
          match sp.ppat_desc with
          | Parsetree.Ppat_or _ -> explode - 5
          | _ -> explode - 1
        in
        type_pat ~constrs:(Some constrs) ~labels:(Some labels) ~explode sp
          expected_ty k
    else k' Tpat_any
  | Ppat_var name ->
    let id =
      (* PR#7330 *)
      if name.txt = "*extension*" then Ident.create name.txt
      else enter_variable loc name expected_ty
    in
    rp k
      {
        pat_desc = Tpat_var (id, name);
        pat_loc = loc;
        pat_extra = [];
        pat_type = expected_ty;
        pat_attributes = sp.ppat_attributes;
        pat_env = !env;
      }
  | Ppat_unpack name ->
    assert (constrs = None);
    let id = enter_variable loc name expected_ty ~is_module:true in
    rp k
      {
        pat_desc = Tpat_var (id, name);
        pat_loc = sp.ppat_loc;
        pat_extra = [(Tpat_unpack, loc, sp.ppat_attributes)];
        pat_type = expected_ty;
        pat_attributes = [];
        pat_env = !env;
      }
  | Ppat_constraint
      ( {ppat_desc = Ppat_var name; ppat_loc = lloc},
        ({ptyp_desc = Ptyp_poly _} as sty) ) -> (
    (* explicitly polymorphic type *)
    assert (constrs = None);
    let cty, force = Typetexp.transl_simple_type_delayed !env sty in
    let ty = cty.ctyp_type in
    unify_pat_types lloc !env ty expected_ty;
    pattern_force_ref () := force :: !(pattern_force_ref ());
    match ty.desc with
    | Tpoly (body, tyl) ->
      begin_def ();
      let _, ty' = instance_poly ~keep_names:true ~fixed:false tyl body in
      end_def ();
      generalize ty';
      let id = enter_variable lloc name ty' in
      rp k
        {
          pat_desc = Tpat_var (id, name);
          pat_loc = lloc;
          pat_extra = [(Tpat_constraint cty, loc, sp.ppat_attributes)];
          pat_type = ty;
          pat_attributes = [];
          pat_env = !env;
        }
    | _ -> assert false)
  | Ppat_alias (sq, name) ->
    let override_type_from_variant_spread, sq =
      match sq with
      | {ppat_desc = Ppat_variant_spread _} -> (
        match build_ppat_or_for_variant_spread sq env expected_ty with
        | Some (p, ty) -> (Some ty, p)
        | None -> (None, sq))
      | _ -> (None, sq)
    in
    assert (constrs = None);
    type_pat sq expected_ty (fun q ->
        begin_def ();
        let ty_var =
          match override_type_from_variant_spread with
          | Some ty -> ty
          | None -> build_as_type !env q
        in
        end_def ();
        generalize ty_var;
        let id = enter_variable ~is_as_variable:true loc name ty_var in
        rp k
          {
            pat_desc = Tpat_alias (q, id, name);
            pat_loc = loc;
            pat_extra = [];
            pat_type = q.pat_type;
            pat_attributes = sp.ppat_attributes;
            pat_env = !env;
          })
  | Ppat_constant cst ->
    let cst = constant_or_raise !env loc cst in
    unify_pat_types loc !env (type_constant cst) expected_ty;
    rp k
      {
        pat_desc = Tpat_constant cst;
        pat_loc = loc;
        pat_extra = [];
        pat_type = expected_ty;
        pat_attributes = sp.ppat_attributes;
        pat_env = !env;
      }
  | Ppat_interval (c1, c2) -> (
    (* [char] is an alias of [int], so bounds may mix both *)
    let bound c =
      match constant_or_raise !env loc c with
      | (Const_int i | Const_char i) as c -> Some (i, c)
      | Const_string _ | Const_float _ | Const_bigint _ -> None
    in
    match (bound c1, bound c2) with
    | Some b1, Some b2 ->
      let (i1, lo), (i2, hi) =
        if fst b1 <= fst b2 then (b1, b2) else (b2, b1)
      in
      let ty =
        match (lo, hi) with
        | Const_char _, Const_char _ -> type_constant lo
        | _ -> instance_def (Predef.type_int ())
      in
      unify_pat_types loc !env ty expected_ty;
      rp k
        {
          pat_desc =
            (if i1 = i2 then Tpat_constant lo else Tpat_interval (lo, hi));
          pat_loc = loc;
          pat_extra = [];
          pat_type = expected_ty;
          pat_attributes = sp.ppat_attributes;
          pat_env = !env;
        }
    | _ -> raise (Error (loc, !env, Invalid_interval)))
  | Ppat_tuple spl ->
    assert (List.length spl >= 2);
    let spl_ann = List.map (fun p -> (p, newvar ())) spl in
    let ty = newty (Ttuple (List.map snd spl_ann)) in
    unify_pat_types loc !env ty expected_ty;
    map_fold_cont
      (fun (p, t) -> type_pat p t)
      spl_ann
      (fun pl ->
        rp k
          {
            pat_desc = Tpat_tuple pl;
            pat_loc = loc;
            pat_extra = [];
            pat_type = expected_ty;
            pat_attributes = sp.ppat_attributes;
            pat_env = !env;
          })
  | Ppat_construct (lid, sargs) ->
    let opath =
      try
        let p0, p, _ = extract_concrete_variant !env expected_ty in
        Some (p0, p)
      with Not_found -> None
    in
    let candidates =
      match (lid.txt, constrs) with
      | Longident.Lident s, Some constrs when Hashtbl.mem constrs s ->
        [(Hashtbl.find constrs s, fun () -> ())]
      | _ -> Typetexp.find_all_constructors !env lid.loc lid.txt
    in
    let check_lk tpath constr =
      if constr.cstr_generalized then
        raise
          (Error
             (lid.loc, !env, Unqualified_gadt_pattern (tpath, constr.cstr_name)))
    in
    let constr =
      wrap_disambiguate "This variant pattern is expected to have" expected_ty
        (Constructor.disambiguate lid !env opath ~check_lk)
        candidates
    in
    if constr.cstr_generalized && constrs <> None && mode = Inside_or then
      raise Need_backtrack;
    Env.mark_constructor Env.Pattern !env (Longident.last lid.txt) constr;
    Builtin_attributes.check_deprecated loc constr.cstr_attributes
      constr.cstr_name;
    if no_existentials && constr.cstr_existentials <> [] then
      raise (Error (loc, !env, Unexpected_existential));
    (* if constructor is gadt, we must verify that the expected type has the
       correct head *)
    if constr.cstr_generalized then unify_head_only loc !env expected_ty constr;
    let sargs =
      match normalize_constructor_pat_args ~arity:constr.cstr_arity sargs with
      | [({ppat_desc = Ppat_any} as sp)] when constr.cstr_arity <> 1 ->
        if constr.cstr_arity = 0 then
          Loc_report.prerr_warning sp.ppat_loc
            Warnings.Wildcard_arg_to_constant_constr;
        List.init constr.cstr_arity (Fun.const sp)
      | sargs -> sargs
    in
    (match sargs with
    | [({ppat_desc = Ppat_constant _} as sp)]
      when Builtin_attributes.warn_on_literal_pattern constr.cstr_attributes ->
      Loc_report.prerr_warning sp.ppat_loc Warnings.Fragile_literal_pattern
    | _ -> ());
    if List.length sargs <> constr.cstr_arity then
      raise
        (Error
           ( loc,
             !env,
             Constructor_arity_mismatch
               {
                 name = lid.txt;
                 constuctor = constr;
                 expected = constr.cstr_arity;
                 provided = List.length sargs;
               } ));
    let ty_args, ty_res =
      instance_constructor ~in_pattern:(env, get_newtype_level ()) constr
    in
    (* PR#7214: do not use gadt unification for toplevel lets *)
    if (not constr.cstr_generalized) || mode = Inside_or || no_existentials then
      unify_pat_types loc !env ty_res expected_ty
    else unify_pat_types_gadt loc env ty_res expected_ty;

    let rec check_non_escaping p =
      match p.ppat_desc with
      | Ppat_or (p1, p2) ->
        check_non_escaping p1;
        check_non_escaping p2
      | Ppat_alias (p, _) -> check_non_escaping p
      | Ppat_constraint _ ->
        raise (Error (p.ppat_loc, !env, Inlined_record_escape))
      | _ -> ()
    in
    if constr.cstr_inlined <> None then List.iter check_non_escaping sargs;

    map_fold_cont
      (fun (p, t) -> type_pat p t)
      (List.combine sargs ty_args)
      (fun args ->
        rp k
          {
            pat_desc = Tpat_construct (lid, constr, args);
            pat_loc = loc;
            pat_extra = [];
            pat_type = expected_ty;
            pat_attributes = sp.ppat_attributes;
            pat_env = !env;
          })
  | Ppat_variant (name, {txt = sargs; loc = args_loc}) -> (
    let l = String_literal.string_semantic name in
    check_polyvar_name !env loc l;
    let sarg =
      match sargs with
      | [] -> None
      | [sarg] -> Some sarg
      | sargs -> Some (Ast_helper.Pat.tuple ~loc:args_loc sargs)
    in
    let arg_type =
      match sarg with
      | None -> []
      | Some _ -> [newvar ()]
    in
    let row =
      {
        row_fields = [(l, Reither (sarg = None, arg_type, true, ref None))];
        row_closed = false;
        row_more = newvar ();
        row_fixed = false;
        row_name = None;
      }
    in
    (* PR#7404: allow some_other_tag blindly, as it would not unify with
       the abstract row variable *)
    if l = Parmatch.some_other_tag then assert (constrs <> None)
    else unify_pat_types loc !env (newty (Tvariant row)) expected_ty;
    let k arg =
      rp k
        {
          pat_desc = Tpat_variant (l, arg, ref {row with row_more = newvar ()});
          pat_loc = loc;
          pat_extra = [];
          pat_type = expected_ty;
          pat_attributes = sp.ppat_attributes;
          pat_env = !env;
        }
    in
    (* PR#6235: propagate type information *)
    match (sarg, arg_type) with
    | Some p, [ty] -> type_pat p ty (fun p -> k (Some p))
    | _ -> k None)
  | Ppat_dict entries ->
    (* An entry matches its key's value as an option, [None] when the key is
       absent, like an optional record field *)
    let seen = Hashtbl.create 7 in
    List.iter
      (fun {pdp_key = {txt; loc}} ->
        let key = String_literal.string_semantic txt in
        if Hashtbl.mem seen key then
          raise
            (Error
               ( loc,
                 !env,
                 Dict_key_multiply_defined (String_literal.string_source txt) ))
        else Hashtbl.add seen key ())
      entries;
    let ty_value = newvar () in
    let ty_option =
      newty (Tconstr (Predef.path_option, [ty_value], ref Mnil))
    in
    let type_entry {pdp_key; pdp_pattern; pdp_optional} k =
      let sarg =
        if pdp_optional || is_from_parmatch pdp_pattern then pdp_pattern
        else wrap_some pdp_pattern
      in
      type_pat sarg ty_option (fun tdp_pattern ->
          k
            {
              tdp_key =
                {pdp_key with txt = String_literal.string_semantic pdp_key.txt};
              tdp_pattern;
              tdp_optional = pdp_optional;
            })
    in
    map_fold_cont type_entry entries (fun entries ->
        unify_pat_types loc !env
          (newty (Tconstr (Predef.path_dict, [ty_value], ref Mnil)))
          expected_ty;
        rp k
          {
            pat_desc = Tpat_dict entries;
            pat_loc = loc;
            pat_extra = [];
            pat_type = expected_ty;
            pat_attributes = sp.ppat_attributes;
            pat_env = !env;
          })
  | Ppat_record (lid_sp_list, closed, rest) ->
    check_no_record_syntax_on_dict !env loc expected_ty lid_sp_list;
    let opath, record_ty =
      try
        let p0, p, _, _ = extract_concrete_record !env expected_ty in
        (Some (p0, p), expected_ty)
      with Not_found -> (None, newvar ())
    in
    let get_jsx_component_error_info =
      get_jsx_component_error_info ~extract_concrete_typedecl opath !env
        record_ty
    in
    let process_optional_label (ld, pat, optional) =
      let exp_optional_attr =
        check_optional_attr !env ld optional pat.ppat_loc
      in
      if
        label_is_optional ld && (not exp_optional_attr)
        && not (is_from_parmatch pat)
      then wrap_some pat
      else pat
    in
    let type_label_pat (label_lid, label, sarg, opt) k =
      let sarg = process_optional_label (label, sarg, opt) in
      begin_def ();
      let vars, ty_arg, ty_res = instance_label false label in
      if vars = [] then end_def ();
      unify_pat_types loc !env ty_res record_ty;
      type_pat sarg ty_arg (fun arg ->
          if vars <> [] then (
            end_def ();
            generalize ty_arg;
            List.iter generalize vars;
            let instantiated tv =
              let tv = expand_head !env tv in
              (not (is_Tvar tv)) || tv.level <> generic_level
            in
            if List.exists instantiated vars then
              raise
                (Error (label_lid.loc, !env, Polymorphic_label label_lid.txt)));
          k (label_lid, label, arg, opt))
    in
    let k' k lbl_pat_list =
      (* When there's a rest pattern, use Open to suppress missing-field warnings *)
      let effective_closed =
        match rest with
        | Some _ -> Asttypes.Open
        | None -> closed
      in
      check_recordpat_labels ~get_jsx_component_error_info loc lbl_pat_list
        effective_closed;
      unify_pat_types loc !env record_ty expected_ty;
      let typed_rest =
        match rest with
        | None -> None
        | Some rest -> (
          let check_not_private loc ty decl =
            if decl.type_private = Private then
              raise (Error (loc, !env, Private_type ty))
          in
          try
            Some
              (Typecore_record_rest.type_record_pat_rest ~env:!env
                 ~pattern_force:(pattern_force_ref ()) ~loc ~record_ty
                 ~lbl_pat_list ~rest
                 ~enter_variable:(fun loc name ty -> enter_variable loc name ty)
                 ~unify_pat_types ~check_not_private)
          with Typecore_record_rest.Error (loc, env, err) ->
            raise (Error (loc, env, Record_rest err)))
      in
      rp k
        {
          pat_desc = Tpat_record (lbl_pat_list, closed, typed_rest);
          pat_loc = loc;
          pat_extra = [];
          pat_type = expected_ty;
          pat_attributes = sp.ppat_attributes;
          pat_env = !env;
        }
    in
    if constrs = None then
      k
        (wrap_disambiguate "This record pattern is expected to have" expected_ty
           (type_record_elem_list ?labels loc false !env type_label_pat opath
              lid_sp_list)
           (k' (fun x -> x)))
    else
      type_record_elem_list ?labels loc false !env type_label_pat opath
        lid_sp_list (k' k)
  | Ppat_array spl ->
    let ty_elt = newvar () in
    unify_pat_types loc !env
      (instance_def (Predef.type_array ty_elt))
      expected_ty;
    let spl_ann = List.map (fun p -> (p, newvar ())) spl in
    map_fold_cont
      (fun (p, _) -> type_pat p ty_elt)
      spl_ann
      (fun pl ->
        rp k
          {
            pat_desc = Tpat_array pl;
            pat_loc = loc;
            pat_extra = [];
            pat_type = expected_ty;
            pat_attributes = sp.ppat_attributes;
            pat_env = !env;
          })
  | Ppat_or (sp1, sp2) -> (
    let state = save_state env in
    match
      if mode = Split_or || mode = Splitting_or then raise Need_backtrack;
      let initial_pattern_variables = !(pattern_variables_ref ()) in
      let initial_module_variables = !(module_variables_ref ()) in
      let p1 =
        try Some (type_pat ~mode:Inside_or sp1 expected_ty (fun x -> x))
        with Need_backtrack -> None
      in
      let p1_variables = !(pattern_variables_ref ()) in
      let p1_module_variables = !(module_variables_ref ()) in
      pattern_variables_ref () := initial_pattern_variables;
      module_variables_ref () := initial_module_variables;
      let p2 =
        try Some (type_pat ~mode:Inside_or sp2 expected_ty (fun x -> x))
        with Need_backtrack -> None
      in
      let p2_variables = !(pattern_variables_ref ()) in
      match (p1, p2) with
      | None, None -> raise Need_backtrack
      | Some p, None | None, Some p -> p (* no variables in this case *)
      | Some p1, Some p2 ->
        let alpha_env =
          enter_orpat_variables loc !env p1_variables p2_variables
        in
        pattern_variables_ref () := p1_variables;
        module_variables_ref () := p1_module_variables;
        (* Without variables there is nothing to rename. Skipping the copy
           keeps nested or-patterns, e.g. expanded character ranges, linear. *)
        let p2 = if alpha_env = [] then p2 else alpha_pat alpha_env p2 in
        {
          pat_desc = Tpat_or (p1, p2, None);
          pat_loc = loc;
          pat_extra = [];
          pat_type = expected_ty;
          pat_attributes = sp.ppat_attributes;
          pat_env = !env;
        }
    with
    | p -> rp k p
    | exception Need_backtrack when mode <> Inside_or -> (
      assert (constrs <> None);
      set_state state env;
      let mode = if mode = Split_or then mode else Splitting_or in
      try type_pat ~mode sp1 expected_ty k
      with Error _ ->
        set_state state env;
        type_pat ~mode sp2 expected_ty k))
  | Ppat_constraint (sp, sty) ->
    (* Separate when not already separated by !principal *)
    let separate = true in
    if separate then begin_def ();
    let cty, force = Typetexp.transl_simple_type_delayed !env sty in
    let ty = cty.ctyp_type in
    let ty, expected_ty' =
      if separate then (
        end_def ();
        generalize_structure ty;
        (instance !env ty, instance !env ty))
      else (ty, ty)
    in
    unify_pat_types loc !env ty expected_ty;
    type_pat sp expected_ty' (fun p ->
        pattern_force_ref () := force :: !(pattern_force_ref ());
        let extra = (Tpat_constraint cty, loc, sp.ppat_attributes) in
        let p =
          if not separate then p
          else
            match p.pat_desc with
            | Tpat_var (id, s) ->
              {
                p with
                pat_type = ty;
                pat_desc =
                  Tpat_alias
                    ({p with pat_desc = Tpat_any; pat_attributes = []}, id, s);
                pat_extra = [extra];
              }
            | _ -> {p with pat_type = ty; pat_extra = extra :: p.pat_extra}
        in
        k p)
  (* [Ppat_variant_spread] is expanded above, except for a variant without
     constructors, which is typed (and rejected) like [#...t] *)
  | Ppat_type lid | Ppat_variant_spread lid ->
    let path, p, ty = build_or_pat !env loc lid in
    unify_pat_types loc !env ty expected_ty;
    k
      {
        p with
        pat_extra =
          (Tpat_type (path, lid), loc, sp.ppat_attributes) :: p.pat_extra;
      }
  | Ppat_exception _ ->
    raise (Error (loc, !env, Exception_pattern_below_toplevel))
  | Ppat_extension ext ->
    raise (Error_forward (Builtin_attributes.error_of_extension ext))

let type_pat ?(allow_existentials = false) ?constrs ?labels ?(mode = Normal)
    ?(explode = 0) ?(lev = get_current_level ()) env sp expected_ty =
  newtype_level_ref () := Some lev;
  try
    let r =
      type_pat ~no_existentials:(not allow_existentials) ~constrs ~labels ~mode
        ~explode ~env sp expected_ty (fun x -> x)
    in
    iter_pattern (fun p -> p.pat_env <- !env) r;
    newtype_level_ref () := None;
    r
  with e ->
    newtype_level_ref () := None;
    raise e

(* this function is passed to Parmatch.check_partial_gadt and
   Parmatch.check_unused to type check gadt nonexhaustiveness *)
let partial_pred ~lev ?mode ~explode env expected_ty constrs labels p =
  let env = ref env in
  let state = save_state env in
  try
    reset_pattern true;
    let typed_p =
      Ctype.with_passive_variants
        (type_pat ~allow_existentials:true ~lev ~constrs ~labels ?mode ~explode
           env p)
        expected_ty
    in
    set_state state env;
    (* types are invalidated but we don't need them here *)
    Some typed_p
  with Error _ ->
    set_state state env;
    None

let check_partial ?(lev = get_current_level ()) ?partial_match_warning_hint env
    expected_ty loc cases =
  let explode =
    match cases with
    | [_] -> 5
    | _ -> 0
  in
  Parmatch.check_partial_gadt ?partial_match_warning_hint
    (partial_pred ~lev ~explode env expected_ty)
    loc cases

let check_unused ~lev env expected_ty cases =
  Parmatch.check_unused
    (fun constrs labels spat ->
      partial_pred ~lev ~mode:Split_or ~explode:5 env expected_ty constrs labels
        spat)
    cases

let add_pattern_variables ?check ?check_as env =
  let pv = get_ref (pattern_variables_ref ()) in
  ( List.fold_right
      (fun (id, ty, _name, loc, as_var) env ->
        let check = if as_var then check_as else check in
        Env.add_value ?check id
          {
            val_type = ty;
            val_kind = Val_reg;
            Types.val_loc = loc;
            val_attributes = [];
            val_throws = [];
          }
          env)
      pv env,
    get_ref (module_variables_ref ()) )

let type_pattern ~lev env spat expected_ty =
  reset_pattern true;
  let new_env = ref env in
  let pat = type_pat ~allow_existentials:true ~lev new_env spat expected_ty in
  (* The unused-variable checks are set up here, after [type_pat] has left
     the pattern's warning scope: enter it again so that [@warning] on the
     pattern covers its variables. *)
  let new_env, unpacks =
    Builtin_attributes.replay_warning_scope spat.ppat_attributes (fun () ->
        add_pattern_variables !new_env
          ~check:(fun s -> Warnings.Unused_var_strict s)
          ~check_as:(fun s -> Warnings.Unused_var s))
  in
  (pat, new_env, get_ref (pattern_force_ref ()), unpacks)

let type_pattern_list env spatl expected_tys allow =
  reset_pattern allow;
  let new_env = ref env in
  let type_pat (attrs, pat) ty =
    Builtin_attributes.replay_warning_scope attrs (fun () ->
        type_pat new_env pat ty)
  in
  let patl = List.map2 type_pat spatl expected_tys in
  let new_env, unpacks = add_pattern_variables !new_env in
  (patl, new_env, get_ref (pattern_force_ref ()), unpacks)

let rec final_subexpression sexp =
  match sexp.pexp_desc with
  | Pexp_braces {expr = e} -> final_subexpression e
  | Pexp_let (_, _, e)
  | Pexp_sequence (_, e)
  | Pexp_try (e, _, _)
  | Pexp_ifthenelse (_, e, _)
  | Pexp_ternary (_, e, _)
  | Pexp_match (_, {pc_rhs = e} :: _) ->
    final_subexpression e
  | _ -> sexp

(* Generalization criterion for expressions *)

let is_component_identity = function
  | Texp_ident
      (_, _, {val_kind = Val_prim {Primitive.prim_name = "%component_identity"}})
    ->
    true
  | _ -> false

let is_identity_coercion = function
  | Texp_ident
      ( _,
        _,
        {
          val_kind =
            Val_prim {Primitive.prim_name = "%identity" | "%component_identity"};
        } ) ->
    true
  | _ -> false

let rec is_nonexpansive exp =
  match exp.exp_desc with
  | Texp_ident (_, _, _) -> true
  | Texp_constant _ -> true
  | Texp_raw {is_function = true} -> true
  | Texp_template {values = []} -> true
  | Texp_let (_rec_flag, pat_exp_list, body) ->
    List.for_all (fun vb -> is_nonexpansive vb.vb_expr) pat_exp_list
    && is_nonexpansive body
  | Texp_function _ -> true
  (* `%component_identity` is a typed no-op coercion that lets generated
     component wrappers keep the same generalization behavior as their
     underlying function values. This preserves polymorphic props for
     components such as:

       @react.component
       let make = (~x) =>
         switch x {
         | #a => React.string("A")
         | #b => React.string("B")
         | _ => React.string("other")
         }

     The JSX transform emits a function value and then coerces it through
     `React.component`, whose implementation is `%component_identity`. Since no
     runtime computation happens beyond evaluating the argument, the application
     is non-expansive exactly when all supplied arguments are non-expansive. *)
  | Texp_apply {funct = {exp_desc}; args; _} when is_component_identity exp_desc
    ->
    List.for_all is_nonexpansive_opt (List.map snd args)
  | Texp_apply {partial = true; funct; args} ->
    (* A partial application (`foo(args, ...)`) evaluates its callee and
       supplied arguments once, when it is created, and the resulting function
       shares them, so it is nonexpansive only when they are. *)
    is_nonexpansive funct
    && List.for_all is_nonexpansive_opt (List.map snd args)
  | Texp_apply {funct = e; args = (_, None) :: el} ->
    is_nonexpansive e && List.for_all is_nonexpansive_opt (List.map snd el)
  | Texp_match (e, cases, [], _) ->
    is_nonexpansive e
    && List.for_all
         (fun {c_lhs = _; c_guard; c_rhs} ->
           is_nonexpansive_opt c_guard && is_nonexpansive c_rhs)
         cases
  | Texp_tuple el -> List.for_all is_nonexpansive el
  | Texp_construct (_, _, el) -> List.for_all is_nonexpansive el
  | Texp_variant (_, arg) -> is_nonexpansive_opt arg
  | Texp_record {fields; extended_expression} -> (
    Array.for_all (fun (_, _, exp) -> is_nonexpansive exp) fields
    && is_nonexpansive_opt extended_expression
    &&
    (* The literal allocates every field of the record: written, copied from
       the spread, or left out *)
    match fields with
    | [||] -> (
      (* [{}] has no field to find the record's labels through *)
      match extract_concrete_record exp.exp_env exp.exp_type with
      | _, _, decls, _ ->
        List.for_all
          (fun (ld : Types.label_declaration) -> ld.ld_mutable = Immutable)
          decls
      | exception Not_found -> false)
    | _ ->
      let lbl, _, _ = fields.(0) in
      Array.for_all (fun lbl -> lbl.lbl_mut = Immutable) lbl.lbl_all)
  | Texp_field (exp, _, _) -> is_nonexpansive exp
  | Texp_array [] -> false
  | Texp_ifthenelse (_cond, ifso, ifnot) ->
    is_nonexpansive ifso && is_nonexpansive_opt ifnot
  | Texp_sequence (_e1, e2) -> is_nonexpansive e2 (* PR#4354 *)
  (* Note: nonexpansive only means no _observable_ side effects *)
  | Texp_letmodule (_, _, mexp, e) ->
    is_nonexpansive_mod mexp && is_nonexpansive e
  | Texp_pack mexp -> is_nonexpansive_mod mexp
  (* Computations which raise exceptions are nonexpansive, since (raise e) is equivalent
     to (raise e; diverge), and a nonexpansive "diverge" can be produced using lazy values
     or the relaxed value restriction. See GPR#1142 *)
  | Texp_assert exp -> is_nonexpansive exp
  | Texp_apply
      {
        funct =
          {
            exp_desc =
              Texp_ident
                (_, _, {val_kind = Val_prim {Primitive.prim_name = "%raise"}});
          };
        args = [(Nolabel, Some e)];
      } ->
    is_nonexpansive e
  | _ -> false

and is_nonexpansive_mod mexp =
  match mexp.mod_desc with
  | Tmod_ident _ -> true
  | Tmod_functor _ -> true
  | Tmod_unpack (e, _) -> is_nonexpansive e
  | Tmod_constraint (m, _, _, _) -> is_nonexpansive_mod m
  | Tmod_structure str ->
    List.for_all
      (fun item ->
        match item.str_desc with
        | Tstr_eval _ | Tstr_primitive _ | Tstr_type _ | Tstr_modtype _
        | Tstr_open _ ->
          true
        | Tstr_value (_, pat_exp_list) ->
          List.for_all (fun vb -> is_nonexpansive vb.vb_expr) pat_exp_list
        | Tstr_module {mb_expr = m; _} | Tstr_include {incl_mod = m; _} ->
          is_nonexpansive_mod m
        | Tstr_recmodule id_mod_list ->
          List.for_all
            (fun {mb_expr = m; _} -> is_nonexpansive_mod m)
            id_mod_list
        | Tstr_exception {ext_kind = Text_decl _} ->
          false (* true would be unsound *)
        | Tstr_exception {ext_kind = Text_rebind _} -> true
        | Tstr_typext te ->
          List.for_all
            (function
              | {ext_kind = Text_decl _} -> false
              | {ext_kind = Text_rebind _} -> true)
            te.tyext_constructors
        | Tstr_attribute _ -> true)
      str.str_items
  | Tmod_apply _ -> false

and is_nonexpansive_opt = function
  | None -> true
  | Some e -> is_nonexpansive e

(* The names of the modules that [pat] unpacks, added to [names] *)
let add_unpacked_modules pat names =
  let names = ref names in
  let pat_iter (iter : Ast_iterator.iterator) (p : Parsetree.pattern) =
    (match p.ppat_desc with
    | Ppat_unpack {txt} -> names := txt :: !names
    | _ -> ());
    Ast_iterator.default_iterator.pat iter p
  in
  let iter = {Ast_iterator.default_iterator with pat = pat_iter} in
  iter.pat iter pat;
  !names

(* Approximate the type of an expression, for better recursion.

   [env] lacks what the expression itself binds. [local_names] are the types
   and modules among that, as in [(type a, module(M: S), x: a): M.t => ...],
   and the type parameters of its binding, as in [let rec f: type a. ...]. A
   type that uses one is unknown here, even if [env] has another type or
   module of that name. *)

let rec approx_type ~local_names env sty =
  match sty.ptyp_desc with
  | Ptyp_arrow {params; ret = sty} ->
    newty
      (Tarrow
         ( List.map
             (fun (arg : Parsetree.arg) ->
               let p =
                 match arg with
                 | Parg_type {lbl} | Parg_fixed {lbl} -> lbl
               in
               {
                 Types.lbl = p;
                 typ =
                   (if is_optional p then type_option (newvar ()) else newvar ());
               })
             params,
           approx_type ~local_names env sty ))
  | Ptyp_tuple args ->
    newty (Ttuple (List.map (approx_type ~local_names env) args))
  | Ptyp_constr (lid, _)
    when List.mem (List.hd (Longident.flatten lid.txt)) local_names ->
    newvar ()
  | Ptyp_constr (lid, ctl) -> (
    try
      let path = Env.lookup_type lid.txt env in
      let decl = Env.find_type path env in
      if List.length ctl <> decl.type_arity then raise Not_found;
      let tyl = List.map (approx_type ~local_names env) ctl in
      newconstr path tyl
    with Not_found -> newvar ())
  | Ptyp_poly (_, sty) -> approx_type ~local_names env sty
  | _ -> newvar ()

let rec type_approx ~local_names env sexp =
  match sexp.pexp_desc with
  | Pexp_braces {expr = e} -> type_approx ~local_names env e
  | Pexp_let (_, bindings, e) ->
    let local_names =
      List.fold_right
        (fun {pvb_pat} -> add_unpacked_modules pvb_pat)
        bindings local_names
    in
    type_approx ~local_names env e
  | Pexp_fun {newtypes; params; body; async} ->
    let local_names =
      List.fold_right
        (fun {p_pat} -> add_unpacked_modules p_pat)
        params
        (List.map (fun ({txt}, _) -> txt) newtypes @ local_names)
    in
    let ty_body = type_approx ~local_names env body in
    newty
      (Tarrow
         ( List.map
             (fun {p_lbl} ->
               {
                 Types.lbl = p_lbl;
                 typ =
                   (if is_optional p_lbl then type_option (newvar ())
                    else newvar ());
               })
             params,
           if async then type_promise ty_body else ty_body ))
  | Pexp_match (_, {pc_lhs; pc_rhs = e} :: _) ->
    let local_names = add_unpacked_modules pc_lhs local_names in
    type_approx ~local_names env e
  | Pexp_try (e, _, _) -> type_approx ~local_names env e
  | Pexp_tuple l -> newty (Ttuple (List.map (type_approx ~local_names env) l))
  | Pexp_ifthenelse (_, e, _) -> type_approx ~local_names env e
  | Pexp_ternary (_, e, _) -> type_approx ~local_names env e
  | Pexp_sequence (_, e) -> type_approx ~local_names env e
  | Pexp_constraint (e, sty) ->
    let ty = type_approx ~local_names env e in
    let ty1 = approx_type ~local_names env sty in
    (try unify env ty ty1
     with Unify trace ->
       raise
         (Error (sexp.pexp_loc, env, Expr_type_clash {trace; context = None})));
    ty1
  | Pexp_coerce (e, sty2) ->
    let approx_ty_opt = function
      | None -> newvar ()
      | Some sty -> approx_type ~local_names env sty
    in
    let ty = type_approx ~local_names env e
    and ty1 = approx_ty_opt None
    and ty2 = approx_type ~local_names env sty2 in
    (try unify env ty ty1
     with Unify trace ->
       raise
         (Error (sexp.pexp_loc, env, Expr_type_clash {trace; context = None})));
    ty2
  | _ -> newvar ()

(* Check that all univars are safe in a type *)
let check_univars env expans kind exp ty_expected vars =
  if expans && not (is_nonexpansive exp) then
    generalize_expansive env exp.exp_type;
  (* need to expand twice? cf. Ctype.unify2 *)
  let vars = List.map (expand_head env) vars in
  let vars = List.map (expand_head env) vars in
  let vars' =
    List.filter
      (fun t ->
        let t = repr t in
        generalize t;
        match t.desc with
        | Tvar name when t.level = generic_level ->
          log_type t;
          t.desc <- Tunivar name;
          true
        | _ -> false)
      vars
  in
  if List.length vars = List.length vars' then ()
  else
    let ty = newgenty (Tpoly (repr exp.exp_type, vars'))
    and ty_expected = repr ty_expected in
    raise
      (Error
         ( exp.exp_loc,
           env,
           Less_general (kind, [(ty, ty); (ty_expected, ty_expected)]) ))

(* Check that a type is not a function *)
let check_application_result env exp =
  match (expand_head env exp.exp_type).desc with
  | Tarrow _ ->
    Loc_report.prerr_warning exp.exp_loc Warnings.Partial_application
  | Tvar _ -> ()
  | Tconstr (p, _, _) when Path.same p Predef.path_unit -> ()
  | _ -> ()

(* Check that a type is generalizable at some level *)
let generalizable level ty =
  let rec check ty =
    let ty = repr ty in
    if ty.level < lowest_level then ()
    else if ty.level <= level then raise Exit
    else (
      mark_type_node ty;
      iter_type_expr check ty)
  in
  try
    check ty;
    unmark_type ty;
    true
  with Exit ->
    unmark_type ty;
    false

(* Helpers for packaged modules. *)

let wrap_unpacks sexp unpacks =
  let open Ast_helper in
  List.fold_left
    (fun sexp (name, loc) ->
      Exp.letmodule ~loc:sexp.pexp_loc
        ~attrs:[(mknoloc "#modulepat", PStr [])]
        name
        (Mod.unpack ~loc
           (Exp.ident ~loc:name.loc
              (mkloc (Longident.Lident name.txt) name.loc)))
        sexp)
    sexp unpacks

(* Helpers for type_cases *)

let contains_variant_either ty =
  let rec loop ty =
    let ty = repr ty in
    if ty.level >= lowest_level then (
      mark_type_node ty;
      match ty.desc with
      | Tvariant row ->
        let row = row_repr row in
        if not row.row_fixed then
          List.iter
            (fun (_, f) ->
              match row_field_repr f with
              | Reither _ -> raise Exit
              | _ -> ())
            row.row_fields;
        iter_row loop row
      | _ -> iter_type_expr loop ty)
  in
  try
    loop ty;
    unmark_type ty;
    false
  with Exit ->
    unmark_type ty;
    true

let iter_ppat f p =
  match p.ppat_desc with
  | Ppat_any | Ppat_var _ | Ppat_constant _ | Ppat_interval _ | Ppat_extension _
  | Ppat_type _ | Ppat_variant_spread _ | Ppat_unpack _ ->
    ()
  | Ppat_array pats -> List.iter f pats
  | Ppat_or (p1, p2) ->
    f p1;
    f p2
  | Ppat_construct (_, {txt = args}) -> List.iter f args
  | Ppat_variant (_, {txt = args}) -> List.iter f args
  | Ppat_tuple lst -> List.iter f lst
  | Ppat_exception p | Ppat_alias (p, _) | Ppat_constraint (p, _) -> f p
  | Ppat_record (args, _flag, _rest) -> List.iter (fun {x = p} -> f p) args
  | Ppat_dict entries -> List.iter (fun {pdp_pattern} -> f pdp_pattern) entries

let contains_polymorphic_variant p =
  let rec loop p =
    match p.ppat_desc with
    | Ppat_variant _ | Ppat_type _ -> raise Exit
    | _ -> iter_ppat loop p
  in
  try
    loop p;
    false
  with Exit -> true

let contains_gadt env p =
  let rec loop env p =
    match p.ppat_desc with
    | Ppat_construct (lid, _) ->
      (try
         let cstrs = Env.lookup_all_constructors lid.txt env in
         List.iter
           (fun (cstr, _) -> if cstr.cstr_generalized then raise_notrace Exit)
           cstrs
       with Not_found -> ());
      iter_ppat (loop env) p
    | _ -> iter_ppat (loop env) p
  in
  try
    loop env p;
    false
  with Exit -> true

let check_absent_variant env =
  iter_pattern (function
    | {pat_desc = Tpat_variant (s, arg, row)} as pat ->
      let row = row_repr !row in
      if
        List.exists
          (fun (s', fi) -> s = s' && row_field_repr fi <> Rabsent)
          row.row_fields
        || ((not row.row_fixed) && not (static_row row))
      then ()
      else
        let ty_arg =
          match arg with
          | None -> []
          | Some p -> [correct_levels p.pat_type]
        in
        let row' =
          {
            row_fields = [(s, Reither (arg = None, ty_arg, true, ref None))];
            row_more = newvar ();
            row_closed = false;
            row_fixed = false;
            row_name = None;
          }
        in
        (* Should fail *)
        unify_pat env
          {pat with pat_type = newty (Tvariant row')}
          (correct_levels pat.pat_type)
    | _ -> ())

(* Duplicate types of values in the environment *)
(* XXX Should we do something about global type variables too? *)

let duplicate_ident_types caselist env =
  let caselist =
    List.filter (fun {pc_lhs} -> contains_gadt env pc_lhs) caselist
  in
  Env.copy_types (all_idents_cases caselist) env

(* type_record_elem_list returns a list of labels sorted by lbl_pos *)
(* note: check_duplicates would better be implemented in
         type_record_elem_list directly *)
let rec check_duplicates ~get_jsx_component_error_info loc env = function
  | (_, lbl1, _, _) :: ((l : Longident.t loc), lbl2, _, _) :: _
    when lbl1.lbl_pos = lbl2.lbl_pos ->
    raise
      (Error
         ( l.loc,
           env,
           Label_multiply_defined
             {
               label = lbl1.lbl_name;
               jsx_component_info = get_jsx_component_error_info ();
             } ))
  | _ :: rem -> check_duplicates ~get_jsx_component_error_info loc env rem
  | [] -> ()

(* Getting proper location of already typed expressions.

   Used to avoid confusing locations on type error messages in presence of
   type constraints.
   For example:

       (* Before patch *)
       # let x : string = (5 : int);;
                           ^
       (* After patch *)
       # let x : string = (5 : int);;
                          ^^^^^^^^^
*)
let proper_exp_loc exp =
  let rec aux = function
    | [] -> exp.exp_loc
    | ((Texp_constraint _ | Texp_coerce _), loc, _) :: _ -> loc
    | _ :: rest -> aux rest
  in
  aux exp.exp_extra

let id_of_pattern : Typedtree.pattern -> Ident.t option =
 fun pat ->
  match pat.pat_desc with
  | Tpat_var (id, _) -> Some id
  | Tpat_alias (_, id, _) -> Some id
  | Tpat_construct
      (_, _, [{pat_desc = Tpat_var (id, _) | Tpat_alias (_, id, _)}]) ->
    Some (Ident.rename id)
  | _ -> None
(* To find reasonable names for let-bound and lambda-bound idents *)

let rec name_pattern default = function
  | [] -> Ident.create default
  | {c_lhs = p; _} :: rem -> (
    match id_of_pattern p with
    | None -> name_pattern default rem
    | Some id -> id)

(* Typing of expressions *)

let unify_exp ~context env exp expected_ty =
  let loc = proper_exp_loc exp in
  unify_exp_types ~context loc env exp.exp_type expected_ty

let is_ignore ~env funct =
  match funct.exp_desc with
  | Texp_ident (_, _, {val_kind = Val_prim {Primitive.prim_name = "%ignore"}})
    -> (
    try
      ignore (filter_arrow_n ~env (instance env funct.exp_type) [Nolabel]);
      true
    with Unify _ -> false)
  | _ -> false

let rec lower_args env seen ty_fun =
  let ty = expand_head env ty_fun in
  if List.memq ty seen then ()
  else
    match ty.desc with
    | Tarrow (params, ty_fun) ->
      List.iter
        (fun ({typ} : Types.arg) ->
          try unify_var env (newvar ()) typ with Unify _ -> assert false)
        params;
      lower_args env (ty :: seen) ty_fun
    | _ -> ()

let extract_function_name funct =
  match funct.exp_desc with
  | Texp_ident (path, _, _) -> Some (Longident.parse (Path.name path))
  | _ -> None

(* The props of a JSX element, the second argument of the call the JSX PPX
   produces, must be an object. An @unboxed record is the value of its field. *)
let check_jsx_props ~loc env
    (args : (Asttypes.arg_label * expression option) list) =
  match args with
  | _ :: (Nolabel, Some props) :: _ -> (
    match Ctype.extract_concrete_typedecl env props.exp_type with
    | _, _, {type_kind = Type_record (_, Record_unboxed _)} ->
      raise (Error (loc, env, Jsx_unboxed_props props.exp_type))
    | _ -> ()
    | exception Not_found -> ())
  | _ -> ()

type targs = (Asttypes.arg_label * Typedtree.expression option) list

(* Eliminate an object-field scheme for a read. A declared field payload is
   wrapped in [Tpoly]: an empty binder list needs ordinary instantiation, while
   a nonempty list needs polymorphic instantiation. An inferred field whose
   scheme is not known yet can still be a variable; constrain it to the
   ordinary, empty-binder form. Assignment uses [type_object_field_value] to
   introduce rather than eliminate a scheme. *)
let object_field_use_type env typ =
  match Ctype.repr typ with
  | {desc = Tpoly (ty, [])} -> instance env ty
  | {desc = Tpoly (ty, tl)} -> snd (instance_poly ~fixed:false tl ty)
  | {desc = Tvar _} as ty ->
    let ty' = newvar () in
    unify env (instance_def ty) (newty (Tpoly (ty', [])));
    ty'
  | _ -> assert false

let object_valid_fields env ty =
  match (expand_head env ty).desc with
  | Tobject fields ->
    let fields, _ = Ctype.flatten_fields fields in
    let collect_fields li (f : Ctype.field_info) = f.f_name :: li in
    Some (List.fold_left collect_fields [] fields)
  | _ -> None

(* Whether [ty] is generic and has no variables, so that an instance of it
   would be an identical copy. Generic types don't change, so the answer
   for the last type asked about is kept: field reads of one object usually
   come one after another, and each check traverses the whole type. *)
let last_closed_scheme_key = Request_local.new_key (fun () -> ref None)

let is_closed_scheme ty =
  let ty = repr ty in
  let last = Domain.DLS.get last_closed_scheme_key in
  match !last with
  | Some (ty', closed) when ty' == ty -> closed
  | _ ->
    let closed = ty.level = generic_level && Ctype.free_variables ty = [] in
    last := Some (ty, closed);
    closed

(* The identifier [lid] of [sexp], before it is unified with the expected
   type. [share]: when the identifier's type is generic and has no variables,
   the expression gets that type itself rather than an identical copy, for a
   caller that won't unify it. *)
let type_ident ~context ~deprecated_context ~recarg ~share env sexp lid =
  let path, desc =
    try
      Typetexp.find_value
        ?deprecated_context:
          (match deprecated_context with
          | None -> Some Reference
          | v -> v)
        env lid.loc lid.txt
    with
    | Typetexp.Error (_, _, Unbound_value (Ldot (module_lid, "make")))
    when context = Some JsxComponent
    ->
      (* [<Button />] refers to [Button.make]. The module exists (otherwise
         the lookup reports it as unbound), but it defines no component. *)
      raise (Error (lid.loc, env, Jsx_component_without_make module_lid))
  in
  let is_recarg =
    match (repr desc.val_type).desc with
    | Tconstr (p, _, _) -> Path.is_constructor_typath p
    | _ -> false
  in

  (match (is_recarg, recarg, (repr desc.val_type).desc) with
  | _, Allowed, _ | true, Required, _ | false, Rejected, _ -> ()
  | true, Rejected, _ | false, Required, (Tvar _ | Tconstr _) ->
    raise (Error (sexp.pexp_loc, env, Inlined_record_escape))
  | false, Required, _ -> () (* will fail later *));
  {
    exp_desc = Texp_ident (path, lid, desc);
    exp_loc = sexp.pexp_loc;
    exp_extra = [];
    exp_type =
      (if share && is_closed_scheme desc.val_type then desc.val_type
       else instance env desc.val_type);
    exp_attributes = sexp.pexp_attributes;
    exp_env = env;
  }

let rec type_exp ?deprecated_context ~context ?recarg env sexp =
  (* We now delegate everything to type_expect *)
  type_expect ?deprecated_context ~context ?recarg env sexp (newvar ())

(* Typing of an expression with an expected type.
   This provide better error messages, and allows controlled
   propagation of return type information.
   In the principal case, [type_expected'] may be at generic_level.
*)

and type_expect ~context ?deprecated_context ?recarg ?match_context env sexp
    ty_expected =
  (* Special errors for braced identifiers passed to records *)
  let context =
    match sexp.pexp_desc with
    | Pexp_braces {expr = {pexp_desc = Pexp_ident _}} ->
      Some Error_message_utils.BracedIdent
    | _ -> context
  in
  let previous_saved_types = Cmt_format.get_saved_types () in
  let exp =
    Builtin_attributes.warning_scope sexp.pexp_attributes (fun () ->
        type_expect_ ?deprecated_context ~context ?recarg ?match_context env
          sexp ty_expected)
  in
  Cmt_format.set_saved_types
    (Cmt_format.Partial_expression exp :: previous_saved_types);
  exp

(* [match_context] is set where the type checker itself rewrites source into
   a match, and says what that match stands for in the source: it decides the
   wording of the match's diagnostics, which would otherwise speak of a
   switch. *)
and type_expect_ ?deprecated_context ~context ?(recarg = Rejected)
    ?(match_context : [`Function] option) env sexp ty_expected =
  let loc = sexp.pexp_loc in
  (* Record the expression type before unifying it with the expected type *)
  let rue exp =
    unify_exp ~context env (re exp) (instance env ty_expected);
    exp
  in
  let raw ~is_function js exp_type =
    rue
      {
        exp_desc = Texp_raw {js; is_function};
        exp_loc = loc;
        exp_extra = [];
        exp_type;
        exp_attributes = sexp.pexp_attributes;
        exp_env = env;
      }
  in
  let raw_expression source =
    let js, arity = Raw_js.expression source in
    raw ~is_function:(Option.is_some arity) js (newvar ())
  in
  let ffi ~name_loc source =
    match Option.map Raw_js.expression source with
    | None | Some (_, None) ->
      Loc_report.raise_errorf ~loc:name_loc
        "%%ffi extension can only be applied to a string containing a \
         JavaScript function such as \"(x) => ...\""
    | Some (js, Some arity) ->
      (* A function without parameters takes a unit. *)
      let params =
        List.init (max arity 1) (fun _ ->
            {Types.lbl = Nolabel; typ = newvar ()})
      in
      raw ~is_function:true js (newty (Tarrow (params, newvar ())))
  in
  let todo ~(name_loc : Location.t) message =
    Loc_report.prerr_warning loc (Bs_todo message);
    (* Like [__LOC__]: the file's base name, so the generated code does not
       depend on where it was built, and columns rather than offsets. *)
    let file, line, start_col = Utf16_column.pos_info name_loc.loc_start in
    let end_col =
      start_col + Utf16_column.length name_loc.loc_start name_loc.loc_end
    in
    let message =
      Printf.sprintf "%s:%d:%d-%d - Todo%s" (Filename.basename file) line
        start_col end_col
        (match message with
        | None -> ""
        | Some message -> ": " ^ message)
    in
    (* The compilation unit, not [JsError]: a user module of that name would
       shadow the [Stdlib] alias. The name is not in the source, so its
       location is a ghost. *)
    let result = newvar () in
    let message_type = instance_def (Predef.type_string ()) in
    let throw =
      type_expect ~context:None env
        (Ast_helper.Exp.ident ~loc:name_loc
           {
             txt = Ldot (Lident "Stdlib_JsError", "throwWithMessage");
             loc = {name_loc with loc_ghost = true};
           })
        (newty (Tarrow ([{lbl = Nolabel; typ = message_type}], result)))
    in
    rue
      {
        exp_desc = Texp_todo {throw; message};
        exp_loc = loc;
        exp_extra = [];
        exp_type = result;
        exp_attributes = sexp.pexp_attributes;
        exp_env = env;
      }
  in
  let process_optional_label (id, ld, e, opt) =
    let exp_optional_attr = check_optional_attr env ld opt e.pexp_loc in
    if label_is_optional ld && not exp_optional_attr then
      let lid = mknoloc Longident.(Ldot (Lident "*predef*", "Some")) in
      let e =
        Ast_helper.Exp.construct ~loc:e.pexp_loc lid
          (Location.mkloc [e] e.pexp_loc)
      in
      (id, ld, e, opt)
    else (id, ld, e, opt)
  in
  match sexp.pexp_desc with
  | Pexp_braces {expr = inner} ->
    let exp =
      type_expect ~context ?deprecated_context ~recarg env inner ty_expected
    in
    {exp with exp_attributes = sexp.pexp_attributes @ exp.exp_attributes}
  | Pexp_ident lid ->
    rue
      (type_ident ~context ~deprecated_context ~recarg ~share:false env sexp lid)
  | Pexp_constant cst ->
    let cst = constant_or_raise env loc cst in
    rue
      {
        exp_desc = Texp_constant cst;
        exp_loc = loc;
        exp_extra = [];
        exp_type = type_constant cst;
        exp_attributes = sexp.pexp_attributes;
        exp_env = env;
      }
  | Pexp_let
      ( Nonrecursive,
        [
          {
            pvb_pat = spat;
            pvb_expr = sval;
            pvb_constraint = None;
            pvb_attributes;
          };
        ],
        sbody )
    when contains_gadt env spat ->
    (* A let destructuring a GADT constructor is typed as a one-case match,
       whose case can bind the constructor's existential types. The rest of
       the block is that case's body, so the match gets function-style
       diagnostics rather than a switch's. The binding's attributes go on the
       case pattern, where they scope over the pattern's warnings. *)
    let spat =
      {spat with ppat_attributes = pvb_attributes @ spat.ppat_attributes}
    in
    type_expect ~context:None ~match_context:`Function env
      {
        sexp with
        pexp_desc = Pexp_match (sval, [Ast_helper.Exp.case spat sbody]);
      }
      ty_expected
  | Pexp_let (rec_flag, spat_sexp_list, sbody) ->
    let pat_exp_list, new_env, unpacks =
      type_let ~context:None env rec_flag spat_sexp_list true
    in
    let body =
      type_expect ~context:None new_env (wrap_unpacks sbody unpacks) ty_expected
    in
    let () =
      if rec_flag = Recursive then
        Rec_check.check_recursive_bindings pat_exp_list
    in
    re
      {
        exp_desc = Texp_let (rec_flag, pat_exp_list, body);
        exp_loc = loc;
        exp_extra = [];
        exp_type = body.exp_type;
        exp_attributes = sexp.pexp_attributes;
        exp_env = env;
      }
  | Pexp_fun {newtypes = _ :: _ as newtypes; params; body = sfun_body; async} ->
    (* Bring the function's locally abstract types into scope, innermost
       last, typing the newtype-free function inside all of them. Each
       group's attributes open a warning scope over everything within its
       scope. The function node's own attributes stay on the inner call
       only, so its warning scope is entered once, not once per newtype. *)
    let rec peel env = function
      | [] ->
        (* The newtype-free function, typed directly against a fresh
           expectation (the caller's expected type is unified outside the
           newtype scopes, below): dispatching through [type_exp] instead
           would enter the node's warning scope a second time. *)
        type_function ~async loc sexp.pexp_attributes env (newvar ()) params
          sfun_body
      | (name, nt_attrs) :: rest ->
        Builtin_attributes.warning_scope nt_attrs (fun () ->
            type_newtype ~loc ~env ~name:name.Asttypes.txt (fun new_env ->
                peel new_env rest))
    in
    rue (peel env newtypes)
  | Pexp_fun {newtypes = []; params; body = sfun_body; async} ->
    type_function ~async loc sexp.pexp_attributes env ty_expected params
      sfun_body
  | Pexp_regexp {pattern; flags} ->
    let regexp_type =
      Typetexp.transl_simple_type env false
        (Ast_helper.Typ.constr ~loc {txt = Ast_literal.Lid.regexp_id; loc} [])
    in
    raw ~is_function:false
      (Raw_js.regexp ~loc ~pattern ~flags)
      regexp_type.ctyp_type
  | Pexp_template {source_segments; values} ->
    begin_def ();
    let segments : Asttypes.template_segment list =
      List.map
        (fun {Asttypes.txt = source; loc = source_loc} ->
          match String_literal.template_from_source source with
          | Some segment -> segment
          | None ->
            raise (Error (source_loc, env, Invalid_string_escape_sequence)))
        source_segments
    in
    let values =
      List.map
        (fun value ->
          type_expect ~context:(Some StringConcat) env value
            (Predef.type_string ()))
        values
    in
    end_def ();
    rue
      {
        exp_desc = Texp_template {segments; values};
        exp_loc = loc;
        exp_extra = [];
        exp_type = instance_def (Predef.type_string ());
        exp_attributes = sexp.pexp_attributes;
        exp_env = env;
      }
  | Pexp_tagged_template {tag = stag; raw_sources; values = svalues} ->
    begin_def ();
    let tag =
      type_exp ~deprecated_context:FunctionCall ~context:None env stag
    in
    let param_ty = newvar () in
    let output_ty = newvar () in
    (try
       unify env
         (instance env tag.exp_type)
         (newconstr Predef.path_tagged_template [param_ty; output_ty])
     with Unify _ ->
       raise (Error (tag.exp_loc, env, Tagged_template_non_tag tag.exp_type)));
    let values =
      List.map
        (fun value ->
          type_expect ~context:(Some TaggedTemplateValue) env value param_ty)
        svalues
    in
    unify_var env (newvar ()) tag.exp_type;
    end_def ();
    rue
      {
        exp_desc =
          Texp_tagged_template
            {
              tag;
              raw_sources = List.map (fun {Asttypes.txt} -> txt) raw_sources;
              values;
            };
        exp_loc = loc;
        exp_extra = [];
        exp_type = output_ty;
        exp_attributes = sexp.pexp_attributes;
        exp_env = env;
      }
  | Pexp_apply {funct = sfunct; args = sargs; partial; transformed_jsx} ->
    assert (sargs <> []);
    begin_def ();
    (* one more level for non-returning functions *)
    let funct =
      type_exp ~deprecated_context:FunctionCall ~context:None env sfunct
    in
    let ty = instance env funct.exp_type in
    end_def ();
    wrap_trace_gadt_instances env (lower_args env []) ty;
    begin_def ();
    let total_app = not partial in
    let context =
      if transformed_jsx then Some JsxComponent
      else type_clash_context_from_function sexp sfunct
    in
    let args, ty_res, fully_applied =
      match translate_unified_ops env funct sargs with
      | Some (targs, result_type) -> (targs, result_type, true)
      | None -> type_application ~context total_app env funct sargs
    in
    end_def ();
    if transformed_jsx then check_jsx_props ~loc env args;
    unify_var env (newvar ()) funct.exp_type;

    let mk_apply funct args =
      rue
        {
          exp_desc = Texp_apply {funct; args; partial; transformed_jsx};
          exp_loc = loc;
          exp_extra = [];
          exp_type = ty_res;
          exp_attributes = sexp.pexp_attributes;
          exp_env = env;
        }
    in

    let is_primitive =
      match funct.exp_desc with
      | Texp_ident (_, _, {val_kind = Val_prim _}) -> true
      | _ -> false
    in

    if fully_applied && not is_primitive then rue (mk_apply funct args)
    else rue (mk_apply funct args)
  | Pexp_match (sarg, caselist) ->
    begin_def ();
    let arg = type_exp ~context:None env sarg in
    end_def ();
    if not (is_nonexpansive arg) then generalize_expansive env arg.exp_type;
    generalize arg.exp_type;
    let rec split_cases vc ec = function
      | [] -> (List.rev vc, List.rev ec)
      | ({pc_lhs = {ppat_desc = Ppat_exception p}} as c) :: rest ->
        split_cases vc ({c with pc_lhs = p} :: ec) rest
      | c :: rest -> split_cases (c :: vc) ec rest
    in
    let val_caselist, exn_caselist = split_cases [] [] caselist in
    if val_caselist = [] && exn_caselist <> [] then
      raise (Error (loc, env, No_value_clauses));
    (* Note: val_caselist = [] and exn_caselist = [], i.e. a fully
       empty pattern matching can be generated by Camlp4 with its
       revised syntax.  Let's accept it for backward compatibility. *)
    let call_context =
      match match_context with
      | Some (`Function as context) -> context
      | None ->
        if
          List.exists
            (fun ({txt}, _) -> txt = "let.unwrap")
            sexp.pexp_attributes
        then `LetUnwrap
        else `Switch
    in
    let val_cases, partial =
      type_cases ~call_context env arg.exp_type ty_expected true loc
        val_caselist
    in
    let exn_cases, _ =
      type_cases ~call_context env (Predef.type_exn ()) ty_expected false loc
        exn_caselist
    in
    re
      {
        exp_desc = Texp_match (arg, val_cases, exn_cases, partial);
        exp_loc = loc;
        exp_extra = [];
        exp_type = instance env ty_expected;
        exp_attributes = sexp.pexp_attributes;
        exp_env = env;
      }
  | Pexp_try (sbody, caselist, sfinally) ->
    let body = type_expect ~context:None env sbody ty_expected in
    let cases, _ =
      type_cases ~call_context:`Try env (Predef.type_exn ()) ty_expected false
        loc caselist
    in
    (* JavaScript runs the finally block after the body or catch has already
       decided how the try is left, so a break or continue there would cancel
       a pending exception or result. A finally block that always throws ends
       the try with no code after it, so it gets no nonreturning-statement
       warning. *)
    let finally =
      Option.map
        (fun sfinally ->
          with_control_flow_boundary ~in_finally:true (fun () ->
              type_statement ~nonreturning_warning:false ~context:None env
                sfinally))
        sfinally
    in
    re
      {
        exp_desc = Texp_try (body, cases, finally);
        exp_loc = loc;
        exp_extra = [];
        exp_type = body.exp_type;
        exp_attributes = sexp.pexp_attributes;
        exp_env = env;
      }
  | Pexp_tuple sexpl ->
    assert (List.length sexpl >= 2);
    let subtypes = List.map (fun _ -> newgenvar ()) sexpl in
    let to_unify = newgenty (Ttuple subtypes) in
    unify_exp_types ~context:None loc env to_unify ty_expected;
    let expl =
      List.map2
        (fun body ty -> type_expect ~context:None env body ty)
        sexpl subtypes
    in
    re
      {
        exp_desc = Texp_tuple expl;
        exp_loc = loc;
        exp_extra = [];
        (* Keep sharing *)
        exp_type = newty (Ttuple (List.map (fun e -> e.exp_type) expl));
        exp_attributes = sexp.pexp_attributes;
        exp_env = env;
      }
  | Pexp_construct (lid, sargs) ->
    type_construct ~context env loc lid sargs ty_expected sexp.pexp_attributes
  | Pexp_variant (name, {txt = sargs; loc = args_loc}) -> (
    let l = String_literal.string_semantic name in
    check_polyvar_name env loc l;
    let sarg =
      match sargs with
      | [] -> None
      | [sarg] -> Some sarg
      | sargs -> Some (Ast_helper.Exp.tuple ~loc:args_loc sargs)
    in
    (* Keep sharing *)
    let ty_expected0 = instance env ty_expected in
    try
      match
        (sarg, expand_head env ty_expected, expand_head env ty_expected0)
      with
      | Some sarg, {desc = Tvariant row}, {desc = Tvariant row0} -> (
        let row = row_repr row in
        match
          ( row_field_repr (List.assoc l row.row_fields),
            row_field_repr (List.assoc l row0.row_fields) )
        with
        | Rpresent (Some ty), Rpresent (Some ty0) ->
          let arg = type_argument ~context:None env sarg ty ty0 in
          re
            {
              exp_desc = Texp_variant (l, Some arg);
              exp_loc = loc;
              exp_extra = [];
              exp_type = ty_expected0;
              exp_attributes = sexp.pexp_attributes;
              exp_env = env;
            }
        | _ -> raise Not_found)
      | _ -> raise Not_found
    with Not_found ->
      let arg =
        Option.map
          (fun sarg -> type_expect ~context:None env sarg (newvar ()))
          sarg
      in
      let arg_type = Option.map (fun arg -> arg.exp_type) arg in
      rue
        {
          exp_desc = Texp_variant (l, arg);
          exp_loc = loc;
          exp_extra = [];
          exp_type =
            newty
              (Tvariant
                 {
                   row_fields = [(l, Rpresent arg_type)];
                   row_more = newvar ();
                   row_closed = false;
                   row_fixed = false;
                   row_name = None;
                 });
          exp_attributes = sexp.pexp_attributes;
          exp_env = env;
        })
  | Pexp_record (lid_sexp_list, None) ->
    check_no_record_syntax_on_dict env loc ty_expected lid_sexp_list;
    let ty_record, opath, fields, repr_opt =
      match extract_concrete_record env ty_expected with
      | p0, p, fields, repr ->
        (* XXX level may be wrong *)
        (ty_expected, Some (p0, p), fields, Some repr)
      | exception Not_found -> (newvar (), None, [], None)
    in

    let get_jsx_component_error_info () =
      match opath with
      | Some (p, _) ->
        get_jsx_component_props ~extract_concrete_typedecl env ty_record p
      | None -> None
    in
    let jsx_component_error_info = get_jsx_component_error_info () in
    let lbl_exp_list =
      wrap_disambiguate "This record expression is expected to have" ty_record
        (type_record_elem_list loc true env
           (fun e k ->
             k
               (type_label_exp ~call_context:(`Regular jsx_component_error_info)
                  true env loc ty_record (process_optional_label e)))
           opath lid_sexp_list)
        (fun x -> x)
    in
    unify_exp_types ~context:None loc env ty_record (instance env ty_expected);
    check_duplicates ~get_jsx_component_error_info loc env lbl_exp_list;
    let label_descriptions, representation =
      match (lbl_exp_list, repr_opt) with
      | ( (_, {lbl_all = label_descriptions; lbl_repres = representation}, _, _)
          :: _,
          _ ) ->
        (label_descriptions, representation)
      | [], Some representation when lid_sexp_list = [] ->
        let filter_missing (ld : Types.label_declaration) =
          if ld.ld_optional then None else Some (Ident.name ld.ld_id)
        in
        let labels_missing = fields |> List.filter_map filter_missing in
        if labels_missing <> [] then
          raise
            (Error
               ( loc,
                 env,
                 Labels_missing
                   {
                     labels = labels_missing;
                     jsx_component_info = jsx_component_error_info;
                   } ));
        ([||], representation)
      | [], _ ->
        if fields = [] && repr_opt <> None then ([||], Record_regular)
        else raise (Error (loc, env, Empty_record_literal))
    in
    let labels_missing =
      (* Records whose labels are all optional, like the hundreds of host
         element props in ReactDOM.domProps, can't miss a label: check that
         first, without allocating for each label. Records with a required
         label, like most component props, take the general path. *)
      if Array.for_all label_is_optional label_descriptions then []
      else
        let written = written_labels label_descriptions lbl_exp_list in
        Array.to_list label_descriptions
        |> List.filter_map (fun lbl ->
            if written.(lbl.lbl_pos) || label_is_optional lbl then None
            else Some lbl.lbl_name)
    in
    if labels_missing <> [] then
      raise
        (Error
           ( loc,
             env,
             Labels_missing
               {
                 labels = labels_missing;
                 jsx_component_info = jsx_component_error_info;
               } ));
    let fields = record_fields lbl_exp_list in
    re
      {
        exp_desc =
          Texp_record {fields; representation; extended_expression = None};
        exp_loc = loc;
        exp_extra = [];
        exp_type = instance env ty_expected;
        exp_attributes = sexp.pexp_attributes;
        exp_env = env;
      }
  | Pexp_record (lid_sexp_list, Some sexp) ->
    assert (lid_sexp_list <> []);
    check_no_record_syntax_on_dict env loc ty_expected lid_sexp_list;
    let exp = type_exp ~context:None ~recarg env sexp in
    check_no_record_syntax_on_dict env loc exp.exp_type lid_sexp_list;
    let ty_record, opath =
      let get_path ty =
        try
          let p0, p, _, _ = extract_concrete_record env ty in
          (* XXX level may be wrong *)
          Some (p0, p)
        with Not_found -> None
      in
      match get_path ty_expected with
      | None -> (
        match get_path exp.exp_type with
        | None -> (newvar (), None)
        | Some (_, p') as op ->
          let decl = Env.find_type p' env in
          begin_def ();
          let ty = newconstr p' (instance_list env decl.type_params) in
          end_def ();
          generalize_structure ty;
          (ty, op))
      | op -> (ty_expected, op)
    in
    let get_jsx_component_error_info =
      get_jsx_component_error_info ~extract_concrete_typedecl opath env
        ty_record
    in
    let closed = false in
    let jsx_component_error_info = get_jsx_component_error_info () in
    let lbl_exp_list =
      wrap_disambiguate "This record expression is expected to have" ty_record
        (type_record_elem_list loc closed env
           (fun e k ->
             k
               (type_label_exp ~call_context:(`Regular jsx_component_error_info)
                  true env loc ty_record (process_optional_label e)))
           opath lid_sexp_list)
        (fun x -> x)
    in
    unify_exp_types ~context:None loc env ty_record (instance env ty_expected);
    check_duplicates ~get_jsx_component_error_info loc env lbl_exp_list;
    let opt_exp =
      let _lid, lbl, _lbl_exp, _opt = List.hd lbl_exp_list in
      let written = written_labels lbl.lbl_all lbl_exp_list in
      let ty_exp = instance env exp.exp_type in
      let unify_kept lbl =
        let _, ty_arg1, ty_res1 = instance_label false lbl in
        unify_exp_types ~context:None exp.exp_loc env ty_exp ty_res1;
        (* do not connect result types for overridden labels *)
        if not written.(lbl.lbl_pos) then (
          let _, ty_arg2, ty_res2 = instance_label false lbl in
          unify_exp_types ~context:None loc env ty_arg1 ty_arg2;
          unify_exp_types ~context:None loc env (instance env ty_expected)
            ty_res2)
      in
      Array.iter unify_kept lbl.lbl_all;
      Some {exp with exp_type = ty_exp}
    in
    let num_fields =
      match lbl_exp_list with
      | [] -> assert false
      | (_, lbl, _, _) :: _ -> Array.length lbl.lbl_all
    in
    let opt_exp =
      if List.length lid_sexp_list = num_fields then (
        Loc_report.prerr_warning loc Warnings.Useless_record_with;
        None)
      else opt_exp
    in
    let representation =
      let _, {lbl_repres}, _, _ = List.hd lbl_exp_list in
      lbl_repres
    in
    let fields = record_fields lbl_exp_list in
    re
      {
        exp_desc =
          Texp_record {fields; representation; extended_expression = opt_exp};
        exp_loc = loc;
        exp_extra = [];
        exp_type = instance env ty_expected;
        exp_attributes = sexp.pexp_attributes;
        exp_env = env;
      }
  | Pexp_field (srecord, lid) ->
    let record, label, _ = type_label_access env srecord lid in
    let _, ty_arg, ty_res = instance_label false label in
    unify_exp ~context:None env record ty_res;
    rue
      {
        exp_desc = Texp_field (record, lid, label);
        exp_loc = loc;
        exp_extra = [];
        exp_type = ty_arg;
        exp_attributes = sexp.pexp_attributes;
        exp_env = env;
      }
  | Pexp_setfield (srecord, lid, snewval) ->
    let record, label, opath = type_label_access env srecord lid in
    let ty_record = if opath = None then newvar () else record.exp_type in
    let label_loc, label, newval, _ =
      type_label_exp ~call_context:`SetRecordField false env loc ty_record
        (lid, label, snewval, false)
    in
    unify_exp ~context:None env record ty_record;
    if label.lbl_mut = Immutable then
      raise (Error (loc, env, Label_not_mutable lid.txt));
    if label.lbl_private = Private && is_private_record_field env label then
      Loc_report.prerr_warning lid.loc
        (Warnings.Bs_private_record_mutation (Longident.last lid.txt));
    rue
      {
        exp_desc = Texp_setfield (record, label_loc, label, newval);
        exp_loc = loc;
        exp_extra = [];
        exp_type = instance_def (Predef.type_unit ());
        exp_attributes = sexp.pexp_attributes;
        exp_env = env;
      }
  | Pexp_array sargl ->
    let ty = newgenvar () in
    let to_unify = Predef.type_array ty in
    unify_exp_types ~context:None loc env to_unify ty_expected;
    let argl =
      List.map
        (fun sarg -> type_expect ~context:(Some ArrayValue) env sarg ty)
        sargl
    in
    re
      {
        exp_desc = Texp_array argl;
        exp_loc = loc;
        exp_extra = [];
        exp_type = instance env ty_expected;
        exp_attributes = sexp.pexp_attributes;
        exp_env = env;
      }
  | Pexp_dict entries ->
    let dict_type ty = newgenty (Tconstr (Predef.path_dict, [ty], ref Mnil)) in
    let ty = newgenvar () in
    unify_exp_types ~context:None loc env (dict_type ty) ty_expected;
    let entries =
      List.map
        (function
          | Pdict_entry (key, svalue) ->
            Tdict_entry
              ( {key with txt = String_literal.string_semantic key.txt},
                type_expect ~context:None env svalue ty )
          | Pdict_spread sspread ->
            Tdict_spread (type_expect ~context:None env sspread (dict_type ty)))
        entries
    in
    re
      {
        exp_desc = Texp_dict entries;
        exp_loc = loc;
        exp_extra = [];
        exp_type = instance env ty_expected;
        exp_attributes = sexp.pexp_attributes;
        exp_env = env;
      }
  | Pexp_spread (kind, elements) ->
    let container_type ty =
      match kind with
      | Spread_array -> Predef.type_array ty
      | Spread_list -> newgenty (Tconstr (Predef.path_list, [ty], ref Mnil))
    in
    let ty = newgenvar () in
    unify_exp_types ~context:None loc env (container_type ty) ty_expected;
    (* The items are typed in the array and list literals they're grouped
       into *)
    let parts =
      List.map
        (fun spart -> type_expect ~context:None env spart (container_type ty))
        (Ast_spread.parts kind elements)
    in
    re
      {
        exp_desc = Texp_spread (kind, parts);
        exp_loc = loc;
        exp_extra = [];
        exp_type = instance env ty_expected;
        exp_attributes = sexp.pexp_attributes;
        exp_env = env;
      }
  | (Pexp_ifthenelse _ | Pexp_ternary _) as conditional -> (
    let scond, sifso, sifnot, return_context =
      match conditional with
      | Pexp_ifthenelse (condition, consequent, alternate) ->
        (condition, consequent, alternate, Some IfReturn)
      | Pexp_ternary (condition, consequent, alternate) ->
        (condition, consequent, Some alternate, Some TernaryReturn)
      | _ -> assert false
    in
    let cond =
      type_expect ~context:(Some IfCondition) env scond (Predef.type_bool ())
    in
    match sifnot with
    | None ->
      let ifso =
        type_expect ~context:return_context env sifso (Predef.type_unit ())
      in
      rue
        {
          exp_desc = Texp_ifthenelse (cond, ifso, None);
          exp_loc = loc;
          exp_extra = [];
          exp_type = ifso.exp_type;
          exp_attributes = sexp.pexp_attributes;
          exp_env = env;
        }
    | Some sifnot ->
      let ifso = type_expect ~context:return_context env sifso ty_expected in
      let ifnot = type_expect ~context:return_context env sifnot ty_expected in
      (* Keep sharing *)
      unify_exp ~context:return_context env ifnot ifso.exp_type;
      re
        {
          exp_desc = Texp_ifthenelse (cond, ifso, Some ifnot);
          exp_loc = loc;
          exp_extra = [];
          exp_type = ifso.exp_type;
          exp_attributes = sexp.pexp_attributes;
          exp_env = env;
        })
  | Pexp_sequence (sexp1, sexp2) ->
    let exp1 = type_statement ~context:None env sexp1 in
    (match exp1.exp_desc with
    | Texp_break | Texp_continue ->
      (* Loop control should only reuse the nonreturning-statement warning when
         there is a following statement in the same block/sequence. *)
      Loc_report.prerr_warning (final_subexpression sexp1).pexp_loc
        Warnings.Nonreturning_statement
    | _ -> ());
    let exp2 = type_expect ~context:None env sexp2 ty_expected in
    re
      {
        exp_desc = Texp_sequence (exp1, exp2);
        exp_loc = loc;
        exp_extra = [];
        exp_type = exp2.exp_type;
        exp_attributes = sexp.pexp_attributes;
        exp_env = env;
      }
  | Pexp_break ->
    if !(loop_depth_ref ()) = 0 then
      raise
        (Error
           ( loc,
             env,
             if !(in_finally_ref ()) then Break_out_of_finally
             else Break_outside_loop ))
    else
      rue
        {
          exp_desc = Texp_break;
          exp_loc = loc;
          exp_extra = [];
          exp_type = instance_def (Predef.type_unit ());
          exp_attributes = sexp.pexp_attributes;
          exp_env = env;
        }
  | Pexp_continue ->
    if !(loop_depth_ref ()) = 0 then
      raise
        (Error
           ( loc,
             env,
             if !(in_finally_ref ()) then Continue_out_of_finally
             else Continue_outside_loop ))
    else
      rue
        {
          exp_desc = Texp_continue;
          exp_loc = loc;
          exp_extra = [];
          exp_type = instance_def (Predef.type_unit ());
          exp_attributes = sexp.pexp_attributes;
          exp_env = env;
        }
  | Pexp_while (scond, sbody) ->
    let cond =
      type_expect ~context:(Some WhileCondition) env scond (Predef.type_bool ())
    in
    let body =
      with_depth (loop_depth_ref ()) (fun () ->
          type_statement ~context:None env sbody)
    in
    rue
      {
        exp_desc = Texp_while (cond, body);
        exp_loc = loc;
        exp_extra = [];
        exp_type = instance_def (Predef.type_unit ());
        exp_attributes = sexp.pexp_attributes;
        exp_env = env;
      }
  | Pexp_for (param, slow, shigh, dir, sbody) ->
    let low =
      type_expect ~context:(Some ForLoopCondition) env slow (Predef.type_int ())
    in
    let high =
      type_expect ~context:(Some ForLoopCondition) env shigh
        (Predef.type_int ())
    in
    let id, new_env =
      match param.ppat_desc with
      | Ppat_any -> (Ident.create "_for", env)
      | Ppat_var {txt} ->
        Env.enter_value txt
          {
            val_type = instance_def (Predef.type_int ());
            val_attributes = [];
            val_throws = [];
            val_kind = Val_reg;
            Types.val_loc = loc;
          }
          env
          ~check:(fun s -> Warnings.Unused_for_index s)
      | _ -> raise (Error (param.ppat_loc, env, Invalid_for_loop_index))
    in
    let body =
      with_depth (loop_depth_ref ()) (fun () ->
          type_statement ~context:None new_env sbody)
    in
    rue
      {
        exp_desc = Texp_for (id, param, low, high, dir, body);
        exp_loc = loc;
        exp_extra = [];
        exp_type = instance_def (Predef.type_unit ());
        exp_attributes = sexp.pexp_attributes;
        exp_env = env;
      }
  | Pexp_for_of (param, scollection, sbody) ->
    let ty_elem = newvar () in
    let collection =
      let collection = type_exp ~context:None env scollection in
      let iterable_state = (Btype.snapshot (), Ctype.save_levels ()) in
      try
        unify_exp_types_through_private ~context:None scollection.pexp_loc env
          collection.exp_type
          (Predef.type_iterable ty_elem);
        collection
      with Error (_, _, Expr_type_clash _) as iterable_error -> (
        let snapshot, levels = iterable_state in
        Btype.backtrack snapshot;
        Ctype.set_levels levels;
        (* ReScript accepts raw arrays in `for...of` as a convenience, but
           keeps `iterable<'a>` as the primary typing rule. If the array
           fallback also fails, re-raise the original iterable error so other
           non-iterable inputs still report the usual expectation. *)
        let array_state = (Btype.snapshot (), Ctype.save_levels ()) in
        try
          unify_exp_types ~context:None scollection.pexp_loc env
            collection.exp_type
            (Predef.type_array ty_elem);
          collection
        with Error (_, _, Expr_type_clash _) ->
          let snapshot, levels = array_state in
          Btype.backtrack snapshot;
          Ctype.set_levels levels;
          raise iterable_error)
    in
    let id, new_env =
      match param.ppat_desc with
      | Ppat_any -> (Ident.create "_for_of", env)
      | Ppat_var {txt} ->
        Env.enter_value txt
          {
            val_type = ty_elem;
            val_attributes = [];
            val_throws = [];
            val_kind = Val_reg;
            Types.val_loc = loc;
          } env ~check:(fun s -> Warnings.Unused_for_index s)
      | _ ->
        (* unreachable: the parser's normalize_for_of_pattern
           (syntax/parser/res_core.ml) catches every non-var,
           non-`_` pattern, emits a syntax error, and replaces the pattern
           with Ppat_any before the typer runs *)
        assert false
    in
    let body =
      with_depth (loop_depth_ref ()) (fun () ->
          type_statement ~context:None new_env sbody)
    in
    rue
      {
        exp_desc = Texp_for_of (id, param, collection, body);
        exp_loc = loc;
        exp_extra = [];
        exp_type = instance_def (Predef.type_unit ());
        exp_attributes = sexp.pexp_attributes;
        exp_env = env;
      }
  | Pexp_for_await_of (param, scollection, sbody) ->
    let ty_elem = newvar () in
    let collection =
      let collection = type_exp ~context:None env scollection in
      unify_exp_types_through_private ~context:None scollection.pexp_loc env
        collection.exp_type
        (Predef.type_async_iterable ty_elem);
      collection
    in
    let id, new_env =
      match param.ppat_desc with
      | Ppat_any -> (Ident.create "_for_await_of", env)
      | Ppat_var {txt} ->
        Env.enter_value txt
          {
            val_type = ty_elem;
            val_attributes = [];
            val_throws = [];
            val_kind = Val_reg;
            Types.val_loc = loc;
          } env ~check:(fun s -> Warnings.Unused_for_index s)
      | _ ->
        (* unreachable: the parser's normalize_for_of_pattern
           (syntax/parser/res_core.ml) catches every non-var,
           non-`_` pattern, emits a syntax error, and replaces the pattern
           with Ppat_any before the typer runs *)
        assert false
    in
    let body =
      with_depth (loop_depth_ref ()) (fun () ->
          type_statement ~context:None new_env sbody)
    in
    rue
      {
        exp_desc = Texp_for_await_of (id, param, collection, body);
        exp_loc = loc;
        exp_extra = [];
        exp_type = instance_def (Predef.type_unit ());
        exp_attributes = sexp.pexp_attributes;
        exp_env = env;
      }
  | Pexp_constraint (sarg, sty) ->
    let separate = true in
    (* always separate, 1% slowdown for lablgtk *)
    if separate then begin_def ();
    let cty = Typetexp.transl_simple_type env false sty in
    let ty = cty.ctyp_type in
    let arg, ty' =
      if separate then (
        end_def ();
        generalize_structure ty;
        ( type_argument ~context:None env sarg ty (instance env ty),
          instance env ty ))
      else (type_argument ~context:None env sarg ty ty, ty)
    in
    rue
      {
        exp_desc = arg.exp_desc;
        exp_loc = arg.exp_loc;
        exp_type = ty';
        exp_attributes = arg.exp_attributes;
        exp_env = env;
        exp_extra =
          (Texp_constraint cty, loc, sexp.pexp_attributes) :: arg.exp_extra;
      }
  | Pexp_coerce (sarg, sty') ->
    let separate = true in
    (* always separate, 1% slowdown for lablgtk *)
    (* Also see PR#7199 for a problem with the following:
       let separate =  Env.has_local_constraints env in*)
    let arg, ty', cty' =
      let cty', force = Typetexp.transl_simple_type_delayed env sty' in
      let ty' = cty'.ctyp_type in
      if separate then begin_def ();
      let arg = type_exp ~context:None env sarg in
      let gen =
        if separate then (
          end_def ();
          let tv = newvar () in
          let gen = generalizable tv.level arg.exp_type in
          (try unify_var env tv arg.exp_type
           with Unify trace ->
             raise
               (Error (arg.exp_loc, env, Expr_type_clash {trace; context = None})));
          gen)
        else true
      in
      (* Coercion has two checking paths. For a suitable non-generalizable
         source, first try unification with an enlarged approximation of the
         target under a snapshot. Otherwise, or if that trial fails, generate
         and enforce subtype constraints. A type constructor whose variance or
         capabilities affect coercion must therefore be represented correctly
         both by [Ctype.enlarge_type] and by [Ctype.subtype]. *)
      (if
         (not gen)
         &&
         let snap = snapshot () in
         let ty, _b = enlarge_type env ty' in
         try
           force ();
           Ctype.unify env arg.exp_type ty;
           true
         with Unify _ ->
           backtrack snap;
           false
       then ()
       else
         try
           let force' = subtype env arg.exp_type ty' in
           force ();
           force' ()
         with Subtype (tr1, tr2, ctx) ->
           (* prerr_endline "coercion failed"; *)
           raise (Error (loc, env, Not_subtype (tr1, tr2, ctx))));
      (arg, ty', cty')
    in
    rue
      {
        exp_desc = arg.exp_desc;
        exp_loc = arg.exp_loc;
        exp_type = ty';
        exp_attributes = arg.exp_attributes;
        exp_env = env;
        exp_extra =
          ( Texp_coerce
              {
                source_type = expand_head env arg.exp_type;
                target = cty';
                target_type = expand_head env ty';
              },
            loc,
            sexp.pexp_attributes )
          :: arg.exp_extra;
      }
  | Pexp_object_literal sfields ->
    (* Fields are typed in source order. A duplicate name is typed against the
       first occurrence's type and appears once in the row (the runtime object
       still writes every field, in order; JavaScript keeps the last value). *)
    let seen : (string, type_expr) Hashtbl.t = Hashtbl.create 8 in
    let fields =
      List.map
        (fun ((s : String_literal.string_literal loc), sfield) ->
          let s = {s with txt = String_literal.string_semantic s.txt} in
          match Hashtbl.find_opt seen s.txt with
          | Some ty -> (s, type_expect ~context:None env sfield ty)
          | None ->
            let field = type_exp ~context:None env sfield in
            Hashtbl.add seen s.txt field.exp_type;
            (s, field))
        sfields
    in
    let emitted : (string, unit) Hashtbl.t = Hashtbl.create 8 in
    let row =
      List.fold_right
        (fun ((s : string loc), (field : Typedtree.expression)) rest ->
          if Hashtbl.mem emitted s.txt then rest
          else (
            Hashtbl.add emitted s.txt ();
            newty
              (Tfield
                 {
                   name = s.txt;
                   mutability = ref (Mutability_value Asttypes.Immutable);
                   typ = newty (Tpoly (field.exp_type, []));
                   rest;
                 })))
        fields (newty Tnil)
    in
    rue
      {
        exp_desc = Texp_object_literal fields;
        exp_loc = loc;
        exp_extra = [];
        exp_type = newty (Tobject row);
        exp_attributes = sexp.pexp_attributes;
        exp_env = env;
      }
  | Pexp_array_get _ | Pexp_array_set _ ->
    type_expect_ ?deprecated_context ~context ~recarg ?match_context env
      (Ast_array_access.to_call sexp)
      ty_expected
  | Pexp_object_get (e, met_loc) -> (
    let met = String_literal.string_semantic met_loc.txt in
    (* A copy of the object's type would be made and stored in the .cmt
       file for each field read, which is quadratic for many reads of a
       large object. Looking up a field that the type has doesn't change
       the type, and the field's type is instantiated below. *)
    let obj =
      match e with
      | {pexp_desc = Pexp_ident lid; pexp_attributes = []} -> (
        let obj =
          type_ident ~context:None ~deprecated_context:None ~recarg:Rejected
            ~share:true env e lid
        in
        match obj.exp_desc with
        | Texp_ident (_, _, desc) when obj.exp_type == desc.val_type -> re obj
        | _ ->
          (* As [type_exp] does *)
          unify_exp ~context:None env (re obj) (newvar ());
          obj)
      | _ -> type_exp ~context:None env e
    in
    try
      (* Lookup constrains an open object row to contain the field, without
         requiring or adding write capability. *)
      let typ = filter_method env met obj.exp_type in
      let typ = object_field_use_type env typ in
      rue
        {
          exp_desc = Texp_object_get (obj, {met_loc with txt = met});
          exp_loc = loc;
          exp_extra = [];
          exp_type = typ;
          exp_attributes = sexp.pexp_attributes;
          exp_env = env;
        }
    with Unify _ ->
      raise
        (Error
           ( e.pexp_loc,
             env,
             Undefined_method
               (obj.exp_type, met, object_valid_fields env obj.exp_type) )))
  | Pexp_object_set (e, name_loc, svalue) -> (
    let name = String_literal.string_semantic name_loc.txt in
    let obj = type_exp ~context:None env e in
    (* Assignment can add or promote a field only while its object row is
       open. The result distinguishes a missing field from a closed immutable
       field so the two cases retain their respective diagnostics. *)
    let field_typ =
      try Ctype.filter_object_field_for_write env name obj.exp_type
      with Unify _ -> Error Ctype.Owrite_missing
    in
    match field_typ with
    | Error Owrite_missing ->
      raise
        (Error
           ( e.pexp_loc,
             env,
             Undefined_method
               (obj.exp_type, name, object_valid_fields env obj.exp_type) ))
    | Error Owrite_not_mutable ->
      raise (Error (loc, env, Object_field_not_mutable (obj.exp_type, name)))
    | Ok typ ->
      let value = type_object_field_value env svalue typ in
      rue
        {
          exp_desc = Texp_object_set (obj, {name_loc with txt = name}, value);
          exp_loc = loc;
          exp_extra = [];
          exp_type = instance_def (Predef.type_unit ());
          exp_attributes = sexp.pexp_attributes;
          exp_env = env;
        })
  | Pexp_letmodule (name, smodl, sbody) ->
    let ty = newvar () in
    (* remember original level *)
    begin_def ();
    Ident.set_current_time ty.level;
    let context = Typetexp.narrow () in
    let modl = !type_module env smodl in
    let id, new_env = Env.enter_module name.txt modl.mod_type env in
    Ctype.init_def (Ident.current_time ());
    Typetexp.widen context;
    let body = type_expect ~context:None new_env sbody ty_expected in
    (* go back to original level *)
    end_def ();
    (* Unification of body.exp_type with the fresh variable ty
       fails if and only if the prefix condition is violated,
       i.e. if generative types rooted at id show up in the
       type body.exp_type.  Thus, this unification enforces the
       scoping condition on "let module". *)
    (* Note that this code will only be reached if ty_expected
       is a generic type variable, otherwise the error will occur
       above in type_expect *)
    (try Ctype.unify_var new_env ty body.exp_type
     with Unify _ ->
       raise (Error (loc, env, Scoping_let_module (name.txt, body.exp_type))));
    re
      {
        exp_desc = Texp_letmodule (id, name, modl, body);
        exp_loc = loc;
        exp_extra = [];
        exp_type = ty;
        exp_attributes = sexp.pexp_attributes;
        exp_env = env;
      }
  | Pexp_letexception (cd, sbody) ->
    let cd, newenv = Typedecl.transl_exception env cd in
    let body = type_expect ~context:None newenv sbody ty_expected in
    re
      {
        exp_desc = Texp_letexception (cd, body);
        exp_loc = loc;
        exp_extra = [];
        exp_type = body.exp_type;
        exp_attributes = sexp.pexp_attributes;
        exp_env = env;
      }
  | Pexp_assert e ->
    let cond =
      type_expect ~context:(Some AssertCondition) env e (Predef.type_bool ())
    in
    let exp_type =
      match cond.exp_desc with
      | Texp_construct (_, {cstr_name = "false"}, _) -> instance env ty_expected
      | _ -> instance_def (Predef.type_unit ())
    in
    rue
      {
        exp_desc = Texp_assert cond;
        exp_loc = loc;
        exp_extra = [];
        exp_type;
        exp_attributes = sexp.pexp_attributes;
        exp_env = env;
      }
  | Pexp_pack m ->
    let p, nl =
      match Ctype.expand_head env (instance env ty_expected) with
      | {desc = Tpackage (p, nl, _tl)} -> (p, nl)
      | {desc = Tvar _} -> raise (Error (loc, env, Cannot_infer_signature))
      | _ -> raise (Error (loc, env, Not_a_packed_module ty_expected))
    in
    let modl, tl' = !type_package env m p nl in
    rue
      {
        exp_desc = Texp_pack modl;
        exp_loc = loc;
        exp_extra = [];
        exp_type = newty (Tpackage (p, nl, tl'));
        exp_attributes = sexp.pexp_attributes;
        exp_env = env;
      }
  | Pexp_open (ovf, lid, e) ->
    let path, newenv = !type_open ovf env sexp.pexp_loc lid in
    let exp = type_expect ~context:None newenv e ty_expected in
    {
      exp with
      exp_extra =
        (Texp_open (ovf, path, lid, newenv), loc, sexp.pexp_attributes)
        :: exp.exp_extra;
    }
  | Pexp_raw {kind = Raw_expression; source} ->
    raw_expression (Raw_js.of_raw_source source)
  | Pexp_raw {kind = Raw_function; name_loc; source} ->
    ffi ~name_loc (Some (Raw_js.of_raw_source source))
  | Pexp_todo {name_loc; message} ->
    todo ~name_loc
      (Option.bind message Ast_payload.semantic_string_of_expression)
  (* Payloads that the parser did not turn into the nodes above, and those of
     a v0 PPX *)
  | Pexp_extension ({txt = "raw"; loc = name_loc}, payload) -> (
    match Raw_js.of_payload payload with
    | Some source -> raw_expression source
    | None ->
      Loc_report.raise_errorf ~loc:name_loc
        "%%raw extension can only be applied to a string")
  | Pexp_extension ({txt = "ffi"; loc = name_loc}, payload) ->
    ffi ~name_loc (Raw_js.of_payload payload)
  | Pexp_extension ({txt = "todo"; loc = name_loc}, payload) ->
    (* A payload other than a string gives no message. *)
    todo ~name_loc (Ast_payload.semantic_string_of_payload payload)
  | Pexp_extension ext ->
    raise (Error_forward (Builtin_attributes.error_of_extension ext))
  | Pexp_await spromise ->
    let ty_res = newvar () in
    let promise =
      type_expect ~context:(Some Await) env spromise (type_promise ty_res)
    in
    rue
      {
        exp_desc = Texp_await promise;
        exp_loc = loc;
        exp_extra = [];
        exp_type = ty_res;
        exp_attributes = sexp.pexp_attributes;
        exp_env = env;
      }
  | Pexp_jsx_element _ ->
    raise (Error (sexp.pexp_loc, Env.empty, Jsx_not_enabled))

(* Type [type_body] with the locally abstract type [name] in scope: a
   fresh abstract type constructor is entered into the environment, and
   every occurrence of it in the result type is replaced by a type
   variable afterwards. Used for structurally represented locally abstract
   type binders. The result still needs to be unified with the expected type
   by the caller. *)
and type_newtype ~loc ~env ~name (type_body : Env.t -> Typedtree.expression) =
  let ty = newvar () in
  (* remember original level *)
  begin_def ();
  (* Create a fake abstract type declaration for name. *)
  let level = get_current_level () in
  let decl =
    {
      type_params = [];
      type_arity = 0;
      type_kind = Type_abstract;
      type_private = Public;
      type_manifest = None;
      type_variance = [];
      type_newtype_level = Some (level, level);
      type_loc = loc;
      type_attributes = [];
      type_immediate = false;
      type_representation = Boxed;
      type_shape = Unstated;
      type_inlined_types = [];
    }
  in
  Ident.set_current_time ty.level;
  let id, new_env = Env.enter_type name decl env in
  Ctype.init_def (Ident.current_time ());

  let body = type_body new_env in
  (* Replace every instance of this type constructor in the resulting
     type. *)
  let seen = Hashtbl.create 8 in
  let rec replace t =
    if Hashtbl.mem seen t.id then ()
    else (
      Hashtbl.add seen t.id ();
      match t.desc with
      | Tconstr (Path.Pident id', _, _) when id == id' -> link_type t ty
      | _ -> Btype.iter_type_expr replace t)
  in
  let ety = Subst.type_expr Subst.identity body.exp_type in
  replace ety;
  (* back to original level *)
  end_def ();

  (* lower the levels of the result type *)
  (* unify_var env ty ety; *)

  (* Locally abstract type binders affect typing only; they do not introduce
     an expression node in the typed tree. *)
  {body with exp_loc = loc; exp_type = ety}

and type_function ~async loc attrs env ty_expected_
    (sparams : Parsetree.fun_param list) sbody =
  (* Desugar optional-parameter defaults: the parameter becomes a fresh
     [*opt_<label>*] variable and the original pattern is bound in a
     let at the head of the body. The let syntax is kept
     alongside its parameter rather than wrapped into the body here: each
     binding is typed while the parameter environment accumulates left to
     right, so a default only sees the parameters before it (typing it as
     part of the body would let it see every parameter, changing what
     shadowed names refer to). The typed lets are stacked back onto the
     typed body below. *)
  let sparams_bindings =
    List.map
      (fun (p : Parsetree.fun_param) ->
        match p.p_default with
        | None -> (p, None)
        | Some default ->
          let l = p.p_lbl in
          let spat = p.p_pat in
          assert (is_optional l);
          (* default allowed only with optional argument *)
          let opt_name = "*opt_" ^ label_name l ^ "*" in
          let open Ast_helper in
          let default_loc = default.pexp_loc in
          let scases =
            [
              Exp.case
                (Pat.construct ~loc:default_loc
                   (mknoloc Longident.(Ldot (Lident "*predef*", "Some")))
                   (Location.mkloc
                      [Pat.var ~loc:default_loc (mknoloc "*sth*")]
                      default_loc))
                (Exp.ident ~loc:default_loc
                   (mknoloc (Longident.Lident "*sth*")));
              Exp.case
                (Pat.construct ~loc:default_loc
                   (mknoloc Longident.(Ldot (Lident "*predef*", "None")))
                   (Location.mkloc [] default_loc))
                default;
            ]
          in
          let sloc =
            {
              Location.loc_start = spat.ppat_loc.Location.loc_start;
              loc_end = default_loc.Location.loc_end;
              loc_ghost = true;
            }
          in
          let smatch =
            Exp.match_ ~loc:sloc
              (Exp.ident ~loc (mknoloc (Longident.Lident opt_name)))
              scases
          in
          ( {
              p with
              p_default = None;
              p_pat = Pat.var ~loc:sloc (mknoloc opt_name);
            },
            Some (Vb.mk spat smatch) ))
      sparams
  in
  let sparams = List.map fst sparams_bindings in
  let labels = List.map (fun (p : Parsetree.fun_param) -> p.p_lbl) sparams in
  (* When the expected type is already an arrow, check the labels first so a
     mismatch gets the dedicated message; committing the literal's labels via
     unification would produce a generic clash. *)
  (match (expand_head env ty_expected_).desc with
  | Tarrow (exp_params, exp_ret)
    when List.length exp_params = List.length labels ->
    let rec check_labels (params : Parsetree.fun_param list)
        (exp_params : Types.arg list) =
      match (params, exp_params) with
      | [], [] -> ()
      | fp :: rest_fps, p :: rest_params ->
        if Asttypes.same_arg_label fp.p_lbl p.lbl then
          check_labels rest_fps rest_params
        else
          let remainder = newty (Tarrow (p :: rest_params, exp_ret)) in
          let err_loc =
            {loc with Location.loc_start = fp.p_pat.ppat_loc.Location.loc_start}
          in
          raise
            (Error (err_loc, env, Abstract_wrong_label (fp.p_lbl, remainder)))
      | _ -> ()
    in
    check_labels sparams exp_params
  | _ -> ());
  (* Commit the expected type to an arrow of the right shape. *)
  let ty_expected =
    let fun_t =
      newty
        (Tarrow
           ( List.map (fun l -> {Types.lbl = l; typ = newvar ()}) labels,
             if async then type_promise (newvar ()) else newvar () ))
    in
    unify_exp_types ~context:None loc env fun_t ty_expected_;
    fun_t
  in
  let separate = Env.has_local_constraints env in
  if separate then begin_def ();
  let ty_params, ty_res =
    (* [ty_expected] was just committed to an arrow with exactly these
       labels, so it can only expand to an arrow. *)
    match (expand_head env (instance env ty_expected)).desc with
    | Tarrow (params, ret) ->
      (List.map (fun (a : Types.arg) -> a.typ) params, ret)
    | _ -> assert false
  in
  let ty_params =
    List.map2
      (fun l ty_arg ->
        if is_optional l then (
          let tv = newvar () in
          (try unify env ty_arg (type_option tv) with Unify _ -> assert false);
          type_option tv)
        else ty_arg)
      labels ty_params
  in
  if separate then (
    end_def ();
    List.iter generalize_structure ty_params;
    generalize_structure ty_res);
  (* Type the parameter patterns and the body; this specializes what
     [type_cases] does for the one-pattern-no-guard case, with parameter
     environments accumulating left to right and the body typed once. *)
  let patterns = List.map (fun (p : Parsetree.fun_param) -> p.p_pat) sparams in
  let contains_polyvars = List.exists contains_polymorphic_variant patterns in
  let has_gadts = List.exists (contains_gadt env) patterns in
  let synth_cases rhs =
    List.map
      (fun spat ->
        {Parsetree.pc_bar = None; pc_lhs = spat; pc_guard = None; pc_rhs = rhs})
      patterns
  in
  let ty_res, env =
    if has_gadts then
      (correct_levels ty_res, duplicate_ident_types (synth_cases sbody) env)
    else (ty_res, env)
  in
  (* The body of an async function has the type its promise resolves to. *)
  let ty_body =
    if async then
      (* [ty_expected] was committed to return a promise. *)
      match (expand_head env ty_res).desc with
      | Tconstr (path, [ty], _) when Path.same path Predef.path_promise -> ty
      | _ -> assert false
    else ty_res
  in
  let rec is_var spat =
    match spat.Parsetree.ppat_desc with
    | Ppat_any | Ppat_var _ -> true
    | Ppat_alias (spat, _) -> is_var spat
    | _ -> false
  in
  let init_env () =
    begin_def ();
    Ident.set_current_time (get_current_level ());
    let lev = Ident.current_time () in
    Ctype.init_def (lev + 1000);
    (* up to 1000 existentials *)
    (lev, Env.add_gadt_instance_level lev env)
  in
  let lev, env =
    if has_gadts then init_env () else (get_current_level (), env)
  in
  let rec type_params typed_acc env unpacks_acc defaults_acc
      (params : (Parsetree.fun_param * Parsetree.value_binding option) list) tys
      =
    match (params, tys) with
    | [], [] -> (List.rev typed_acc, env, unpacks_acc, List.rev defaults_acc)
    | (p, default_binding) :: rest_params, ty_arg :: rest_tys ->
      let spat = p.p_pat in
      let erase_either =
        contains_polymorphic_variant spat && contains_variant_either ty_arg
      in
      let ty_arg_c =
        if has_gadts || erase_either then correct_levels ty_arg else ty_arg
      in
      let propagate =
        has_gadts || (repr ty_arg_c).level = generic_level || not (is_var spat)
      in
      if propagate then begin_def ();
      let pattern_force = ref [] in
      let pat, ext_env, force, unpacks =
        let partial = if erase_either then Some false else None in
        let ty_arg_i = instance ?partial env ty_arg_c in
        type_pattern ~lev env spat ty_arg_i
      in
      pattern_force := force @ !pattern_force;
      let ty_arg' = newvar () in
      unify_pat ext_env pat ty_arg';
      if has_variants pat then (
        Parmatch.pressure_variants env [pat];
        iter_pattern finalize_variant pat);
      List.iter (fun f -> f ()) !pattern_force;
      if propagate || erase_either then
        unify_pat ext_env pat (instance env ty_arg_c);
      if propagate then (
        iter_pattern (fun {pat_type = t} -> unify_var env t (newvar ())) pat;
        end_def ();
        iter_pattern (fun {pat_type = t} -> generalize t) pat);
      (* Type this parameter's default binding (if any) before any later
         parameter enters the environment, mirroring the curried per-level
         typing this replaced: a default sees only the parameters to its
         left, and its pattern's bindings are in scope for what follows. *)
      let pat, ext_env, unpacks, defaults_acc, opt_param =
        match default_binding with
        | None -> (pat, ext_env, unpacks, defaults_acc, None)
        | Some vb ->
          let let_env = ext_env in
          let pat_exp_list, ext_env, let_unpacks =
            type_let ~context:None ~optional_default:true ext_env Nonrecursive
              [vb] true
          in
          (* The pattern binds the option carrier under an unspellable name
             ([*opt_<label>*]), which typing needs so that user code can
             neither reference nor shadow it. Everything mentioning the
             carrier has been typed at this point: replace it with a fresh
             user-legible parameter ident derived from the label, both at its
             binder and at its single use, the scrutinee of the synthetic
             match. The carrier then never reaches the lambda layer. *)
          let param_id = Ident.create (label_name p.p_lbl ^ "Opt") in
          let pat =
            match pat.pat_desc with
            | Tpat_var (_, name) ->
              {
                pat with
                pat_desc =
                  Tpat_var (param_id, {name with txt = Ident.name param_id});
              }
            | _ -> assert false
          in
          let pat_exp_list =
            match pat_exp_list with
            | [
             ({
                vb_expr =
                  {
                    exp_desc =
                      Texp_match
                        ( ({exp_desc = Texp_ident (Path.Pident _, lid, vd)} as
                           scrut),
                          cases,
                          exn_cases,
                          m_partial );
                  } as vb_expr;
              } as vb);
            ] ->
              [
                {
                  vb with
                  vb_expr =
                    {
                      vb_expr with
                      exp_desc =
                        Texp_match
                          ( {
                              scrut with
                              exp_desc =
                                Texp_ident (Path.Pident param_id, lid, vd);
                            },
                            cases,
                            exn_cases,
                            m_partial );
                    };
                };
              ]
            | _ -> assert false
          in
          ( pat,
            ext_env,
            unpacks @ let_unpacks,
            (pat_exp_list, let_env) :: defaults_acc,
            Some param_id )
      in
      type_params
        ((p, opt_param, pat, ty_arg_c) :: typed_acc)
        ext_env (unpacks_acc @ unpacks) defaults_acc rest_params rest_tys
    | _ -> assert false
  in
  let typed_params, body_env, unpacks, default_lets =
    with_reset_control_flow (fun () ->
        type_params [] env [] [] sparams_bindings ty_params)
  in
  let body_exp =
    with_reset_control_flow (fun () ->
        let sbody = wrap_unpacks sbody unpacks in
        let ty_body' = if has_gadts then correct_levels ty_body else ty_body in
        let exp = type_expect ~context:None body_env sbody ty_body' in
        {exp with exp_type = instance env ty_body'})
  in
  (if has_gadts then
     let ty_body' = instance env ty_body in
     unify_exp ~context:None env body_exp ty_body');
  (* Stack the typed default bindings back onto the body, leftmost parameter
     outermost — the same let shape [type_expect] would have produced had the
     lets been part of the body's syntax. *)
  let body_exp =
    List.fold_right
      (fun (pat_exp_list, let_env) inner ->
        re
          {
            exp_desc = Texp_let (Nonrecursive, pat_exp_list, inner);
            exp_loc = loc;
            exp_extra = [];
            exp_type = inner.exp_type;
            exp_attributes = [];
            exp_env = let_env;
          })
      default_lets body_exp
  in
  let needs_exhaust_check =
    List.exists
      (fun ((p : Parsetree.fun_param), _, _, _) -> not (is_var p.p_pat))
      typed_params
  in
  let do_init = has_gadts || needs_exhaust_check in
  let lev, env = if do_init && not has_gadts then init_env () else (lev, env) in
  let tparams =
    List.map
      (fun ((p : Parsetree.fun_param), opt_param, pat, ty_arg_c) ->
        let case = {c_lhs = pat; c_guard = None; c_rhs = body_exp} in
        let ty_arg_check =
          if do_init then
            (* Hack: use for_saving to copy variables too *)
            Subst.type_expr (Subst.for_saving Subst.identity) ty_arg_c
          else ty_arg_c
        in
        let partial = check_partial ~lev env ty_arg_check loc [case] in
        let unused_check () =
          check_absent_variant env pat;
          check_unused ~lev env (instance env ty_arg_check) [case]
        in
        if contains_polyvars || do_init then
          Delayed_checks.add_delayed_check unused_check
        else unused_check ();
        let fp_param =
          match opt_param with
          | Some id -> id
          | None -> name_pattern "param" [case]
        in
        {
          fp_lbl = p.p_lbl;
          fp_param;
          fp_pat = pat;
          fp_partial = partial;
          fp_has_default = opt_param <> None;
        })
      typed_params
  in
  if do_init then (
    end_def ();
    (* Ensure that existential types do not escape *)
    unify_exp_types ~context:None loc env (instance env ty_res) (newvar ()));
  let exp_type =
    instance env
      (newgenty
         (Tarrow
            ( List.map2
                (fun l ty_arg -> {Types.lbl = l; typ = ty_arg})
                labels ty_params,
              ty_res )))
  in
  re
    {
      exp_desc = Texp_function {params = tparams; body = body_exp; async};
      exp_loc = loc;
      exp_extra = [];
      exp_type;
      exp_attributes = attrs;
      exp_env = env;
    }

and type_label_access env srecord lid =
  let record = type_exp ~context:None ~recarg:Allowed env srecord in
  let ty_exp = record.exp_type in
  (match (expand_head env ty_exp).desc with
  | Tconstr (path, _, _) when Path.same path Predef.path_dict ->
    (* [someDict.name]: point to [Dict.get] *)
    raise (Error (lid.loc, env, Field_access_on_dict_type))
  | _ -> ());
  let opath =
    try
      match extract_concrete_typedecl env ty_exp with
      | p0, p, {type_kind = Type_record _} -> Some (p0, p)
      | _ -> None
    with Not_found -> None
  in
  let labels = Typetexp.find_all_labels env lid.loc lid.txt in
  let label =
    wrap_disambiguate "This expression has" ty_exp
      (Label.disambiguate ~from_type:ty_exp lid env opath)
      labels
  in
  (record, label, opath)

(* Introduce the right-hand side of an object-field assignment at the field's
   scheme. A polymorphic field accepts only a value at least as general as the
   scheme: type the value at a fixed instance, verify generality with
   [check_univars], then replace the expression type with an ordinary instance.
   [type_label_exp] for record labels and [type_let] for polymorphic annotations
   use the same discipline. With no quantified variables, introduction and
   elimination coincide. [type_label_exp] also retries an expansive value
   without type propagation (PR#4862); that label-specific completeness
   recovery is not part of scheme introduction and is not used here. *)
and type_object_field_value env svalue typ =
  match (Ctype.repr typ).desc with
  | Tpoly (ty, (_ :: _ as tl)) ->
    begin_def ();
    let vars, ty' = instance_poly ~fixed:true tl ty in
    let value = type_expect ~context:None env svalue ty' in
    end_def ();
    check_univars env true "field value" value typ vars;
    {value with exp_type = instance env value.exp_type}
  | _ ->
    let typ = object_field_use_type env typ in
    type_expect ~context:None env svalue typ

(* Typing format strings for printing or reading.
   These formats are used by functions in modules Printf, Format, and Scanf.
   (Handling of * modifiers contributed by Thorsten Ohl.) *)
and type_label_exp ~call_context create env loc ty_expected
    (lid, label, sarg, opt) =
  (* Here also ty_expected may be at generic_level *)
  begin_def ();
  let separate = Env.has_local_constraints env in
  if separate then (
    begin_def ();
    begin_def ());
  let vars, ty_arg, ty_res = instance_label true label in
  if separate then (
    end_def ();
    (* Generalize label information *)
    generalize_structure ty_arg;
    generalize_structure ty_res);
  (try unify env (instance_def ty_res) (instance env ty_expected)
   with Unify trace ->
     raise (Error (lid.loc, env, Label_mismatch (lid.txt, trace))));
  (* Instantiate so that we can generalize internal nodes *)
  let ty_arg = instance_def ty_arg in
  if separate then (
    end_def ();
    (* Generalize information merged from ty_expected *)
    generalize_structure ty_arg);
  if label.lbl_private = Private && create then
    raise (Error (loc, env, Private_type ty_expected));
  let arg =
    let snap = if vars = [] then None else Some (Btype.snapshot ()) in
    let field_name = Longident.last lid.txt in
    let field_context =
      match call_context with
      | `SetRecordField -> Some (Error_message_utils.SetRecordField field_name)
      | `Regular jsx ->
        Some
          (Error_message_utils.RecordField
             {jsx; record_type = ty_expected; field_name; optional = false})
    in
    let arg =
      type_argument ~context:field_context env sarg ty_arg (instance env ty_arg)
    in
    end_def ();
    try
      check_univars env (vars <> []) "field value" arg label.lbl_arg vars;
      arg
    with exn when not (is_nonexpansive arg) -> (
      try
        (* Try to retype without propagating ty_arg, cf PR#4862. The first
           attempt reported the warnings. *)
        Option.iter Btype.backtrack snap;
        begin_def ();
        let arg =
          Warnings.without_warnings (fun () ->
              type_exp ~context:field_context env sarg)
        in
        end_def ();
        generalize_expansive env arg.exp_type;
        unify_exp ~context:field_context env arg ty_arg;
        check_univars env false "field value" arg label.lbl_arg vars;
        arg
      with
      | Error (_, _, Less_general _) as e -> raise e
      | _ -> raise exn (* In case of failure return the first error *))
  in
  (lid, label, {arg with exp_type = instance env arg.exp_type}, opt)

and type_argument ~context ?recarg env sarg ty_expected' ty_expected =
  let texp = type_expect ~context ?recarg env sarg ty_expected' in
  unify_exp ~context env texp ty_expected;
  texp

(** This is ad-hoc translation for unifying specific primitive operations
     See [Unified_ops] module for detailed explanation.
  *)
and translate_unified_ops (env : Env.t) (funct : Typedtree.expression)
    (sargs : sargs) : (targs * Types.type_expr) option =
  match funct.exp_desc with
  | Texp_ident (path, _, _) -> (
    let entry = Hashtbl.find_opt Unified_ops.index_by_path (Path.name path) in
    match (entry, sargs) with
    | Some {form = Unary; specialization}, [(lhs_label, lhs_expr)] ->
      let lhs = type_exp ~context:None env lhs_expr in
      let lhs_type = expand_head env lhs.exp_type in
      let result_type =
        match (lhs_type.desc, specialization) with
        | Tconstr (path, _, _), _ when Path.same path Predef.path_int ->
          instance_def (Predef.type_int ())
        | Tconstr (path, _, _), {bool = Some _}
          when Path.same path Predef.path_bool ->
          instance_def (Predef.type_bool ())
        | Tconstr (path, _, _), {float = Some _}
          when Path.same path Predef.path_float ->
          instance_def (Predef.type_float ())
        | Tconstr (path, _, _), {bigint = Some _}
          when Path.same path Predef.path_bigint ->
          instance_def (Predef.type_bigint ())
        | Tconstr (path, _, _), {string = Some _}
          when Path.same path Predef.path_string ->
          instance_def (Predef.type_string ())
        | _ -> (
          try
            unify env lhs_type (instance_def (Predef.type_int ()));
            instance_def (Predef.type_int ())
          with Ctype.Unify trace ->
            raise
              (Error (lhs.exp_loc, env, Expr_type_clash {trace; context = None}))
          )
      in
      let targs = [(lhs_label, Some lhs)] in
      Some (targs, result_type)
    | ( Some {form = Binary; specialization},
        [(lhs_label, lhs_expr); (rhs_label, rhs_expr)] ) ->
      let lhs = type_exp ~context:None env lhs_expr in
      let lhs_type = expand_head env lhs.exp_type in
      let rhs = type_exp ~context:None env rhs_expr in
      let rhs_type = expand_head env rhs.exp_type in
      (* Gives the operand [typed], typed from [sexp], the type [ty]. Typing it
         again would type nested operands once more at each level, and report
         their diagnostics again. Only when [ty] does not fit is it typed
         again, against [ty], for the error message that gives. *)
      let expect typed sexp ty =
        let snapshot = Btype.snapshot () in
        try
          (* An instance: [ty] is the shared predefined type *)
          unify env typed.exp_type (instance_def ty);
          typed
        with Ctype.Unify _ ->
          Btype.backtrack snapshot;
          Warnings.without_warnings (fun () ->
              type_expect ~context:None env sexp ty)
      in
      let lhs, rhs, result_type =
        (* Rule 1. Try unifying to lhs *)
        match (lhs_type.desc, specialization) with
        | Tconstr (path, _, _), _ when Path.same path Predef.path_int ->
          let rhs = expect rhs rhs_expr (Predef.type_int ()) in
          (lhs, rhs, instance_def (Predef.type_int ()))
        | Tconstr (path, _, _), {bool = Some _}
          when Path.same path Predef.path_bool ->
          let rhs = expect rhs rhs_expr (Predef.type_bool ()) in
          (lhs, rhs, instance_def (Predef.type_bool ()))
        | Tconstr (path, _, _), {float = Some _}
          when Path.same path Predef.path_float ->
          let rhs = expect rhs rhs_expr (Predef.type_float ()) in
          (lhs, rhs, instance_def (Predef.type_float ()))
        | Tconstr (path, _, _), {bigint = Some _}
          when Path.same path Predef.path_bigint ->
          let rhs = expect rhs rhs_expr (Predef.type_bigint ()) in
          (lhs, rhs, instance_def (Predef.type_bigint ()))
        | Tconstr (path, _, _), {string = Some _}
          when Path.same path Predef.path_string ->
          let rhs = expect rhs rhs_expr (Predef.type_string ()) in
          (lhs, rhs, instance_def (Predef.type_string ()))
        | _ -> (
          (* Rule 2. Try unifying to rhs *)
          match (rhs_type.desc, specialization) with
          | Tconstr (path, _, _), _ when Path.same path Predef.path_int ->
            let lhs = expect lhs lhs_expr (Predef.type_int ()) in
            (lhs, rhs, instance_def (Predef.type_int ()))
          | Tconstr (path, _, _), {bool = Some _}
            when Path.same path Predef.path_bool ->
            let lhs = expect lhs lhs_expr (Predef.type_bool ()) in
            (lhs, rhs, instance_def (Predef.type_bool ()))
          | Tconstr (path, _, _), {float = Some _}
            when Path.same path Predef.path_float ->
            let lhs = expect lhs lhs_expr (Predef.type_float ()) in
            (lhs, rhs, instance_def (Predef.type_float ()))
          | Tconstr (path, _, _), {bigint = Some _}
            when Path.same path Predef.path_bigint ->
            let lhs = expect lhs lhs_expr (Predef.type_bigint ()) in
            (lhs, rhs, instance_def (Predef.type_bigint ()))
          | Tconstr (path, _, _), {string = Some _}
            when Path.same path Predef.path_string ->
            let lhs = expect lhs lhs_expr (Predef.type_string ()) in
            (lhs, rhs, instance_def (Predef.type_string ()))
          | _ ->
            (* Rule 3. Fallback to int *)
            let lhs = expect lhs lhs_expr (Predef.type_int ()) in
            let rhs = expect rhs rhs_expr (Predef.type_int ()) in
            (lhs, rhs, instance_def (Predef.type_int ())))
      in
      let targs = [(lhs_label, Some lhs); (rhs_label, Some rhs)] in
      Some (targs, result_type)
    | _ -> None)
  | _ -> None

and type_application ~context total_app env funct (sargs : sargs) :
    targs * Types.type_expr * bool =
  match sargs with
  (* Special case for ignore: avoid discarding warning *)
  | [(Nolabel, sarg)] when is_ignore ~env funct ->
    let ty_args, ty_res =
      filter_arrow_n ~env (instance env funct.exp_type) [Nolabel]
    in
    let ty_arg = List.hd ty_args in
    let exp = type_expect ~context env sarg ty_arg in
    (match (expand_head env exp.exp_type).desc with
    | Tarrow _ when not total_app ->
      Loc_report.prerr_warning exp.exp_loc Warnings.Partial_application
    | Tvar _ ->
      Delayed_checks.add_delayed_check (fun () ->
          check_application_result env exp)
    | _ -> ());
    ([(Nolabel, Some exp)], ty_res, false)
  | _ -> (
    (* If the function type is still a variable and this is a total
       application, commit it to an arrow matching the call site: this is
       how parameter count and labels are inferred for unannotated function
       parameters. *)
    (match (expand_head env funct.exp_type).desc with
    | Tvar _ when total_app ->
      let ty_fun = expand_head env funct.exp_type in
      let params =
        List.map (fun (l1, _) -> {Types.lbl = l1; typ = newvar ()}) sargs
      in
      let ty_ret = newvar () in
      if
        ty_fun.level >= ty_ret.level
        && not (is_identity_coercion funct.exp_desc)
      then
        List.iter
          (fun (_, sarg1) ->
            Loc_report.prerr_warning sarg1.pexp_loc Warnings.Unused_argument)
          sargs;
      unify env ty_fun (newty (Tarrow (params, ty_ret)))
    | _ -> ());
    match (expand_head env funct.exp_type).desc with
    | Tarrow (params, ty_ret) ->
      let arity = List.length params in
      let nargs = List.length sargs in
      let mk_arity_mismatch_error expected_arity =
        Error
          ( funct.exp_loc,
            env,
            Uncurried_arity_mismatch
              {
                function_type = funct.exp_type;
                expected_arity;
                provided_arity = nargs;
                provided_args = sargs |> List.map (fun (a, _) -> a);
                function_name = extract_function_name funct;
              } )
      in
      if total_app && nargs > arity then raise (mk_arity_mismatch_error arity);
      let lv = (expand_head env funct.exp_type).level in
      (* Match every parameter, in order, against the syntactic arguments,
         commuting labeled arguments as needed. *)
      let remaining = ref sargs in
      let rev_args = ref [] in
      let omitted = ref [] in
      let ignored = ref [] in
      List.iter
        (fun ({lbl = l; typ = ty} : Types.arg) ->
          let name = label_name l and optional = is_optional l in
          match extract_label name !remaining with
          | Some (l', sarg0, rest) ->
            remaining := rest;
            if (not optional) && is_optional l' then
              Loc_report.prerr_warning sarg0.pexp_loc
                (Warnings.Nonoptional_label (Printtyp.string_of_label l));
            let argument_context =
              match (context, !rev_args) with
              | Some JsxComponent, [] -> Some JsxComponent
              | Some JsxComponent, _ ->
                type_clash_context_for_function_argument ~label:l' None sarg0
              | _ ->
                type_clash_context_for_function_argument ~label:l' context sarg0
            in
            let thunk =
              if (not optional) || is_optional l' then fun () ->
                type_argument ~context:argument_context env sarg0 ty
                  (instance env ty)
              else fun () ->
                option_some
                  (type_argument
                     ~context:
                       (Some
                          (FunctionArgument
                             {
                               optional = true;
                               name =
                                 (match l' with
                                 | Nolabel -> None
                                 | Optional l | Labelled l -> Some l.txt);
                             }))
                     env sarg0
                     (extract_option_type env ty)
                     (extract_option_type env (instance env ty)))
            in
            rev_args := (l, Some thunk) :: !rev_args
          | None ->
            if optional && (total_app || label_assoc Nolabel !remaining) then (
              ignored := (l, ty, lv) :: !ignored;
              rev_args :=
                (l, Some (fun () -> option_none (instance env ty) Location.none))
                :: !rev_args)
            else (
              omitted := {Types.lbl = l; typ = ty} :: !omitted;
              (* When the parameter was skipped over by a later labeled
                 argument, keep a placeholder so the eta-expansion of a
                 partial application preserves the parameter's position;
                 trailing unprovided parameters need none. *)
              if !remaining <> [] then rev_args := (l, None) :: !rev_args))
        params;
      (* Leftover syntactic arguments *)
      (match !remaining with
      | [] -> ()
      | [
       (Nolabel, {pexp_desc = Pexp_construct ({txt = Lident "()"}, {txt = []})});
      ]
        when total_app && !omitted = [] && !rev_args <> []
             && List.length !rev_args = List.length !ignored ->
        (* foo() treated as empty application if all args are optional
           (hence ignored) *)
        remaining := []
      | (l1, sarg1) :: _ -> (
        let ty_res =
          let extra_params =
            List.rev !omitted
            @ List.rev_map
                (fun (l, ty, _) -> {Types.lbl = l; typ = ty})
                !ignored
          in
          match extra_params with
          | [] -> ty_ret
          | _ -> newty (Tarrow (extra_params, ty_ret))
        in
        match (expand_head env ty_res).desc with
        | Tarrow _ ->
          if List.length !rev_args >= arity then
            raise
              (Error
                 (sarg1.pexp_loc, env, Apply_wrong_label (l1, funct.exp_type)))
          else
            raise (Error (sarg1.pexp_loc, env, Apply_wrong_label (l1, ty_res)))
        | _ ->
          raise
            (Error
               ( funct.exp_loc,
                 env,
                 Apply_non_function (expand_head env funct.exp_type) ))));
      (* Force the argument thunks in parameter order *)
      let targs =
        List.rev !rev_args
        |> List.map (fun (l, thunk) ->
            match thunk with
            | None -> (l, None)
            | Some f -> (l, Some (f ())))
      in
      let provided = List.length !ignored + nargs in
      let newarity = arity - provided in
      let fully_applied = newarity <= 0 in
      if total_app && not fully_applied then
        raise (mk_arity_mismatch_error (nargs + newarity));
      let ret_t =
        if fully_applied && !omitted = [] then instance env ty_ret
        else instance env (newty2 lv (Tarrow (List.rev !omitted, ty_ret)))
      in
      (targs, ret_t, fully_applied)
    | Tvar _ ->
      (* partial application of a function whose type is unknown *)
      raise
        (Error
           ( funct.exp_loc,
             env,
             Apply_non_function (expand_head env funct.exp_type) ))
    | _ ->
      raise
        (Error
           ( funct.exp_loc,
             env,
             Apply_non_function (expand_head env funct.exp_type) )))

and type_construct ~context env loc lid sargs ty_expected attrs =
  let opath =
    try
      let p0, p, _ = extract_concrete_variant env ty_expected in
      Some (p0, p)
    with Not_found -> None
  in
  let constrs = Typetexp.find_all_constructors env lid.loc lid.txt in
  let constr =
    wrap_disambiguate "This variant expression is expected to have" ty_expected
      (Constructor.disambiguate lid env opath)
      constrs
  in
  Env.mark_constructor Env.Positive env (Longident.last lid.txt) constr;
  Builtin_attributes.check_deprecated loc constr.cstr_attributes
    constr.cstr_name;
  let sargs = normalize_constructor_expr_args ~arity:constr.cstr_arity sargs in
  if List.length sargs <> constr.cstr_arity then
    raise
      (Error
         ( loc,
           env,
           Constructor_arity_mismatch
             {
               name = lid.txt;
               constuctor = constr;
               expected = constr.cstr_arity;
               provided = List.length sargs;
             } ));
  let separate = Env.has_local_constraints env in
  if separate then (
    begin_def ();
    begin_def ());
  let ty_args, ty_res = instance_constructor constr in
  let texp =
    re
      {
        exp_desc = Texp_construct (lid, constr, []);
        exp_loc = loc;
        exp_extra = [];
        exp_type = ty_res;
        exp_attributes = attrs;
        exp_env = env;
      }
  in
  (* Forward context if this is a Some constructor injected (meaning it's
    an optional field) *)
  let context =
    match lid.txt with
    | Longident.Ldot (Lident "*predef*", "Some") -> (
      match context with
      | Some (RecordField {record_type; jsx; field_name}) ->
        Some
          (Error_message_utils.RecordField
             {record_type; jsx; field_name; optional = true})
      | _ -> None)
    | _ -> None
  in
  if separate then (
    end_def ();
    generalize_structure ty_res;
    unify_exp ~context env
      {texp with exp_type = instance_def ty_res}
      (instance env ty_expected);
    end_def ();
    List.iter generalize_structure ty_args;
    generalize_structure ty_res);
  let ty_args0, ty_res =
    match instance_list env (ty_res :: ty_args) with
    | t :: tl -> (tl, t)
    | _ -> assert false
  in
  let texp = {texp with exp_type = ty_res} in
  if not separate then unify_exp ~context env texp (instance env ty_expected);
  let recarg =
    match constr.cstr_inlined with
    | None -> Rejected
    | Some _ -> (
      match sargs with
      | [
       {
         pexp_desc =
           ( Pexp_ident _
           | Pexp_record (_, (Some {pexp_desc = Pexp_ident _} | None)) );
       };
      ] ->
        Required
      | _ -> raise (Error (loc, env, Inlined_record_expected)))
  in
  let args =
    List.map2
      (fun e (t, t0) -> type_argument ~context ~recarg env e t t0)
      sargs
      (List.combine ty_args ty_args0)
  in
  if constr.cstr_private = Private then
    raise (Error (loc, env, Private_type ty_res));
  (* NOTE: shouldn't we call "re" on this final expression? -- AF *)
  {texp with exp_desc = Texp_construct (lid, constr, args)}

(* Typing of statements (expressions whose values are discarded) *)

and type_statement ?(nonreturning_warning = true) ~context env sexp =
  let loc = (final_subexpression sexp).pexp_loc in
  begin_def ();
  let exp = type_exp ~context env sexp in
  end_def ();
  let ty = expand_head env exp.exp_type and tv = newvar () in
  if nonreturning_warning && is_Tvar ty && ty.level > tv.level then
    Loc_report.prerr_warning loc Warnings.Nonreturning_statement;
  let expected_ty = instance_def (Predef.type_unit ()) in
  let context = type_clash_context_in_statement sexp in
  unify_exp ~context env exp expected_ty;
  exp

(* Typing of match cases *)

and type_cases ~(call_context : [`LetUnwrap | `Switch | `Function | `Try]) env
    ty_arg ty_res partial_flag loc caselist : _ * Typedtree.partial =
  (* ty_arg is _fully_ generalized *)
  let patterns = List.map (fun {pc_lhs = p} -> p) caselist in
  let contains_polyvars = List.exists contains_polymorphic_variant patterns in
  let erase_either = contains_polyvars && contains_variant_either ty_arg
  and has_gadts = List.exists (contains_gadt env) patterns in
  (*  prerr_endline ( if has_gadts then "contains gadt" else "no gadt"); *)
  let ty_arg =
    if has_gadts || erase_either then correct_levels ty_arg else ty_arg
  and ty_res, env =
    if has_gadts then (correct_levels ty_res, duplicate_ident_types caselist env)
    else (ty_res, env)
  in
  let rec is_var spat =
    match spat.ppat_desc with
    | Ppat_any | Ppat_var _ -> true
    | Ppat_alias (spat, _) -> is_var spat
    | _ -> false
  in
  let needs_exhaust_check =
    match caselist with
    | [{pc_lhs}] when is_var pc_lhs -> false
    | _ -> true
  in
  let init_env () =
    (* raise level for existentials *)
    begin_def ();
    Ident.set_current_time (get_current_level ());
    let lev = Ident.current_time () in
    Ctype.init_def (lev + 1000);
    (* up to 1000 existentials *)
    (lev, Env.add_gadt_instance_level lev env)
  in
  let lev, env =
    if has_gadts then init_env () else (get_current_level (), env)
  in
  (* Do we need to propagate polymorphism *)
  let propagate =
    has_gadts
    || (repr ty_arg).level = generic_level
    ||
    match caselist with
    | [{pc_lhs}] when is_var pc_lhs -> false
    | _ -> true
  in
  if propagate then begin_def ();
  (* propagation of the argument *)
  let pattern_force = ref [] in
  let pat_env_list =
    List.map
      (fun {pc_lhs} ->
        let pat, ext_env, force, unpacks =
          let partial = if erase_either then Some false else None in
          let ty_arg = instance ?partial env ty_arg in
          type_pattern ~lev env pc_lhs ty_arg
        in
        pattern_force := force @ !pattern_force;
        (pat, (ext_env, unpacks)))
      caselist
  in
  (* Unify all cases (delayed to keep it order-free) *)
  let ty_arg' = newvar () in
  let unify_pats ty =
    List.iter (fun (pat, (ext_env, _)) -> unify_pat ext_env pat ty) pat_env_list
  in
  unify_pats ty_arg';
  (* Check for polymorphic variants to close *)
  let patl = List.map fst pat_env_list in
  if List.exists has_variants patl then (
    Parmatch.pressure_variants env patl;
    List.iter (iter_pattern finalize_variant) patl);
  (* `Contaminating' unifications start here *)
  List.iter (fun f -> f ()) !pattern_force;
  (* Post-processing and generalization *)
  if propagate || erase_either then unify_pats (instance env ty_arg);
  if propagate then (
    List.iter
      (iter_pattern (fun {pat_type = t} -> unify_var env t (newvar ())))
      patl;
    end_def ();
    List.iter (iter_pattern (fun {pat_type = t} -> generalize t)) patl);
  (* type bodies *)
  let cases =
    List.map2
      (fun (pat, (ext_env, unpacks)) {pc_lhs; pc_guard; pc_rhs} ->
        let sexp = wrap_unpacks pc_rhs unpacks in
        let ty_res' =
          if contains_gadt env pc_lhs then correct_levels ty_res else ty_res
        in
        let guard =
          match pc_guard with
          | None -> None
          | Some scond ->
            Some
              (type_expect ~context:(Some IfCondition) ext_env
                 (wrap_unpacks scond unpacks)
                 (Predef.type_bool ()))
        in
        let exp =
          type_expect
            ~context:
              (match call_context with
              | `Switch -> Some SwitchReturn
              | `Try -> Some TryReturn
              | `LetUnwrap -> Some LetUnwrapReturn
              | `Function -> None)
            ext_env sexp ty_res'
        in
        {
          c_lhs = pat;
          c_guard = guard;
          c_rhs = {exp with exp_type = instance env ty_res'};
        })
      pat_env_list caselist
  in
  (if has_gadts then
     let ty_res' = instance env ty_res in
     List.iter (fun c -> unify_exp ~context:None env c.c_rhs ty_res') cases);
  let do_init = has_gadts || needs_exhaust_check in
  let lev, env = if do_init && not has_gadts then init_env () else (lev, env) in
  let ty_arg_check =
    if do_init then
      (* Hack: use for_saving to copy variables too *)
      Subst.type_expr (Subst.for_saving Subst.identity) ty_arg
    else ty_arg
  in
  let partial =
    if partial_flag then check_partial ~lev env ty_arg_check loc cases
    else Partial
  in
  let unused_check () =
    List.iter (fun (pat, (env, _)) -> check_absent_variant env pat) pat_env_list;
    check_unused ~lev env (instance env ty_arg_check) cases;
    Parmatch.check_ambiguous_bindings cases
  in
  if contains_polyvars || do_init then
    Delayed_checks.add_delayed_check unused_check
  else unused_check ();
  (* Check for unused cases, do not delay because of gadts *)
  if do_init then (
    end_def ();
    (* Ensure that existential types do not escape *)
    unify_exp_types ~context:None loc env (instance env ty_res) (newvar ()));
  (cases, partial)

(* Typing of let bindings *)

(* [optional_default] marks the let that binds an optional parameter's
   default, which [type_function] synthesizes: its variables are parameters
   from the user's point of view, so an unused one gets the strict (parameter)
   warning, and its match on the option gets function-style diagnostics. *)
and type_let ~context ?(check = fun s -> Warnings.Unused_var s)
    ?(check_strict = fun s -> Warnings.Unused_var_strict s)
    ?(optional_default = false) env rec_flag spat_sexp_list allow =
  let spat_sexp_list =
    List.map
      (fun (vb : Parsetree.value_binding) ->
        match vb.pvb_constraint with
        | None -> vb
        | Some {pvc_newtypes; pvc_type} ->
          let loc = vb.pvb_loc in
          let poly =
            Ast_helper.Typ.poly ~loc pvc_newtypes
              (Ast_varify.varify_constructors pvc_newtypes pvc_type)
          in
          {vb with pvb_pat = Ast_helper.Pat.constraint_ ~loc vb.pvb_pat poly})
      spat_sexp_list
  in
  begin_def ();
  let check = if optional_default then check_strict else check in

  let spatl =
    List.map
      (fun {pvb_pat = spat; pvb_attributes = attrs} -> (attrs, spat))
      spat_sexp_list
  in
  let nvs = List.map (fun _ -> newvar ()) spatl in
  let pat_list, new_env, force, unpacks =
    type_pattern_list env spatl nvs allow
  in
  let attrs_list = List.map fst spatl in
  let is_recursive = rec_flag = Recursive in
  (* If recursive, first unify with an approximation of the expression *)
  if is_recursive then
    List.iter2
      (fun pat binding ->
        let pat =
          match pat.pat_type.desc with
          | Tpoly (ty, tl) ->
            {
              pat with
              pat_type = snd (instance_poly ~keep_names:true ~fixed:false tl ty);
            }
          | _ -> pat
        in
        let local_names =
          match binding.pvb_constraint with
          | None -> []
          | Some {pvc_newtypes} -> List.map (fun {txt} -> txt) pvc_newtypes
        in
        unify_pat env pat (type_approx ~local_names env binding.pvb_expr))
      pat_list spat_sexp_list;
  (* Polymorphic variant processing *)
  List.iter
    (fun pat ->
      if has_variants pat then (
        Parmatch.pressure_variants env [pat];
        iter_pattern finalize_variant pat))
    pat_list;
  (* Only bind pattern variables after generalizing *)
  List.iter (fun f -> f ()) force;
  let exp_env = if is_recursive then new_env else env in

  let current_slot = ref None in
  let rec_needed = ref false in
  let warn_about_unused_bindings =
    List.exists
      (fun attrs ->
        Builtin_attributes.replay_warning_scope attrs (fun () ->
            Warnings.is_active (check "")
            || Warnings.is_active (check_strict "")
            || (is_recursive && Warnings.is_active Warnings.Unused_rec_flag)))
      attrs_list
  in
  let pat_slot_list =
    (* Algorithm to detect unused declarations in recursive bindings:
       - During type checking of the definitions, we capture the 'value_used'
         events on the bound identifiers and record them in a slot corresponding
         to the current definition (!current_slot).
         In effect, this creates a dependency graph between definitions.

       - After type checking the definition (!current_slot = None),
         when one of the bound identifier is effectively used, we trigger
         again all the events recorded in the corresponding slot.
         The effect is to traverse the transitive closure of the graph created
         in the first step.

       We also keep track of whether *all* variables in a given pattern
       are unused. If this is the case, for local declarations, the issued
       warning is 26, not 27.
    *)
    List.map2
      (fun attrs pat ->
        Builtin_attributes.replay_warning_scope attrs (fun () ->
            if not warn_about_unused_bindings then (pat, None)
            else
              let some_used = ref false in
              (* has one of the identifier of this pattern been used? *)
              let slot = ref [] in
              List.iter
                (fun id ->
                  let vd = Env.find_value (Path.Pident id) new_env in
                  (* note: Env.find_value does not trigger the value_used event *)
                  let name = Ident.name id in
                  let used = ref false in
                  if not (name = "" || name.[0] = '_' || name.[0] = '#') then
                    Delayed_checks.add_delayed_check (fun () ->
                        if not !used then
                          Loc_report.prerr_warning vd.Types.val_loc
                            ((if !some_used then check_strict else check) name));
                  Env.set_value_used_callback name vd (fun () ->
                      match !current_slot with
                      | Some slot ->
                        slot := (name, vd) :: !slot;
                        rec_needed := true
                      | None ->
                        List.iter
                          (fun (name, vd) -> Env.mark_value_used env name vd)
                          (get_ref slot);
                        used := true;
                        some_used := true))
                (Typedtree.pat_bound_idents pat);
              (pat, Some slot)))
      attrs_list pat_list
  in
  let exp_list =
    List.map2
      (fun {pvb_expr = sexp; pvb_constraint; pvb_attributes; pvb_loc; _}
           (pat, slot) ->
        let sexp =
          if rec_flag = Recursive then wrap_unpacks sexp unpacks else sexp
        in
        if is_recursive then current_slot := slot;
        let type_expression expected =
          Builtin_attributes.warning_scope pvb_attributes (fun () ->
              match pvb_constraint with
              | None ->
                let match_context =
                  if optional_default then Some `Function else None
                in
                type_expect ~context ?match_context exp_env sexp expected
              | Some {pvc_newtypes; pvc_type} ->
                let constrained =
                  Ast_helper.Exp.constraint_ ~loc:pvb_loc sexp pvc_type
                in
                let rec scope env = function
                  | [] -> type_exp ~context env constrained
                  | {txt = name} :: rest ->
                    type_newtype ~loc:pvb_loc ~env ~name (fun env ->
                        scope env rest)
                in
                let exp = scope exp_env pvc_newtypes in
                unify_exp ~context exp_env exp (instance exp_env expected);
                exp)
        in
        match pat.pat_type.desc with
        | Tpoly (ty, tl) ->
          begin_def ();
          let vars, ty' = instance_poly ~keep_names:true ~fixed:true tl ty in
          let exp = type_expression ty' in
          end_def ();
          check_univars env true "definition" exp pat.pat_type vars;
          {exp with exp_type = instance env exp.exp_type}
        | _ -> type_expression pat.pat_type)
      spat_sexp_list pat_slot_list
  in
  current_slot := None;
  (if
     is_recursive && (not !rec_needed)
     && Warnings.is_active Warnings.Unused_rec_flag
   then
     let {pvb_pat; pvb_attributes} = List.hd spat_sexp_list in
     (* See PR#6677 *)
     Builtin_attributes.replay_warning_scope pvb_attributes (fun () ->
         Loc_report.prerr_warning pvb_pat.ppat_loc Warnings.Unused_rec_flag));
  List.iter2
    (fun pat (attrs, exp) ->
      Builtin_attributes.replay_warning_scope attrs (fun () ->
          let partial_match_warning_hint =
            if Experimental_features.is_enabled Experimental_features.LetUnwrap
            then
              let ty = repr (Ctype.expand_head env pat.pat_type) in
              match ty.desc with
              | Tconstr (path, _, _)
                when Path.same path Predef.path_option
                     || Path.same path Predef.path_result ->
                Some
                  "Hint: You can use `let?` to automatically unwrap this \
                   expression."
              | _ -> None
            else None
          in
          ignore
            (check_partial ?partial_match_warning_hint env pat.pat_type
               pat.pat_loc
               [case pat exp])))
    pat_list
    (List.map2 (fun (attrs, _) e -> (attrs, e)) spatl exp_list);
  end_def ();
  List.iter2
    (fun pat exp ->
      if not (is_nonexpansive exp) then
        iter_pattern (fun pat -> generalize_expansive env pat.pat_type) pat)
    pat_list exp_list;
  List.iter
    (fun pat -> iter_pattern (fun pat -> generalize pat.pat_type) pat)
    pat_list;
  let l = List.combine pat_list exp_list in
  let l =
    List.map2
      (fun (p, e) pvb ->
        {
          vb_pat = p;
          vb_expr = e;
          (* As written, like a value description's in [Typedecl]. *)
          vb_attributes = Ast_helper.Vb.binding_attributes pvb;
          vb_throws =
            Builtin_attributes.replay_warning_scope pvb.pvb_attributes
              (fun () ->
                Throws_attribute.resolve env
                  (Ast_helper.Vb.binding_attributes pvb));
          vb_loc = pvb.pvb_loc;
        })
      l spat_sexp_list
  in
  if is_recursive then
    List.iter
      (fun {vb_pat = pat} ->
        match pat.pat_desc with
        | Tpat_var _ -> ()
        | Tpat_alias ({pat_desc = Tpat_any}, _, _) -> ()
        | _ -> raise (Error (pat.pat_loc, env, Illegal_letrec_pat)))
      l;
  (l, new_env, unpacks)

(* Typing of toplevel bindings *)

let type_binding ~context env rec_flag spat_sexp_list =
  Typetexp.reset_type_variables ();
  let pat_exp_list, new_env, _unpacks =
    type_let
      ~check:(fun s -> Warnings.Unused_value_declaration s)
      ~check_strict:(fun s -> Warnings.Unused_value_declaration s)
      ~context env rec_flag spat_sexp_list false
  in
  (pat_exp_list, new_env)

(* Typing of toplevel expressions *)

let type_expression ~context env sexp =
  Typetexp.reset_type_variables ();
  begin_def ();
  let exp = type_exp ~context env sexp in
  if Warnings.is_active (Bs_toplevel_expression_unit None) then (
    try unify env exp.exp_type (instance_def (Predef.type_unit ()))
    with Unify _ ->
      let buffer = Buffer.create 10 in
      let formatter = Format.formatter_of_buffer buffer in
      Printtyp.type_expr formatter exp.exp_type;
      Format.pp_print_flush formatter ();
      let return_type = Buffer.contents buffer in
      Loc_report.prerr_warning sexp.pexp_loc
        (Bs_toplevel_expression_unit
           (match sexp.pexp_desc with
           | Pexp_apply _ | Pexp_array_get _ | Pexp_array_set _ ->
             Some (return_type, FunctionCall)
           | _ -> Some (return_type, Other))));
  end_def ();
  if not (is_nonexpansive exp) then generalize_expansive env exp.exp_type;
  generalize exp.exp_type;
  match sexp.pexp_desc with
  | Pexp_ident lid ->
    (* Special case for keeping type variables when looking-up a variable *)
    let _path, desc = Env.lookup_value lid.txt env in
    {exp with exp_type = desc.val_type}
  | _ -> exp

(* Error report *)

let spellcheck ppf unbound_name valid_names =
  Misc.did_you_mean ppf (fun () -> Misc.spellcheck valid_names unbound_name)

let spellcheck_idents ppf unbound valid_idents =
  spellcheck ppf (Ident.name unbound) (List.map Ident.name valid_idents)

let strip_arity_suffix name =
  let len = String.length name in
  let rec scan_back i =
    if i < 0 || name.[i] < '0' || name.[i] > '9' then i + 1
    else scan_back (i - 1)
  in
  let start_of_digits = scan_back (len - 1) in
  if start_of_digits > 0 && start_of_digits < len then
    String.sub name 0 start_of_digits
  else name

let find_arity_suggestion env function_name target_arity =
  let base_name = strip_arity_suffix function_name in
  let candidate =
    if target_arity = 1 then base_name
    else base_name ^ string_of_int target_arity
  in
  try
    let path, desc = Env.lookup_value (Longident.parse candidate) env in
    if Builtin_attributes.deprecated_of_attrs desc.val_attributes <> None then
      None
    else
      let expanded_type = Ctype.expand_head env desc.val_type in
      let actual_arity =
        match Ctype.get_arity env expanded_type with
        | Some arity -> arity
        | None -> 0
      in
      if actual_arity = target_arity then Some (Printtyp.string_of_path path)
      else None
  with
  | Not_found -> None
  | _ -> None

open Format
let longident = Printtyp.longident
let super_report_unification_error = Printtyp.super_report_unification_error
let report_ambiguous_type_error = Printtyp.report_ambiguous_type_error
let report_subtyping_error = Printtyp.report_subtyping_error

let type_expr = Error_message_utils.type_expr

let report_error env loc ppf error =
  match error with
  | Polymorphic_label lid ->
    fprintf ppf "@[The record field %a is polymorphic.@ %s@]" longident lid
      "You cannot instantiate it in a pattern."
  | Constructor_arity_mismatch {name; constuctor; expected; provided} ->
    (* modified *)
    let is_inline_record = Option.is_some constuctor.cstr_inlined in
    if is_inline_record && expected = 1 then
      fprintf ppf
        "@[This variant constructor @{<info>%a@} expects an inline record as \
         payload%s.@]"
        longident name
        (if provided = 0 then ", but it's not being passed any arguments"
         else "")
    else
      fprintf ppf
        "@[This variant constructor @{<info>%a@} expects %i %s, but it's%s \
         being passed %i.@]"
        longident name expected
        (if expected == 1 then "argument" else "arguments")
        (if provided < expected then " only" else "")
        provided
  | Label_mismatch (lid, trace) ->
    (* modified *)
    super_report_unification_error ppf env trace
      (function
        | ppf ->
          fprintf ppf "The record field %a@ belongs to the type" longident lid)
      (function ppf -> fprintf ppf "but is mixed here with fields of type")
  | Pattern_type_clash trace ->
    (* modified *)
    super_report_unification_error ppf env trace
      ~print_extra_info:Error_message_utils.print_contextual_unification_error
      (function
        | ppf -> fprintf ppf "This pattern matches values of type")
      (function
        | ppf ->
        fprintf ppf "but a pattern was expected which matches values of type")
  | Or_pattern_type_clash (id, trace) ->
    (* modified *)
    super_report_unification_error ppf env trace
      (function
        | ppf ->
          fprintf ppf
            "The variable %s on the left-hand side of this or-pattern has type"
            (Ident.name id))
      (function ppf -> fprintf ppf "but on the right-hand side it has type")
  | Multiply_bound_variable name ->
    fprintf ppf "Variable %s is bound several times in this pattern" name
  | Orpat_vars (id, valid_idents) ->
    fprintf ppf "Variable %s must occur on both sides of this | pattern"
      (Ident.name id);
    spellcheck_idents ppf id valid_idents
  | Expr_type_clash
      {
        trace =
          (_, {desc = Tarrow (params_a, _)})
          :: (_, {desc = Tarrow (params_b, _)})
          :: _;
      }
    when List.length params_a <> List.length params_b ->
    let arity_a = List.length params_a |> string_of_int in
    let arity_b = List.length params_b |> string_of_int in
    report_arity_mismatch ~arity_a ~arity_b ppf
  | Expr_type_clash {trace; context} ->
    (* modified *)
    fprintf ppf "@[<v>";
    print_expr_type_clash ~context env loc trace ppf;
    fprintf ppf "@]"
  | Apply_non_function typ -> (
    (* modified *)
    match (repr typ).desc with
    | Tarrow (params, return_type) ->
      let rec count_number_of_args count {Types.desc} =
        match desc with
        | Tarrow (params, return_type) ->
          count_number_of_args (count + List.length params) return_type
        | _ -> count
      in
      let accepts_count =
        count_number_of_args (List.length params) return_type
      in
      fprintf ppf "@[<v>@[<2>This function has type@ @{<info>%a@}@]" type_expr
        typ;
      fprintf ppf "@ @[It only accepts %i %s; here, it's called with more.@]@]"
        accepts_count
        (if accepts_count == 1 then "argument" else "arguments")
    | Tconstr (path, _, _) when Path.same path Predef.path_tagged_template ->
      fprintf ppf
        "@[<v>@[<2>This is a tagged-template tag of type@ @{<info>%a@}@]@,\
         It can't be called like a function. Use it with backtick syntax \
         instead, e.g. @{<info>tag`SELECT ${id}`@}.@]"
        type_expr typ
    | _ ->
      fprintf ppf
        "@[<v>@[<2>This can't be called, it's not a function.@]@,\
         It has type: %a@]"
        type_expr typ)
  | Apply_wrong_label (l, ty) ->
    let print_message ppf = function
      | Nolabel ->
        fprintf ppf "The argument at this position should be labelled."
      | l ->
        fprintf ppf "This function does not take the argument @{<info>%s@}."
          (prefixed_label_name l)
    in
    fprintf ppf "@[<v>@[<2>%a@]@,This function has type: %a@]" print_message l
      type_expr ty
  | Label_multiply_defined {label; jsx_component_info = Some jsx_component_info}
    ->
    fprintf ppf
      "The prop @{<info>%s@} has already been passed to the component " label;
    print_component_name ppf jsx_component_info.props_record_path;
    fprintf ppf "@,@,You can't pass the same prop more than once."
  | Label_multiply_defined {label} ->
    fprintf ppf "The record field label %s is defined several times" label
  | Record_syntax_on_dict_type key ->
    fprintf ppf
      "Record syntax can't be used on a dict. Use dict{...} instead, e.g. \
       dict{\"%s\": ...}."
      key
  | Dict_key_multiply_defined key ->
    fprintf ppf "The key \"%s\" is matched several times in this dict pattern"
      key
  | Labels_missing {labels; jsx_component_info = Some jsx_component_info} ->
    print_component_labels_missing_error ppf labels jsx_component_info
  | Labels_missing {labels} ->
    let print_labels ppf = List.iter (fun lbl -> fprintf ppf "@ %s" lbl) in
    fprintf ppf "@[<hov>Some required record fields are missing:%a.@]"
      print_labels labels
  | Label_not_mutable lid ->
    fprintf ppf "The record field %a is not mutable" longident lid
  | Wrong_name (eorp, ty, kind, p, name, valid_names) -> (
    match get_jsx_component_props ~extract_concrete_typedecl env ty p with
    | Some {fields} ->
      print_component_wrong_prop_error ppf p fields name;
      spellcheck ppf name valid_names
    | None ->
      (* modified *)
      if Path.is_constructor_typath p then
        fprintf ppf
          "@[The field %s is not part of the record argument for the %a \
           constructor@]"
          name Printtyp.path p
      else (
        fprintf ppf "@[<v>";

        fprintf ppf
          "@[<2>The %s @{<error>%s@} does not belong to type @{<info>%a@}@]@,@,"
          (label_of_kind kind) name (*kind*) Printtyp.path p;

        fprintf ppf "@[<2>%s type@ @{<info>%a@}@]" eorp type_expr ty;

        fprintf ppf "@]");
      spellcheck ppf name valid_names)
  | Name_type_mismatch (kind, lid, tp, tpl) ->
    let name = label_of_kind kind in
    report_ambiguous_type_error ppf env tp tpl
      (function
        | ppf ->
          fprintf ppf "The %s %a@ belongs to the %s type" name longident lid
            kind)
      (function
        | ppf ->
          fprintf ppf "The %s %a@ belongs to one of the following %s types:"
            name longident lid kind)
      (function
        | ppf ->
        fprintf ppf "but a %s was expected belonging to the %s type" name kind)
  | Object_field_not_mutable (ty, name) ->
    let name = String_literal.encode_js_string name in
    fprintf ppf
      "@[<v>@[This expression has type@;\
       <1 2>%a@]@,\
       The field %s is not settable. Only fields annotated with @set, e.g. \
       {@set \"%s\": int}, can be assigned.@]"
      type_expr ty name name
  | Undefined_method (ty, me, valid_methods) -> (
    let me = String_literal.encode_js_string me in
    fprintf ppf
      "@[<v>@[This expression has type@;<1 2>%a@]@,It has no field %s@]"
      type_expr ty me;
    match valid_methods with
    | None -> ()
    | Some valid_methods ->
      spellcheck ppf me (List.map String_literal.encode_js_string valid_methods)
    )
  | Not_subtype (tr1, tr2, ctx) ->
    report_subtyping_error ppf env tr1 "is not a subtype of" tr2 ctx
  | Abstract_wrong_label (l, ty) ->
    let label_mark = function
      | Nolabel -> "but its first argument is not labelled"
      | l ->
        sprintf "but its first argument is labelled %s" (prefixed_label_name l)
    in
    fprintf ppf "@[<v>@[<2>This function should have type@ %a@]@,%s@]" type_expr
      ty (label_mark l)
  | Scoping_let_module (id, ty) ->
    fprintf ppf "This `let module' expression has type@ %a@ " type_expr ty;
    fprintf ppf
      "In this type, the locally bound module name %s escapes its scope" id
  | Private_type ty ->
    fprintf ppf "Cannot create values of the private type %a" type_expr ty
  | Not_a_variant_type lid ->
    fprintf ppf "The type %a@ is not a variant type" longident lid
  | Less_general (kind, trace) ->
    (* modified *)
    super_report_unification_error ppf env trace
      (fun ppf -> fprintf ppf "This %s has type" kind)
      (fun ppf -> fprintf ppf "which is less general than")
  | Modules_not_allowed ->
    fprintf ppf "Modules are not allowed in this pattern."
  | Cannot_infer_signature ->
    fprintf ppf "The signature for this packaged module couldn't be inferred."
  | Not_a_packed_module ty ->
    fprintf ppf "This expression is packed module, but the expected type is@ %a"
      type_expr ty
  | Unexpected_existential ->
    fprintf ppf
      "This pattern introduces an existential type from a GADT constructor, \
       which is not allowed here. Match on it inside a switch instead."
  | Unqualified_gadt_pattern (tpath, name) ->
    fprintf ppf
      "@[The GADT constructor %s of type %a@ must be written with its module \
       prefix in this pattern.@]"
      name Printtyp.path tpath
  | Invalid_interval ->
    fprintf ppf "@[Only int and char intervals are supported in patterns.@]"
  | Invalid_for_loop_index ->
    fprintf ppf "@[Invalid for-loop index: only variables and _ are allowed.@]"
  | No_value_clauses ->
    fprintf ppf "None of the patterns in this switch match values."
  | Exception_pattern_below_toplevel ->
    fprintf ppf
      "@[Exception patterns must be at the top level of a match case.@]"
  | Inlined_record_escape ->
    fprintf ppf
      "@[This use of an inlined record is not allowed: its anonymous type \
       would escape its constructor scope.@,\
       @,\
       Possible solutions: @,\
       - Destructure the fields you're interested in from the inline record@,\
       - Change the underlying type to use a defined record as payload instead \
       of an inline record. That will let you use the payload without \
       destructuring it first"
  | Inlined_record_expected ->
    fprintf ppf "@[This constructor expects an inlined record argument.@]"
  | Break_outside_loop ->
    fprintf ppf "`break` can only be used directly inside a loop body."
  | Continue_outside_loop ->
    fprintf ppf "`continue` can only be used inside a loop body."
  | Break_out_of_finally ->
    fprintf ppf
      "`break` cannot leave a `finally` block. Only a loop inside the block \
       can be broken out of."
  | Continue_out_of_finally ->
    fprintf ppf
      "`continue` cannot leave a `finally` block. Only a loop inside the block \
       can be continued."
  | Literal_overflow ty ->
    fprintf ppf
      "Integer literal exceeds the range of representable integers of type %s"
      ty
  | Polyvar_literal_overflow ->
    fprintf ppf
      "Integer literal exceeds int32 range. Use float or BigInt if larger \
       values are required."
  | Unknown_literal (n, m) ->
    fprintf ppf "Unknown modifier '%c' for literal %s%c" m n m
  | Invalid_string_escape_sequence ->
    fprintf ppf "Invalid string escape sequence"
  | Illegal_letrec_pat ->
    fprintf ppf "Only variables are allowed as left-hand side of `let rec`"
  | Empty_record_literal ->
    fprintf ppf
      "Empty record literal {} should be type annotated or used in a record \
       context."
  | Uncurried_arity_mismatch
      {
        function_type = typ;
        expected_arity = arity;
        provided_arity = args;
        provided_args = sargs;
        function_name = function_name_opt;
      } ->
    (* We need:
    - Any arg that's required but isn't passed
    - Any arg that is passed but isn't in the fn definition (optional or labelled)
    - Any mismatch in the number of unlabelled args (since all of them are required)
    *)
    let rec collect_args ?(acc = []) typ =
      match typ.desc with
      | Tarrow (params, next) ->
        collect_args
          ~acc:
            (List.rev_append
               (List.rev_map (fun (a : Types.arg) -> a.lbl) params)
               acc)
          next
      | _ -> acc
    in
    let args_from_type = collect_args typ in

    (* Unlabelled arg counts *)
    let args_from_type_unlabelled =
      args_from_type |> List.filter (fun arg -> arg = Nolabel) |> List.length
    in
    let sargs_unlabelled =
      sargs |> List.filter (fun arg -> arg = Nolabel) |> List.length
    in
    let mismatch_in_unlabelled_args =
      args_from_type_unlabelled <> sargs_unlabelled
    in

    (* Required args that aren't passed *)
    let required_args =
      args_from_type
      |> List.filter_map (fun arg ->
          match arg with
          | Labelled {txt = n} -> Some n
          | Optional _ | Nolabel -> None)
    in
    let passed_named_args =
      sargs
      |> List.filter_map (fun arg ->
          match arg with
          | Labelled {txt} | Optional {txt} -> Some txt
          | Nolabel -> None)
    in
    let missing_required_args =
      required_args
      |> List.filter (fun arg -> not (List.mem arg passed_named_args))
    in

    (* Passed args that the fn does not take *)
    let named_args_of_fn_type =
      args_from_type
      |> List.filter_map (fun arg ->
          match arg with
          | Labelled {txt = n} | Optional {txt = n} -> Some n
          | Nolabel -> None)
    in
    let superfluous_args =
      passed_named_args
      |> List.filter (fun arg -> not (List.mem arg named_args_of_fn_type))
    in

    let is_fallback =
      List.length missing_required_args = 0
      && List.length superfluous_args = 0
      && mismatch_in_unlabelled_args = false
    in

    fprintf ppf "@[<v>@[<2>This function call is incorrect.@]";
    fprintf ppf "@,The function has type:@ %a" type_expr typ;

    if not is_fallback then fprintf ppf "@,";

    if List.length missing_required_args > 0 then (
      fprintf ppf "@,- Missing arguments that must be provided: %s"
        (missing_required_args
        |> List.map (fun v -> "~" ^ v)
        |> String.concat ", ");

      fprintf ppf
        "@,\
         - Hint: Did you want to partially apply the function? You can do that \
         by putting `...` just before the closing parens of the function call. \
         Example: @{<info>yourFn(~arg1=someVar, ...)@}");

    if List.length superfluous_args > 0 then
      fprintf ppf "@,- Called with arguments it does not take: %s"
        (superfluous_args |> String.concat ", ");

    let unlabelled_msg a b pos =
      match (a, pos) with
      | 0, `left -> "no"
      | 0, `right -> "none"
      | _ when a > b -> string_of_int a
      | _ -> "just " ^ string_of_int a
    in

    if mismatch_in_unlabelled_args then
      fprintf ppf
        "@,\
         - The function takes @{<info>%s@} unlabelled argument%s, but is \
         called with @{<error>%s@}"
        (unlabelled_msg args_from_type_unlabelled sargs_unlabelled `left)
        (if args_from_type_unlabelled = 1 then "" else "s")
        (unlabelled_msg sargs_unlabelled args_from_type_unlabelled `right);

    (* Print fallback if nothing above matched *)
    if is_fallback then
      fprintf ppf
        "@,\
         @,\
         It is called with @{<error>%d@} argument%s but%s requires \
         @{<info>%d@}."
        args
        (if args = 1 then "" else "s")
        (if args > arity then " just" else "")
        arity;

    (* Add suggestions for related functions with correct arity *)
    (match function_name_opt with
    | Some function_name -> (
      let function_name_str =
        let buffer = Buffer.create 16 in
        let formatter = Format.formatter_of_buffer buffer in
        Printtyp.longident formatter function_name;
        Format.pp_print_flush formatter ();
        Buffer.contents buffer
      in
      let suggestion = find_arity_suggestion env function_name_str args in
      match suggestion with
      | None -> ()
      | Some suggestion_str ->
        fprintf ppf
          "@,@,Hint: Try @{<info>%s@} instead (takes @{<info>%d@} argument%s)."
          suggestion_str args
          (if args = 1 then "" else "s"))
    | None -> ());

    fprintf ppf "@]"
  | Field_not_optional (name, typ) ->
    fprintf ppf "Field @{<info>%s@} is not optional in type %a. Use without ?"
      name type_expr typ
  | Type_params_not_supported lid ->
    fprintf ppf
      "The type %a@ has type parameters, but type parameters are not supported \
       here."
      longident lid
  | Field_access_on_dict_type ->
    fprintf ppf
      "Direct field access on a dict is not supported. Use Dict.get instead."
  | Jsx_not_enabled ->
    fprintf ppf
      "Cannot compile JSX expression because JSX support is not enabled. Add \
       \"jsx\" settings to rescript.json to enable JSX support."
  | Jsx_component_without_make module_lid ->
    fprintf ppf
      "@[<v>The module @{<info>%a@} can't be used as a JSX component, because \
       it doesn't define @{<info>make@}.@,\
       @,\
       A component module defines its component as @{<info>make@}, for \
       example:@,\
       @,\
      \  @{<info>@react.component@}@,\
      \  let make = (~label) => ...@]"
      longident module_lid;
    ignore
      (Typetexp.spellcheck_value ppf env (Longident.Ldot (module_lid, "make")))
  | Jsx_unboxed_props typ ->
    fprintf ppf
      "@[<v>The props of this JSX element have type %a, which is an \
       @{<info>@unboxed@} record.@,\
       @,\
       JSX props must be an object, but an @unboxed record is represented by \
       the value of its only field. Remove @unboxed from the props type.@]"
      type_expr typ
  | Tagged_template_non_tag typ ->
    fprintf ppf
      "@[<v>This value is used with tagged template (backtick) syntax, but it \
       has type@ @{<info>%a@}@ which is not a @{<info>taggedTemplate@}.@,\
       @,\
       Tagged template syntax now requires a value of type \
       @{<info>taggedTemplate<'param, 'output>@}:@,\
       @,\
      \  - To bind a JavaScript tag function, annotate the @{<info>external@} \
       with @{<info>taggedTemplate<...>@} instead of using the removed \
       @{<info>@@taggedTemplate@} decorator.@,\
      \  - To use a ReScript function as a tag, lift it with \
       @{<info>TaggedTemplate.make@}.@]"
      type_expr typ
  | Record_rest err -> Typecore_record_rest.report_error ppf err

let report_error env loc ppf err =
  Printtyp.wrap_printing_env env (fun () -> report_error env loc ppf err)

let () =
  Loc_report.register_error_of_exn (function
    | Error (loc, env, err) ->
      Some (Loc_report.error_of_printer loc (report_error env loc) err)
    | Error_forward err -> Some err
    | _ -> None)

let type_exp env e = type_exp env e
