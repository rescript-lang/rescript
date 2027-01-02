module Parsetree_viewer = Res_parsetree_viewer
type kind = Parenthesized | Braced of Location.t | Nothing

let expr_with_coercion_kind coercion_kind expr =
  let opt_braces, _ = Parsetree_viewer.process_braces expr in
  match opt_braces with
  | Some braces_loc -> Braced braces_loc
  | _ -> (
    match expr with
    | {
     Parsetree.pexp_desc =
       Pexp_constraint ({pexp_desc = Pexp_pack _}, {ptyp_desc = Ptyp_package _});
    } ->
      Nothing
    (* With attributes, the printer puts the constraint or coercion in
       parentheses itself, inside the attributes. *)
    | {pexp_desc = Pexp_constraint _ | Pexp_coerce _; pexp_attributes = _ :: _}
      ->
      Nothing
    | {pexp_desc = Pexp_coerce _} -> coercion_kind
    | {pexp_desc = Pexp_constraint _} -> Parenthesized
    | _ -> Nothing)

let expr expr = expr_with_coercion_kind Parenthesized expr
let expr_allowing_coercion expr = expr_with_coercion_kind Nothing expr

let expr_record_row_rhs ~optional e =
  let kind = expr e in
  match kind with
  | Nothing when optional -> (
    match e.pexp_desc with
    | Pexp_ifthenelse _ | Pexp_ternary _ | Pexp_fun _ -> Parenthesized
    | _ when Parsetree_viewer.is_binary_expression e -> Parenthesized
    | _ -> kind)
  | _ -> kind

let call_expr expr =
  let opt_braces, _ = Parsetree_viewer.process_braces expr in
  match opt_braces with
  | Some braces_loc -> Braced braces_loc
  | _ -> (
    match expr with
    | {Parsetree.pexp_attributes = attrs}
      when match attrs with
           | _ :: _ -> true
           | [] -> false ->
      Parenthesized
    | _
      when Parsetree_viewer.is_unary_expression expr
           || Parsetree_viewer.is_binary_expression expr ->
      Parenthesized
    | {
     Parsetree.pexp_desc =
       Pexp_constraint ({pexp_desc = Pexp_pack _}, {ptyp_desc = Ptyp_package _});
    } ->
      Nothing
    | {pexp_desc = Pexp_fun _}
      when Parsetree_viewer.is_underscore_apply_sugar expr ->
      Nothing
    | {
     pexp_desc =
       ( Pexp_assert _ | Pexp_fun _ | Pexp_constraint _ | Pexp_coerce _
       | Pexp_setfield _ | Pexp_array_set _ | Pexp_object_set _ | Pexp_match _
       | Pexp_try _ | Pexp_while _ | Pexp_for _ | Pexp_for_of _
       | Pexp_for_await_of _ | Pexp_ifthenelse _ | Pexp_ternary _ );
    } ->
      Parenthesized
    | _ when Parsetree_viewer.expr_is_await expr -> Parenthesized
    | _ -> Nothing)

let structure_expr expr =
  let opt_braces, _ = Parsetree_viewer.process_braces expr in
  match opt_braces with
  | Some braces_loc -> Braced braces_loc
  | None -> (
    match expr with
    | {pexp_desc = Pexp_jsx_element _} -> Nothing
    | _ when expr.pexp_attributes <> [] -> Parenthesized
    | {
     Parsetree.pexp_desc =
       Pexp_constraint ({pexp_desc = Pexp_pack _}, {ptyp_desc = Ptyp_package _});
    } ->
      Nothing
    | {pexp_desc = Pexp_constraint _ | Pexp_coerce _} -> Parenthesized
    | _ -> Nothing)

let unary_expr_operand expr =
  let opt_braces, _ = Parsetree_viewer.process_braces expr in
  match opt_braces with
  | Some braces_loc -> Braced braces_loc
  | None -> (
    match expr with
    | {Parsetree.pexp_attributes = attrs}
      when match attrs with
           | _ :: _ -> true
           | [] -> false ->
      Parenthesized
    | expr
      when Parsetree_viewer.is_unary_expression expr
           || Parsetree_viewer.is_binary_expression expr ->
      Parenthesized
    | {
     pexp_desc =
       Pexp_constraint ({pexp_desc = Pexp_pack _}, {ptyp_desc = Ptyp_package _});
    } ->
      Nothing
    | {pexp_desc = Pexp_fun _}
      when Parsetree_viewer.is_underscore_apply_sugar expr ->
      Nothing
    | {
     pexp_desc =
       ( Pexp_assert _ | Pexp_fun _ | Pexp_constraint _ | Pexp_coerce _
       | Pexp_setfield _ | Pexp_extension _ (* readability? maybe remove *)
       | Pexp_raw _ | Pexp_todo _ | Pexp_object_literal _ (* ({"a": 1})["a"] *)
       | Pexp_array_set _ | Pexp_object_set _ (* (o["x"] = v)["y"] *)
       | Pexp_match _ | Pexp_try _ | Pexp_while _ | Pexp_for _ | Pexp_for_of _
       | Pexp_for_await_of _ | Pexp_ifthenelse _ | Pexp_ternary _ );
    } ->
      Parenthesized
    | _ when Parsetree_viewer.expr_is_await expr -> Parenthesized
    | _ -> Nothing)

(* The assigned value extends as far as possible: without parentheses,
   [a == (x.f = b) ? c : d] would assign [b ? c : d]. *)
let is_assignment expr =
  match expr.Parsetree.pexp_desc with
  | Pexp_setfield _ | Pexp_array_set _ | Pexp_object_set _ -> true
  | _ -> false

let binary_expr_operand ~is_lhs expr =
  let opt_braces, _ = Parsetree_viewer.process_braces expr in
  match opt_braces with
  | Some braces_loc -> Braced braces_loc
  | None -> (
    match expr with
    | {
     Parsetree.pexp_desc =
       Pexp_constraint ({pexp_desc = Pexp_pack _}, {ptyp_desc = Ptyp_package _});
    } ->
      Nothing
    | {pexp_desc = Pexp_fun _}
      when Parsetree_viewer.is_underscore_apply_sugar expr ->
      Nothing
    | {pexp_desc = Pexp_constraint _ | Pexp_coerce _ | Pexp_fun _} ->
      Parenthesized
    | expr when Parsetree_viewer.is_binary_expression expr -> Parenthesized
    | expr when Parsetree_viewer.is_ternary_expr expr -> Parenthesized
    | {pexp_desc = Pexp_assert _} when is_lhs -> Parenthesized
    | expr when is_assignment expr -> Parenthesized
    | _ when Parsetree_viewer.expr_is_await expr -> Parenthesized
    | {Parsetree.pexp_attributes = attrs} ->
      if attrs <> [] then Parenthesized else Nothing)

let sub_binary_expr_operand parent_operator child_operator =
  let open Parsetree_viewer in
  let prec_parent = operator_precedence parent_operator in
  let prec_child = operator_precedence child_operator in
  prec_parent > prec_child
  || is_equality_operator parent_operator
     && is_equality_operator child_operator
  ||
  (* a && b || c, add parens to (a && b) for readability, who knows the difference by heart… *)
  (parent_operator = "||" && child_operator = "&&")

let rhs_binary_expr_operand parent_operator rhs =
  match rhs.Parsetree.pexp_desc with
  | Parsetree.Pexp_apply
      {
        funct =
          {
            pexp_attributes = [];
            pexp_desc =
              Pexp_ident {txt = Longident.Lident operator; loc = operator_loc};
          };
        args = [(_, _left); (_, _right)];
      }
    when Parsetree_viewer.not_ghost_operator operator operator_loc ->
    let prec_parent = Parsetree_viewer.operator_precedence parent_operator in
    let prec_child = Parsetree_viewer.operator_precedence operator in
    prec_parent == prec_child
  | _ -> false

let flatten_operand_rhs parent_operator rhs =
  match rhs.Parsetree.pexp_desc with
  | Parsetree.Pexp_apply
      {
        funct =
          {
            pexp_desc =
              Pexp_ident {txt = Longident.Lident operator; loc = operator_loc};
          };
        args = [(_, _left); (_, _right)];
      }
    when Parsetree_viewer.not_ghost_operator operator operator_loc ->
    let prec_parent = Parsetree_viewer.operator_precedence parent_operator in
    let prec_child = Parsetree_viewer.operator_precedence operator in
    prec_parent >= prec_child || rhs.pexp_attributes <> []
  | Pexp_constraint ({pexp_desc = Pexp_pack _}, {ptyp_desc = Ptyp_package _}) ->
    false
  | Pexp_fun {params = {p_pat = {ppat_desc = Ppat_var {txt = "__x"}}} :: _} ->
    false
  | Pexp_fun _ | Pexp_constraint _ | Pexp_coerce _ -> true
  | _ when is_assignment rhs -> true
  | _ when Parsetree_viewer.is_ternary_expr rhs -> true
  | _ -> false

let binary_operator_inside_await_needs_parens operator =
  Parsetree_viewer.operator_precedence operator
  < Parsetree_viewer.operator_precedence "->"

let assert_or_await_expr_rhs ?(in_await = false) expr =
  let opt_braces, _ = Parsetree_viewer.process_braces expr in
  match opt_braces with
  | Some braces_loc -> Braced braces_loc
  | None -> (
    match expr with
    | {Parsetree.pexp_attributes = attrs}
      when match attrs with
           | _ :: _ -> true
           | [] -> false ->
      Parenthesized
    | {
     pexp_desc =
       Pexp_apply
         {funct = {pexp_desc = Pexp_ident {txt = Longident.Lident operator}}};
    }
      when Parsetree_viewer.is_binary_expression expr ->
      if in_await && not (binary_operator_inside_await_needs_parens operator)
      then Nothing
      else Parenthesized
    | {
     pexp_desc =
       Pexp_constraint ({pexp_desc = Pexp_pack _}, {ptyp_desc = Ptyp_package _});
    } ->
      Nothing
    | {pexp_desc = Pexp_fun _}
      when Parsetree_viewer.is_underscore_apply_sugar expr ->
      Nothing
    | {
     pexp_desc =
       ( Pexp_assert _ | Pexp_fun _ | Pexp_constraint _ | Pexp_coerce _
       | Pexp_setfield _ | Pexp_array_set _ | Pexp_match _ | Pexp_try _
       | Pexp_while _ | Pexp_for _ | Pexp_for_of _ | Pexp_for_await_of _
       | Pexp_ifthenelse _ | Pexp_ternary _ );
    } ->
      Parenthesized
    | _ when (not in_await) && Parsetree_viewer.expr_is_await expr ->
      Parenthesized
    | _ -> Nothing)

let is_negative_constant constant =
  let is_neg txt =
    let len = String.length txt in
    len > 0 && (String.get [@doesNotThrow]) txt 0 = '-'
  in
  match constant with
  | (Parsetree.Pconst_integer (i, _) | Pconst_float (i, _)) when is_neg i ->
    true
  | _ -> false

let field_expr expr =
  let opt_braces, _ = Parsetree_viewer.process_braces expr in
  match opt_braces with
  | Some braces_loc -> Braced braces_loc
  | None -> (
    match expr with
    | {Parsetree.pexp_attributes = attrs}
      when match attrs with
           | _ :: _ -> true
           | [] -> false ->
      Parenthesized
    | expr
      when Parsetree_viewer.is_binary_expression expr
           || Parsetree_viewer.is_unary_expression expr ->
      Parenthesized
    | {
     pexp_desc =
       Pexp_constraint ({pexp_desc = Pexp_pack _}, {ptyp_desc = Ptyp_package _});
    } ->
      Nothing
    | {pexp_desc = Pexp_constant c} when is_negative_constant c -> Parenthesized
    | {pexp_desc = Pexp_fun _}
      when Parsetree_viewer.is_underscore_apply_sugar expr ->
      Nothing
    | {
     pexp_desc =
       ( Pexp_assert _ | Pexp_extension _ (* %extension.x vs (%extension).x *)
       | Pexp_raw _ | Pexp_todo _ | Pexp_regexp _
       | Pexp_object_literal _ (* ({"a": 1})["a"] *) | Pexp_fun _
       | Pexp_constraint _ | Pexp_coerce _ | Pexp_setfield _ | Pexp_array_set _
       | Pexp_object_set _ | Pexp_match _ | Pexp_try _ | Pexp_while _
       | Pexp_for _ | Pexp_for_of _ | Pexp_for_await_of _ | Pexp_ifthenelse _
       | Pexp_ternary _ );
    } ->
      Parenthesized
    | _ when Parsetree_viewer.expr_is_await expr -> Parenthesized
    | _ -> Nothing)

let ternary_operand ~is_condition expr =
  let opt_braces, _ = Parsetree_viewer.process_braces expr in
  match opt_braces with
  | Some braces_loc -> Braced braces_loc
  | None -> (
    match expr with
    | {
     Parsetree.pexp_desc =
       Pexp_constraint ({pexp_desc = Pexp_pack _}, {ptyp_desc = Ptyp_package _});
    } ->
      Nothing
    (* A leading condition attribute otherwise attaches to the whole statement. *)
    | _ when is_condition && expr.pexp_attributes <> [] -> Parenthesized
    | _ when is_condition && is_assignment expr -> Parenthesized
    | {pexp_desc = Pexp_ternary _} -> Parenthesized
    | {pexp_desc = Pexp_constraint _ | Pexp_coerce _} -> Parenthesized
    | _ when Res_parsetree_viewer.is_fun_expr expr -> (
      let _, _parameters, return_expr = Parsetree_viewer.fun_expr expr in
      match return_expr.pexp_desc with
      | Pexp_constraint _ | Pexp_coerce _ -> Parenthesized
      | _ -> Nothing)
    | _ -> Nothing)

let starts_with_minus txt =
  let len = String.length txt in
  if len == 0 then false
  else
    let s = (String.get [@doesNotThrow]) txt 0 in
    s = '-'

let jsx_prop_expr expr =
  match expr.Parsetree.pexp_desc with
  | Parsetree.Pexp_let _ | Pexp_sequence _ | Pexp_letexception _
  | Pexp_letmodule _ | Pexp_open _ ->
    Nothing
  | Pexp_braces {expr = inner} when Parsetree_viewer.is_block_expr inner ->
    Nothing
  | _ -> (
    let opt_braces, _ = Parsetree_viewer.process_braces expr in
    match opt_braces with
    | Some braces_loc -> Braced braces_loc
    | None -> (
      match expr with
      | {
       Parsetree.pexp_desc =
         Pexp_constant (Pconst_integer (x, _) | Pconst_float (x, _));
       pexp_attributes = [];
      }
        when starts_with_minus x ->
        Parenthesized
      | _ when Parsetree_viewer.expr_is_await expr -> Parenthesized
      | {
       Parsetree.pexp_desc =
         ( Pexp_ident _ | Pexp_constant _ | Pexp_field _ | Pexp_construct _
         | Pexp_variant _ | Pexp_array _ | Pexp_pack _ | Pexp_record _
         | Pexp_object_literal _ | Pexp_extension _ | Pexp_raw _ | Pexp_todo _
         | Pexp_letmodule _ | Pexp_letexception _ | Pexp_open _
         | Pexp_sequence _ | Pexp_let _ | Pexp_tuple _ );
       pexp_attributes = [];
      } ->
        Nothing
      | {
       Parsetree.pexp_desc =
         Pexp_constraint
           ({pexp_desc = Pexp_pack _}, {ptyp_desc = Ptyp_package _});
       pexp_attributes = [];
      } ->
        Nothing
      | _ -> Parenthesized))

let binary_expr expr =
  let opt_braces, _ = Parsetree_viewer.process_braces expr in
  match opt_braces with
  | Some braces_loc -> Braced braces_loc
  | None -> (
    match expr with
    | {Parsetree.pexp_attributes = _ :: _} as expr
      when Parsetree_viewer.is_binary_expression expr ->
      Parenthesized
    | _ -> Nothing)

let mod_type_functor_return mod_type =
  match mod_type with
  | {Parsetree.pmty_desc = Pmty_with _} -> true
  | _ -> false

(* Add parens for readability:
     module type Functor = SetLike => Set with type t = A.t
   This is actually:
     module type Functor = (SetLike => Set) with type t = A.t
*)
let mod_type_with_operand mod_type =
  match mod_type with
  | {Parsetree.pmty_desc = Pmty_functor _ | Pmty_with _} -> true
  | _ -> false

let mod_expr_functor_constraint mod_type =
  match mod_type with
  | {Parsetree.pmty_desc = Pmty_functor _ | Pmty_with _} -> true
  | _ -> false

let braced_expr expr =
  match (Parsetree_viewer.unwrap_braces expr).Parsetree.pexp_desc with
  | Pexp_constraint ({pexp_desc = Pexp_pack _}, {ptyp_desc = Ptyp_package _}) ->
    false
  | Pexp_constraint _ -> true
  | _ -> false

(* A constraint that needs parens where [M: S] would not parse or would mean
   something else, e.g. after [include] or [module type of]. With attributes
   it prints its own. *)
let mod_constraint mod_expr =
  match mod_expr.Parsetree.pmod_desc with
  | Parsetree.Pmod_constraint _ ->
    not (Parsetree_viewer.mod_expr_has_attributes mod_expr)
  | _ -> false

(* The operand of [await] that needs parens: [await (await M)] (the parser
   reads one [await] per module), [await (@a M)] (the attributes after
   [await] belong to the await) and [await (M: S)] *)
let mod_await_operand operand =
  match operand.Parsetree.pmod_desc with
  | Pmod_await _ | Pmod_constraint _ -> true
  | _ -> Parsetree_viewer.mod_expr_has_attributes operand

(* A packed module that the shorthand [module(<mod>: S)] cannot print. After
   [module(], [await] and attributes, a parenthesised module followed by [:]
   is read as a functor's parameters, as in [module((M: S1): S2)] or
   [module(await (await M): S)]. *)
let mod_pack_constraint mod_expr =
  match mod_expr.Parsetree.pmod_desc with
  | Pmod_constraint _ -> true
  | Pmod_await operand -> mod_await_operand operand
  | _ -> false

(* An applied module expression that needs parens: [(M: S)(X)],
   [((Y) => M)(X)], [(%ext)(X)], [(await M)(X)], and with attributes, which
   would otherwise apply to the whole application *)
let mod_apply_callee callee =
  match callee.Parsetree.pmod_desc with
  | Pmod_constraint _ | Pmod_functor _ | Pmod_await _
  | Pmod_extension (_, PStr []) ->
    true
  | _ -> Parsetree_viewer.mod_expr_has_attributes callee

let mod_expr_parens mod_expr =
  match mod_expr with
  | {
   Parsetree.pmod_desc =
     Pmod_constraint
       ( {Parsetree.pmod_desc = Pmod_structure _},
         {Parsetree.pmty_desc = Pmty_signature [{psig_desc = Psig_module _}]} );
  } ->
    false
  | {
   Parsetree.pmod_desc =
     Pmod_constraint
       (_, {Parsetree.pmty_desc = Pmty_signature [{psig_desc = Psig_module _}]});
  } ->
    true
  | _ -> false

let arrow_return_typ_expr typ_expr =
  match typ_expr.Parsetree.ptyp_desc with
  | Ptyp_arrow _ -> true
  | _ -> false

let pattern_record_row_rhs (pattern : Parsetree.pattern) =
  match pattern.ppat_desc with
  | Ppat_constraint ({ppat_desc = Ppat_unpack _}, {ptyp_desc = Ptyp_package _})
    ->
    false
  | Ppat_constraint _ -> true
  | _ -> false

(* Follow the printed left edge, stopping where operand rules add delimiters
   or attributes add a prefix. *)
let rec starts_with ~atom e =
  match e.Parsetree.pexp_desc with
  | _ when e.pexp_attributes <> [] -> false
  | Pexp_apply
      {
        funct = {pexp_desc = Pexp_ident {txt = Lident "##"}};
        args = [(Nolabel, parent); (Nolabel, _)];
      }
  | Pexp_array_get {array = parent}
  | Pexp_array_set {array = parent}
  | Pexp_object_get (parent, _)
  | Pexp_object_set (parent, _, _) ->
    starts_unwrapped ~atom (unary_expr_operand parent) parent
  | Pexp_apply
      {
        funct = {pexp_desc = Pexp_ident {txt = Longident.Lident operator}};
        args = [(Nolabel, lhs); (Nolabel, _rhs)];
      }
    when Parsetree_viewer.is_binary_expression e -> (
    match lhs.pexp_desc with
    | Pexp_apply
        {
          funct =
            {pexp_desc = Pexp_ident {txt = Longident.Lident child_operator}};
        }
      when Parsetree_viewer.is_binary_expression lhs ->
      (not (sub_binary_expr_operand operator child_operator))
      && starts_with ~atom lhs
    | Pexp_setfield _ | Pexp_array_set _ | Pexp_object_set _ -> false
    | _ -> starts_unwrapped ~atom (binary_expr_operand ~is_lhs:true lhs) lhs)
  (* [!x], [-x]: the operator is printed first *)
  | Pexp_apply _ when Parsetree_viewer.is_unary_expression e -> false
  | Pexp_apply {funct} -> starts_unwrapped ~atom (call_expr funct) funct
  | Pexp_ternary (condition, _consequent, _alternate) ->
    starts_unwrapped ~atom
      (ternary_operand ~is_condition:true condition)
      condition
  | Pexp_field (obj, _) | Pexp_setfield (obj, _, _) ->
    starts_unwrapped ~atom (field_expr obj) obj
  | Pexp_fun {body} when Parsetree_viewer.is_underscore_apply_sugar e ->
    starts_with ~atom body
  (* [tag`...`]: the tag is printed first, as it is *)
  | Pexp_tagged_template {tag} -> starts_with ~atom tag
  | _ -> atom e

and starts_unwrapped ~atom kind e =
  match kind with
  | Nothing -> starts_with ~atom e
  | Parenthesized | Braced _ -> false

let starts_with_regexp =
  starts_with ~atom:(fun e ->
      match e.Parsetree.pexp_desc with
      | Pexp_regexp _ -> true
      | _ -> false)

(* A lowercase name, written plain or escaped, is read as a record field after
   another name at the start of braces: see [Res_printer]'s block rows. A
   function may print as [x => ...] or [async x => ...]; one that prints its
   parameters in parentheses only gets parentheses it doesn't need. *)
let starts_with_lident =
  starts_with ~atom:(fun e ->
      match e.Parsetree.pexp_desc with
      | Pexp_ident {txt = Lident _} | Pexp_fun _ -> true
      | _ -> false)
