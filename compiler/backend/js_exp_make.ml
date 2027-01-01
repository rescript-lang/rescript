(* Copyright (C) 2015-2016 Bloomberg Finance L.P.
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

let no_side_effect = Js_analyzer.no_side_effect_expression

type t = J.expression

(*
  [remove_pure_sub_exp x]
  Remove pure part of the expression (minor optimization)
  and keep the non-pure part while preserve the semantics
  (modulo return value)
  It will return None if  [x] is pure
 *)
let preserve_source_loc (parent : t) (child : t) =
  match (parent.source_loc, child.source_loc) with
  | Some _, None -> {child with source_loc = parent.source_loc}
  | _ -> child

let rec remove_pure_sub_exp (x : t) : t option =
  match x.expression_desc with
  | Var _ | Str _ | Template_literal _ | Json_literal _ | Number _ ->
    None (* Can be refined later *)
  | Array_index (a, b) ->
    if is_pure_sub_exp a && is_pure_sub_exp b then None else Some x
  | Array xs -> if List.for_all is_pure_sub_exp xs then None else Some x
  | Seq (a, b) -> (
    match (remove_pure_sub_exp a, remove_pure_sub_exp b) with
    | None, None -> None
    | Some u, Some v -> Some {x with expression_desc = Seq (u, v)}
    (* may still have some simplification*)
    | None, Some v -> Some (preserve_source_loc x v)
    | Some u, None -> Some (preserve_source_loc x u))
  | _ -> Some x

and is_pure_sub_exp (x : t) = remove_pure_sub_exp x = None

let var id : t =
  {expression_desc = Var (Id id); comment = None; source_loc = None}

(* only used in property access,
    Invariant: it should not call an external module .. *)

let js_global (v : string) = var (Ext_ident.create_js v)
let undefined : t =
  {
    expression_desc = Undefined {is_unit = false};
    comment = None;
    source_loc = None;
  }
let nil : t = {expression_desc = Null; comment = None; source_loc = None}

let call ?comment ~info e0 args : t =
  {expression_desc = Call (e0, args, info); comment; source_loc = None}

let jsx ~callee ~tag ~spread ~props ~children ~key ~multi ~fragment : t =
  {
    expression_desc =
      Jsx {callee; tag; spread; props; children; key; multi; fragment};
    comment = None;
    source_loc = None;
  }

let tagged_template call_expr string_args value_args : t =
  {
    expression_desc = Tagged_template (call_expr, string_args, value_args);
    comment = None;
    source_loc = None;
  }

let interpolated_template segments values : t =
  let literal_segment (value : t) =
    if value.comment <> None then None
    else
      match value.expression_desc with
      | Str semantic -> Some (String_literal.template_from_semantic semantic)
      | Template_literal segment -> Some segment
      | _ -> None
  in
  let rec merge rev_segments rev_values rev_parts segments values =
    match (segments, values) with
    | [], [] ->
      let segment = String_literal.concat_template (List.rev rev_parts) in
      (List.rev (segment :: rev_segments), List.rev rev_values)
    | next_segment :: rest, value :: values -> (
      match literal_segment value with
      | Some literal ->
        merge rev_segments rev_values
          (next_segment :: literal :: rev_parts)
          rest values
      | None ->
        let segment = String_literal.concat_template (List.rev rev_parts) in
        merge (segment :: rev_segments) (value :: rev_values) [next_segment]
          rest values)
    | _ -> assert false
  in
  let segments, values =
    match segments with
    | segment :: segments -> merge [] [] [segment] segments values
    | [] -> assert false
  in
  let expression_desc =
    match (segments, values) with
    | [segment], [] -> J.Template_literal segment
    | _ -> J.Interpolated_template {segments; values}
  in
  {expression_desc; comment = None; source_loc = None}

let runtime_var_dot (x : string) (e1 : string) : J.expression =
  {
    expression_desc =
      Var
        (Qualified
           ( {
               id = Ident.create_persistent x;
               kind = Runtime;
               dynamic_import = false;
             },
             Some e1 ));
    comment = None;
    source_loc = None;
  }

let ml_var_dot (id : Ident.t) e : J.expression =
  {
    expression_desc =
      Var (Qualified ({id; kind = Ml; dynamic_import = false}, Some e));
    comment = None;
    source_loc = None;
  }

(**
   module as a value
   {[
     var http = require("http")
   ]}
*)
let external_var_field ?import_attributes ?file ~external_name:name
    (id : Ident.t) ~field ~default : t =
  {
    expression_desc =
      Var
        (Qualified
           ( {
               id;
               kind = External {name; default; import_attributes; file};
               dynamic_import = false;
             },
             Some field ));
    comment = None;
    source_loc = None;
  }

let external_var ?import_attributes ~external_name (id : Ident.t) : t =
  {
    expression_desc =
      Var
        (Qualified
           ( {
               id;
               kind =
                 External
                   {
                     name = external_name;
                     default = false;
                     import_attributes;
                     file = None;
                   };
               dynamic_import = false;
             },
             None ));
    comment = None;
    source_loc = None;
  }

let ml_module_as_var (id : Ident.t) : t =
  {
    expression_desc =
      Var (Qualified ({id; kind = Ml; dynamic_import = false}, None));
    comment = None;
    source_loc = None;
  }

(* Static_index .....................**)
let runtime_call module_name fn_name args =
  call ~info:Js_call_info.builtin_runtime_call
    (runtime_var_dot module_name fn_name)
    args

let pure_runtime_call module_name fn_name args =
  call ~comment:Literals.pure ~info:Js_call_info.builtin_runtime_call
    (runtime_var_dot module_name fn_name)
    args

let str txt : t = {expression_desc = Str txt; comment = None; source_loc = None}

let template_literal segment : t =
  {
    expression_desc = Template_literal segment;
    comment = None;
    source_loc = None;
  }

let json_literal source : t =
  {expression_desc = Json_literal source; comment = None; source_loc = None}

let raw_js_code (raw : Js_raw_info.t) : t =
  {
    expression_desc = Raw_js_code {raw with code = String.trim raw.code};
    comment = None;
    source_loc = None;
  }

let array es : t =
  {expression_desc = Array es; comment = None; source_loc = None}

let record_rest fields source : t =
  {
    expression_desc = Record_rest (fields, source);
    comment = None;
    source_loc = None;
  }

let some_comment = None

let optional_block e : J.expression =
  {
    expression_desc = Optional_block (e, false);
    comment = some_comment;
    source_loc = None;
  }

let optional_not_nest_block e : J.expression =
  {
    expression_desc = Optional_block (e, true);
    comment = None;
    source_loc = None;
  }

(** used in normal property
    like [e.length], no dependency introduced
*)
let dot (e0 : t) (e1 : string) : t =
  {
    expression_desc = Static_index (e0, e1, None);
    comment = None;
    source_loc = None;
  }

let module_access (e : t) (name : string) (pos : int32) =
  let name = Ext_ident.convert name in
  match e.expression_desc with
  | Caml_block (l, _, _) when no_side_effect e -> (
    match Ext_list.nth_opt l (Int32.to_int pos) with
    | Some x -> x
    | None ->
      {
        expression_desc = Static_index (e, name, Some pos);
        comment = None;
        source_loc = None;
      })
  | _ ->
    {
      expression_desc = Static_index (e, name, Some pos);
      comment = None;
      source_loc = None;
    }

let make_block (tag_info : J.tag_info) (es : t list)
    (mutable_flag : J.mutable_flag) : t =
  {
    expression_desc = Caml_block (es, mutable_flag, tag_info);
    comment = None;
    source_loc = None;
  }

module L = Literals

(* ATTENTION: this is relevant to how we encode string, boolean *)
let typeof (e : t) : t =
  match e.expression_desc with
  (* Folding to a constant drops [e], so it must not run code, such as a call
     in an array element or the operand of [.length] *)
  | (Number _ | Length _) when no_side_effect e -> str L.js_type_number
  | Str _ | Template_literal _ -> str L.js_type_string
  | Array _ when no_side_effect e -> str L.js_type_object
  | Bool _ -> str L.js_type_boolean
  | _ -> {expression_desc = Typeof e; comment = None; source_loc = None}

let instanceof (e0 : t) (e1 : t) : t =
  {
    expression_desc = Bin (InstanceOf, e0, e1);
    comment = None;
    source_loc = None;
  }

let is_array (e0 : t) : t =
  let f = dot (js_global "Array") "isArray" in
  {
    expression_desc = Call (f, [e0], Js_call_info.js_call);
    comment = None;
    source_loc = None;
  }

let new_ e0 args : t =
  {expression_desc = New (e0, args); comment = None; source_loc = None}

let unit : t =
  {
    expression_desc = Undefined {is_unit = true};
    comment = None;
    source_loc = None;
  }

(* we can do constant folding here, but need to make sure the result is consistent
   {[
     let f x = string_of_int x
     ;; f 3
   ]}
   {[
     string_of_int 3
   ]}
   Used in [string_of_int] and format "%d"
   TODO: optimize
*)

(* Attention: Shared *mutable state* is evil,
   [Js_fun_env.make] creates a mutable state ..
*)

let ocaml_fun ?immutable_mask ?directive ~return_unit ~async ~one_unit_arg
    params body : t =
  let params = if one_unit_arg then [] else params in
  let len = List.length params in
  {
    expression_desc =
      Fun
        {
          is_method = false;
          params;
          body;
          env = Js_fun_env.make ?immutable_mask len;
          return_unit;
          async;
          directive;
        };
    comment = None;
    source_loc = None;
  }

let method_ ?directive ~async ~return_unit params body : t =
  let len = List.length params in
  {
    expression_desc =
      Fun
        {
          is_method = true;
          params;
          body;
          env = Js_fun_env.make len;
          return_unit;
          async;
          directive;
        };
    comment = None;
    source_loc = None;
  }

let dummy_obj (info : Lambda.tag_info) : t =
  (* TODO:
     for record it is [{}]
     for other it is [[]]
  *)
  match info with
  | Blk_record {array = false}
  | Blk_module _ | Blk_constructor _ | Blk_record_inlined _ | Blk_poly_var
  | Blk_extension | Blk_record_ext _ ->
    {comment = None; source_loc = None; expression_desc = Object []}
  | Blk_record {array = true} | Blk_tuple | Blk_module_export _ ->
    {comment = None; source_loc = None; expression_desc = Array []}

(* TODO: complete
    pure ...
*)
let rec seq ?comment (e0 : t) (e1 : t) : t =
  match (e0.expression_desc, e1.expression_desc) with
  | ( ( Seq (a, {expression_desc = Number _ | Undefined _})
      | Seq ({expression_desc = Number _ | Undefined _}, a) ),
      _ ) ->
    seq ?comment a e1
  | _, Seq ({expression_desc = Number _ | Undefined _}, a) ->
    (* Return value could not be changed*)
    seq ?comment e0 a
  | _, Seq (a, ({expression_desc = Number _ | Undefined _} as v)) ->
    (* Return value could not be changed*)
    seq ?comment (seq e0 a) v
  | (Number _ | Var _ | Undefined _), _ -> e1
  | _ -> {expression_desc = Seq (e0, e1); comment; source_loc = None}

let zero_int_literal : t =
  {
    expression_desc = Number (Int {i = 0l; c = None});
    comment = None;
    source_loc = None;
  }

let one_int_literal : t =
  {
    expression_desc = Number (Int {i = 1l; c = None});
    comment = None;
    source_loc = None;
  }

let two_int_literal : t =
  {
    expression_desc = Number (Int {i = 2l; c = None});
    comment = None;
    source_loc = None;
  }

let three_int_literal : t =
  {
    expression_desc = Number (Int {i = 3l; c = None});
    comment = None;
    source_loc = None;
  }

let four_int_literal : t =
  {
    expression_desc = Number (Int {i = 4l; c = None});
    comment = None;
    source_loc = None;
  }

let five_int_literal : t =
  {
    expression_desc = Number (Int {i = 5l; c = None});
    comment = None;
    source_loc = None;
  }

let six_int_literal : t =
  {
    expression_desc = Number (Int {i = 6l; c = None});
    comment = None;
    source_loc = None;
  }

let seven_int_literal : t =
  {
    expression_desc = Number (Int {i = 7l; c = None});
    comment = None;
    source_loc = None;
  }

let eight_int_literal : t =
  {
    expression_desc = Number (Int {i = 8l; c = None});
    comment = None;
    source_loc = None;
  }

let nine_int_literal : t =
  {
    expression_desc = Number (Int {i = 9l; c = None});
    comment = None;
    source_loc = None;
  }

let int ?comment ?c i : t =
  {expression_desc = Number (Int {i; c}); comment; source_loc = None}

let bigint sign i : t =
  {
    expression_desc = Number (BigInt {positive = sign; value = i});
    comment = None;
    source_loc = None;
  }

let zero_bigint_literal : t =
  {
    expression_desc = Number (BigInt {positive = true; value = "0"});
    comment = None;
    source_loc = None;
  }

let small_int i : t =
  match i with
  | 0 -> zero_int_literal
  | 1 -> one_int_literal
  | 2 -> two_int_literal
  | 3 -> three_int_literal
  | 4 -> four_int_literal
  | 5 -> five_int_literal
  | 6 -> six_int_literal
  | 7 -> seven_int_literal
  | 8 -> eight_int_literal
  | 9 -> nine_int_literal
  | i -> int (Int32.of_int i)

let true_ : t = {comment = None; source_loc = None; expression_desc = Bool true}
let false_ : t =
  {comment = None; source_loc = None; expression_desc = Bool false}
let bool v = if v then true_ else false_

let float f : t =
  {expression_desc = Number (Float {f}); comment = None; source_loc = None}

let negative_zero_float_lit : t =
  {
    expression_desc = Number (Float {f = "-0."});
    comment = None;
    source_loc = None;
  }

let float_mod e1 e2 : J.expression =
  {comment = None; source_loc = None; expression_desc = Bin (Mod, e1, e2)}

let array_index (e0 : t) (e1 : t) : t =
  match (e0.expression_desc, e1.expression_desc) with
  | Array l, Number (Int {i; _})
  (* Float i -- should not appear here *)
    when no_side_effect e0 -> (
    match Ext_list.nth_opt l (Int32.to_int i) with
    | None ->
      {
        expression_desc = Array_index (e0, e1);
        comment = None;
        source_loc = None;
      }
    | Some x -> x (* FIX #3084*))
  | _ ->
    {expression_desc = Array_index (e0, e1); comment = None; source_loc = None}

let array_index_by_int (e : t) (pos : int32) : t =
  match e.expression_desc with
  | (Array l (* Float i -- should not appear here *) | Caml_block (l, _, _))
    when no_side_effect e -> (
    match Ext_list.nth_opt l (Int32.to_int pos) with
    | Some x -> x
    | None ->
      {
        expression_desc = Array_index (e, int pos);
        comment = None;
        source_loc = None;
      })
  | _ ->
    {
      expression_desc = Array_index (e, int pos);
      comment = None;
      source_loc = None;
    }

let record_access (e : t) (name : string) (pos : int32) =
  match e.expression_desc with
  | (Array l (* Float i -- should not appear here *) | Caml_block (l, _, _))
    when no_side_effect e -> (
    match Ext_list.nth_opt l (Int32.to_int pos) with
    | Some x -> x
    | None ->
      {
        expression_desc = Static_index (e, name, Some pos);
        comment = None;
        source_loc = None;
      })
  | _ ->
    {
      expression_desc = Static_index (e, name, Some pos);
      comment = None;
      source_loc = None;
    }

(* The same as {!record_access} except tag*)
let inline_record_access = record_access

let variant_access (e : t) (pos : int32) =
  inline_record_access e ("_" ^ Int32.to_string pos) pos

let cons_access (e : t) (pos : int32) =
  inline_record_access e
    (match pos with
    | 0l -> Literals.hd
    | 1l -> Literals.tl
    | _ -> "_" ^ Int32.to_string pos)
    pos

let poly_var_tag_access (e : t) =
  match e.expression_desc with
  | Caml_block (l, _, _) when no_side_effect e -> (
    match l with
    | x :: _ -> x
    | [] -> assert false)
  | _ ->
    {
      expression_desc = Static_index (e, Literals.polyvar_hash, Some 0l);
      comment = None;
      source_loc = None;
    }

let poly_var_value_access (e : t) =
  match e.expression_desc with
  | Caml_block (l, _, _) when no_side_effect e -> (
    match l with
    | _ :: v :: _ -> v
    | _ -> assert false)
  | _ ->
    {
      expression_desc = Static_index (e, Literals.polyvar_value, Some 1l);
      comment = None;
      source_loc = None;
    }

let extension_access (e : t) name (pos : int32) : t =
  match e.expression_desc with
  | (Array l (* Float i -- should not appear here *) | Caml_block (l, _, _))
    when no_side_effect e -> (
    match Ext_list.nth_opt l (Int32.to_int pos) with
    | Some x -> x
    | None ->
      let name =
        match name with
        | Some n -> n
        | None -> "_" ^ Int32.to_string pos
      in
      {
        expression_desc = Static_index (e, name, Some pos);
        comment = None;
        source_loc = None;
      })
  | _ ->
    let name =
      match name with
      | Some n -> n
      | None -> "_" ^ Int32.to_string pos
    in
    {
      expression_desc = Static_index (e, name, Some pos);
      comment = None;
      source_loc = None;
    }

let assign e0 e1 : t =
  {expression_desc = Bin (Eq, e0, e1); comment = None; source_loc = None}

let record_assign (e : t) (pos : int32) (name : string) (value : t) =
  match e.expression_desc with
  | Array _
  (*
     Temporary block -- address not held
     Optimize cases like this which is really
     rare {[
                  (ref x) :=  3
                ]}
             *)
  | Caml_block _
    when no_side_effect e ->
    value
  | _ ->
    assign
      {
        expression_desc = Static_index (e, name, Some pos);
        comment = None;
        source_loc = None;
      }
      value

let extension_assign (e : t) (pos : int32) name (value : t) =
  match e.expression_desc with
  | Array _
  (*
           Temporary block -- address not held
           Optimize cases like this which is really
           rare {[
                  (ref x) :=  3
                ]}
             *)
  | Caml_block _
    when no_side_effect e ->
    value
  | _ ->
    assign
      {
        expression_desc = Static_index (e, name, Some pos);
        comment = None;
        source_loc = None;
      }
      value

(* This is a property access not external module *)

let array_length (e : t) : t =
  match e.expression_desc with
  (* TODO: use array instead? *)
  | (Array l | Caml_block (l, _, _)) when no_side_effect e ->
    int (Int32.of_int (List.length l))
  | _ -> {expression_desc = Length e; comment = None; source_loc = None}

let string_literal_semantic (e : t) =
  match e.expression_desc with
  | Str semantic -> Some semantic
  | Template_literal segment -> Some (String_literal.template_semantic segment)
  | _ -> None

let string_length (e : t) : t =
  match string_literal_semantic e with
  | Some semantic -> int (Int32.of_int (String_literal.utf16_length semantic))
  | None -> {expression_desc = Length e; comment = None; source_loc = None}

let rec string_append ?comment (e : t) (el : t) : t =
  let append () : t =
    {comment; source_loc = None; expression_desc = String_append (e, el)}
  in
  let concat (base : t) a b = {base with expression_desc = Str (a ^ b)} in
  match (string_literal_semantic e, string_literal_semantic el) with
  | Some "", _ -> el
  | _, Some "" -> e
  | Some a, Some b -> {(concat e a b) with comment; source_loc = None}
  | _ -> (
    match (e.expression_desc, el.expression_desc) with
    | String_append (a, b_expr), String_append (c_expr, d) -> (
      match
        (string_literal_semantic b_expr, string_literal_semantic c_expr)
      with
      | Some b, Some c ->
        string_append ?comment (string_append a (concat b_expr b c)) d
      | _ -> append ())
    | _, String_append (b, c) -> (
      match (string_literal_semantic e, string_literal_semantic b) with
      | Some a, Some b -> string_append ?comment (concat e a b) c
      | _ -> append ())
    | String_append (c, b_expr), _ -> (
      match (string_literal_semantic b_expr, string_literal_semantic el) with
      | Some b, Some a -> string_append ?comment c (concat b_expr b a)
      | _ -> append ())
    | _ -> append ())

let object_entries ?dup properties : J.object_entry list =
  (match dup with
    | Some e -> [J.Record_spread e]
    | None -> [])
  @ List.map (fun (name, value) -> J.Object_property (name, value)) properties

let obj ?dup properties : t =
  {
    expression_desc = Object (object_entries ?dup properties);
    comment = None;
    source_loc = None;
  }

let obj_entries entries : t =
  {expression_desc = Object entries; comment = None; source_loc = None}

let rec triple_equal ?comment (e0 : t) (e1 : t) : t =
  match (e0.expression_desc, e1.expression_desc) with
  | ( (Null | Undefined _),
      (Bool _ | Number _ | Typeof _ | Fun _ | Array _ | Caml_block _) )
    when no_side_effect e1 ->
    false_
  | ( (Bool _ | Number _ | Typeof _ | Fun _ | Array _ | Caml_block _),
      (Null | Undefined _) )
    when no_side_effect e0 ->
    false_
  | Number (Int {i = i0; _}), Number (Int {i = i1; _}) -> bool (i0 = i1)
  | Optional_block (a, _), Optional_block (b, _) -> triple_equal ?comment a b
  | Undefined _, Optional_block _
  | Optional_block _, Undefined _
  | Null, Undefined _
  | Undefined _, Null
    when no_side_effect e0 && no_side_effect e1 ->
    false_
  | Null, Null | Undefined _, Undefined _ -> true_
  | _ -> {expression_desc = Bin (EqEqEq, e0, e1); comment; source_loc = None}

let bin (op : J.binop) (e0 : t) (e1 : t) : t =
  match (op, e0.expression_desc, e1.expression_desc) with
  | EqEqEq, _, _ -> triple_equal e0 e1
  | Ge, Length e, Number (Int {i = 0l}) when no_side_effect e ->
    true_ (* x.length >=0 | [x] is pure  -> true*)
  | Gt, Length _, Number (Int {i = 0l}) ->
    (* [e] is kept so no side effect check needed *)
    {expression_desc = Bin (NotEqEq, e0, e1); comment = None; source_loc = None}
  | _ -> {expression_desc = Bin (op, e0, e1); comment = None; source_loc = None}

(* TODO: Constant folding, Google Closure will do that?,
   Even if Google Clsoure can do that, we will see how it interact with other
   optimizations
   We wrap all boolean functions here, since OCaml boolean is a
   bit different from Javascript, so that we can change it in the future

   Note that
   {[ "" && 3 ]}
     return  "" instead of false, so [e1] is indeed useful
   optimization if [e1 = e2], then and_ e1 e2 -> e2
     be careful for side effect
*)

(**
  [push_negation e] attempts to simplify a negated expression by pushing the negation
  deeper into the expression tree. Returns [Some simplified] if simplification is possible,
  [None] otherwise.

  Simplification rules:
  - [!(not e)] -> [e]
  - [!true] -> [false]
  - [!false] -> [true]
  - [!(a === b)] -> [a !== b]
  - [!(a !== b)] -> [a === b]
  - [!(a && b)] -> [!a || !b]  (De Morgan's law)
  - [!(a || b)] -> [!a && !b]  (De Morgan's law)
*)
let rec push_negation (e : t) : t option =
  match e.expression_desc with
  | Js_not e -> Some e
  | Bool b -> Some (bool (not b))
  | Bin (EqEqEq, a, b) -> Some {e with expression_desc = Bin (NotEqEq, a, b)}
  | Bin (NotEqEq, a, b) -> Some {e with expression_desc = Bin (EqEqEq, a, b)}
  | Bin (And, a, b) -> (
    match (push_negation a, push_negation b) with
    | Some a_, Some b_ -> Some {e with expression_desc = Bin (Or, a_, b_)}
    | _ -> None)
  | Bin (Or, a, b) -> (
    match (push_negation a, push_negation b) with
    | Some a_, Some b_ -> Some {e with expression_desc = Bin (And, a_, b_)}
    | _ -> None)
  | _ -> None

(* Depth limit to prevent exponential blowup in simplify_and_/simplify_or_ *)
let simplify_max_depth = 10

(**
  [simplify_and_ e1 e2] attempts to simplify the boolean AND expression [e1 && e2].
  Returns [Some simplified] if simplification is possible, [None] otherwise.

  Basic simplification rules:
  - [false && e] -> [false]
  - [true && e] -> [e] 
  - [e && false] -> [false]
  - [e && true] -> [e]
  - [(a && b) && e] -> If either [a && e] or [b && e] can be simplified, 
                       creates new AND expression with simplified parts: [(a' && b')]
  - [(a || b) && e] -> If either [a && e] or [b && e] can be simplified,
                       creates new OR expression with simplified parts: [(a' || b')]

  Type check optimizations:
  - [(typeof x === "boolean") && (x === true/false)] -> [x === true/false]
  - [(typeof x === "string") && (x === "abc")] -> [x === "abc"]
  - [(typeof x === "number") && (x === 123)] -> [x === 123]
  - [(typeof x === "boolean" | "string" | "number") && (x === boolean/null/undefined/123/"hello")] -> [false]
  - [(Array.isArray(x)) && (x === boolean/null/undefined/123/"hello")] -> [false]

  - [(typeof x === "boolean") && (x)] -> [(x == true)]
  - [(typeof x === "boolean") && (!x)] -> [(x == false)]
  - [(typeof x === "boolean") && (x !== true/false)] -> [(x == false/true)]
  - [(typeof x === "string") && (x !== "abc")] -> unchanged
  - [(typeof x === "number") && (x !== 123)] -> unchanged
  - [(typeof x === "object") && (x !== null)] -> unchanged
  - [(typeof x === "boolean" | "string" | "number" | "object") && (x !== boolean/null/undefined/123/"hello")] -> [typeof x === ...]
  - [(Array.isArray(x)) && (x !== boolean/null/undefined/123/"hello")] -> [Array.isArray(x)]

  Equality optimizations:
  - [e && e] -> [e]
  - [(x === boolean/null/undefined/123/"hello") && (x === boolean/null/undefined/123/"hello")] -> [false] (when not equal)
  - [(x === boolean/null/undefined/123/"hello") && (x !== boolean/null/undefined/123/"hello")] -> [false] (when equal)
  - [(x === boolean/null/undefined/123/"hello") && (x !== boolean/null/undefined/123/"hello")] -> [(x === ...)] (when not equal)

  Note: The function preserves the semantics of the original expression while
  attempting to reduce it to a simpler form. If no simplification is possible,
  returns [None].
*)
let rec simplify_and_ ~n (e1 : t) (e2 : t) : t option =
  (* Bail out if recursion is too deep to prevent exponential blowup *)
  if n > simplify_max_depth then None
  else
    let res =
      match (e1.expression_desc, e2.expression_desc) with
      | Bool false, _ -> Some false_
      | _, Bool false -> Some false_
      | Bool true, _ -> Some e2
      | _, Bool true -> Some e1
      | Bin (And, a, b), _ -> (
        let ao = simplify_and_ ~n:(n + 1) a e2 in
        let bo = simplify_and_ ~n:(n + 1) b e2 in
        match (ao, bo) with
        | None, None -> (
          match simplify_and_ ~n:(n + 1) a b with
          | None -> None
          | Some e -> simplify_and_force ~n:(n + 1) e e2)
        | Some a_, None -> simplify_and_force ~n:(n + 1) a_ b
        | None, Some b_ -> simplify_and_force ~n:(n + 1) a b_
        | Some a_, Some b_ -> simplify_and_force ~n:(n + 1) a_ b_)
      | _, Bin (And, a, b) ->
        simplify_and_ ~n:(n + 1)
          {
            expression_desc = Bin (And, e1, a);
            comment = None;
            source_loc = None;
          }
          b
      | Bin (Or, a, b), _ -> (
        let ao = simplify_and_ ~n:(n + 1) a e2 in
        let bo = simplify_and_ ~n:(n + 1) b e2 in
        match (ao, bo) with
        | Some {expression_desc = Bool false}, None ->
          Some
            {
              expression_desc = Bin (And, b, e2);
              comment = None;
              source_loc = None;
            }
        | None, Some {expression_desc = Bool false} ->
          Some
            {
              expression_desc = Bin (And, a, e2);
              comment = None;
              source_loc = None;
            }
        | None, _ | _, None -> (
          match simplify_or_ ~n:(n + 1) a b with
          | None -> None
          | Some e -> simplify_and_force ~n:(n + 1) e e2)
        | Some a_, Some b_ -> simplify_or_force ~n:(n + 1) a_ b_)
      | ( Bin
            ( EqEqEq,
              {expression_desc = Typeof {expression_desc = Var ia}},
              {expression_desc = Str "boolean"} ),
          (Bin (EqEqEq, {expression_desc = Var ib}, {expression_desc = Bool _})
           as b) )
      | ( (Bin (EqEqEq, {expression_desc = Var ib}, {expression_desc = Bool _})
           as b),
          Bin
            ( EqEqEq,
              {expression_desc = Typeof {expression_desc = Var ia}},
              {expression_desc = Str "boolean"} ) )
        when Js_op_util.same_vident ia ib ->
        Some {expression_desc = b; comment = None; source_loc = None}
      | ( Bin
            ( EqEqEq,
              {expression_desc = Typeof {expression_desc = Var ia}},
              {expression_desc = Str "string"} ),
          (Bin (EqEqEq, {expression_desc = Var ib}, {expression_desc = Str _})
           as s) )
      | ( (Bin (EqEqEq, {expression_desc = Var ib}, {expression_desc = Str _})
           as s),
          Bin
            ( EqEqEq,
              {expression_desc = Typeof {expression_desc = Var ia}},
              {expression_desc = Str "string"} ) )
        when Js_op_util.same_vident ia ib ->
        Some {expression_desc = s; comment = None; source_loc = None}
      | ( Bin
            ( EqEqEq,
              {expression_desc = Typeof {expression_desc = Var ia}},
              {expression_desc = Str "number"} ),
          (Bin (EqEqEq, {expression_desc = Var ib}, {expression_desc = Number _})
           as i) )
      | ( (Bin (EqEqEq, {expression_desc = Var ib}, {expression_desc = Number _})
           as i),
          Bin
            ( EqEqEq,
              {expression_desc = Typeof {expression_desc = Var ia}},
              {expression_desc = Str "number"} ) )
        when Js_op_util.same_vident ia ib ->
        Some {expression_desc = i; comment = None; source_loc = None}
      | ( Bin
            ( EqEqEq,
              {expression_desc = Typeof {expression_desc = Var ia}},
              {expression_desc = Str ("boolean" | "string" | "number")} ),
          Bin
            ( EqEqEq,
              {expression_desc = Var ib},
              {expression_desc = Bool _ | Null | Undefined _ | Number _ | Str _}
            ) )
      | ( Bin
            ( EqEqEq,
              {expression_desc = Var ib},
              {expression_desc = Bool _ | Null | Undefined _ | Number _ | Str _}
            ),
          Bin
            ( EqEqEq,
              {expression_desc = Typeof {expression_desc = Var ia}},
              {expression_desc = Str ("boolean" | "string" | "number")} ) )
        when Js_op_util.same_vident ia ib ->
        (* Note: cases boolean / Bool _, number / Number _, string / Str _ are handled above *)
        Some false_
      | ( Call
            ( ({expression_desc = Static_index _} as fn),
              [{expression_desc = Var ia}],
              _ ),
          Bin
            ( EqEqEq,
              {expression_desc = Var ib},
              {expression_desc = Bool _ | Null | Undefined _ | Number _ | Str _}
            ) )
      | ( Bin
            ( EqEqEq,
              {expression_desc = Var ib},
              {expression_desc = Bool _ | Null | Undefined _ | Number _ | Str _}
            ),
          Call
            ( ({expression_desc = Static_index _} as fn),
              [{expression_desc = Var ia}],
              _ ) )
        when Js_analyzer.is_array_function fn && Js_op_util.same_vident ia ib ->
        Some false_
      | ( Bin
            ( EqEqEq,
              {expression_desc = Typeof {expression_desc = Var ia}},
              {expression_desc = Str "boolean"} ),
          Var ib )
      | ( Var ib,
          Bin
            ( EqEqEq,
              {expression_desc = Typeof {expression_desc = Var ia}},
              {expression_desc = Str "boolean"} ) )
        when Js_op_util.same_vident ia ib ->
        Some
          {
            expression_desc =
              Bin
                ( EqEqEq,
                  {expression_desc = Var ib; comment = None; source_loc = None},
                  true_ );
            comment = None;
            source_loc = None;
          }
      | ( Bin
            ( EqEqEq,
              {expression_desc = Typeof {expression_desc = Var ia}},
              {expression_desc = Str "boolean"} ),
          Js_not {expression_desc = Var ib} )
      | ( Js_not {expression_desc = Var ib},
          Bin
            ( EqEqEq,
              {expression_desc = Typeof {expression_desc = Var ia}},
              {expression_desc = Str "boolean"} ) )
        when Js_op_util.same_vident ia ib ->
        Some
          {
            expression_desc =
              Bin
                ( EqEqEq,
                  {expression_desc = Var ib; comment = None; source_loc = None},
                  false_ );
            comment = None;
            source_loc = None;
          }
      | ( Bin
            ( EqEqEq,
              {expression_desc = Typeof {expression_desc = Var ia}},
              {expression_desc = Str "boolean"} ),
          Bin (NotEqEq, {expression_desc = Var ib}, {expression_desc = Bool b})
        )
      | ( Bin (NotEqEq, {expression_desc = Var ib}, {expression_desc = Bool b}),
          Bin
            ( EqEqEq,
              {expression_desc = Typeof {expression_desc = Var ia}},
              {expression_desc = Str "boolean"} ) )
        when Js_op_util.same_vident ia ib ->
        (* A boolean other than [b] is [!b] *)
        Some
          {
            expression_desc =
              Bin
                ( EqEqEq,
                  {expression_desc = Var ib; comment = None; source_loc = None},
                  {
                    expression_desc = Bool (not b);
                    comment = None;
                    source_loc = None;
                  } );
            comment = None;
            source_loc = None;
          }
      | ( Bin
            ( EqEqEq,
              {expression_desc = Typeof {expression_desc = Var ia}},
              {expression_desc = Str "string"} ),
          Bin (NotEqEq, {expression_desc = Var ib}, {expression_desc = Str _}) )
      | ( Bin (NotEqEq, {expression_desc = Var ib}, {expression_desc = Str _}),
          Bin
            ( EqEqEq,
              {expression_desc = Typeof {expression_desc = Var ia}},
              {expression_desc = Str "string"} ) )
        when Js_op_util.same_vident ia ib ->
        None
      | ( Bin
            ( EqEqEq,
              {expression_desc = Typeof {expression_desc = Var ia}},
              {expression_desc = Str "number"} ),
          Bin (NotEqEq, {expression_desc = Var ib}, {expression_desc = Number _})
        )
      | ( Bin (NotEqEq, {expression_desc = Var ib}, {expression_desc = Number _}),
          Bin
            ( EqEqEq,
              {expression_desc = Typeof {expression_desc = Var ia}},
              {expression_desc = Str "number"} ) )
        when Js_op_util.same_vident ia ib ->
        None
      | ( Bin
            ( EqEqEq,
              {expression_desc = Typeof {expression_desc = Var ia}},
              {expression_desc = Str "object"} ),
          Bin (NotEqEq, {expression_desc = Var ib}, {expression_desc = Null}) )
      | ( Bin (NotEqEq, {expression_desc = Var ib}, {expression_desc = Null}),
          Bin
            ( EqEqEq,
              {expression_desc = Typeof {expression_desc = Var ia}},
              {expression_desc = Str "object"} ) )
        when Js_op_util.same_vident ia ib ->
        None
      | ( (Bin
             ( EqEqEq,
               {expression_desc = Typeof {expression_desc = Var ia}},
               {
                 expression_desc =
                   Str ("boolean" | "string" | "number" | "object");
               } ) as typeof),
          Bin
            ( NotEqEq,
              {expression_desc = Var ib},
              {expression_desc = Bool _ | Null | Undefined _ | Number _ | Str _}
            ) )
      | ( Bin
            ( NotEqEq,
              {expression_desc = Var ib},
              {expression_desc = Bool _ | Null | Undefined _} ),
          (Bin
             ( EqEqEq,
               {expression_desc = Typeof {expression_desc = Var ia}},
               {
                 expression_desc =
                   Str ("boolean" | "string" | "number" | "object");
               } ) as typeof) )
        when Js_op_util.same_vident ia ib ->
        (* Note: cases boolean / Bool _, number / Number _, string / Str _, object / Null are handled above *)
        Some {expression_desc = typeof; comment = None; source_loc = None}
      | ( (Call
             ( ({expression_desc = Static_index _} as fn),
               [{expression_desc = Var ia}],
               _ ) as is_array),
          Bin
            ( NotEqEq,
              {expression_desc = Var ib},
              {expression_desc = Bool _ | Null | Undefined _ | Number _ | Str _}
            ) )
      | ( Bin
            ( NotEqEq,
              {expression_desc = Var ib},
              {expression_desc = Bool _ | Null | Undefined _ | Number _ | Str _}
            ),
          (Call
             ( ({expression_desc = Static_index _} as fn),
               [{expression_desc = Var ia}],
               _ ) as is_array) )
        when Js_analyzer.is_array_function fn && Js_op_util.same_vident ia ib ->
        Some {expression_desc = is_array; comment = None; source_loc = None}
      | _ when Js_analyzer.eq_expression e1 e2 -> Some e1
      | ( Bin
            ( EqEqEq,
              {expression_desc = Var ia},
              {
                expression_desc =
                  (Bool _ | Null | Undefined _ | Number _ | Str _) as v1;
              } ),
          Bin
            ( EqEqEq,
              {expression_desc = Var ib},
              {
                expression_desc =
                  (Bool _ | Null | Undefined _ | Number _ | Str _) as v2;
              } ) )
        when Js_op_util.same_vident ia ib -> (
        match Js_analyzer.eq_literal v1 v2 with
        | Some true -> Some e1
        | Some false -> Some false_
        | None -> None)
      | ( Bin
            ( ((EqEqEq | NotEqEq) as op1),
              {expression_desc = Var ia},
              {
                expression_desc =
                  (Bool _ | Null | Undefined _ | Number _ | Str _) as v1;
              } ),
          Bin
            ( ((EqEqEq | NotEqEq) as op2),
              {expression_desc = Var ib},
              {
                expression_desc =
                  (Bool _ | Null | Undefined _ | Number _ | Str _) as v2;
              } ) )
        when Js_op_util.same_vident ia ib && op1 != op2 -> (
        match Js_analyzer.eq_literal v1 v2 with
        | Some true -> Some false_
        | Some false -> if op1 = EqEqEq then Some e1 else Some e2
        | None -> None)
      | _ -> None
    in
    res

and simplify_and_force ~n (e1 : t) (e2 : t) : t option =
  match simplify_and_ ~n e1 e2 with
  | None ->
    Some
      {expression_desc = Bin (And, e1, e2); comment = None; source_loc = None}
  | x -> x

(**
  [simplify_or_ e1 e2] attempts to simplify the boolean OR expression [e1 || e2].
  Returns [Some simplified] if simplification is possible, [None] otherwise.

  Basic simplification rules:
  - [true || e] -> [true]
  - [e || true] -> [true]
  - [false || e] -> [e]
  - [e || false] -> [e]

  Algebraic transformation strategy:
  When basic rules don't apply, attempts to leverage [simplify_and] by:
  1. Using the equivalence: [e1 || e2 ≡ !(!(e1) && !(e2))]
  2. Applying [push_negation] to get [!(e1)] and [!(e2)]
  3. Using [simplify_and] on these negated terms
  4. If successful, applying [push_negation] again to get the final result

  This transformation allows reuse of [simplify_and]'s more extensive optimizations
  in the context of OR expressions.
*)
and simplify_or_ ~n (e1 : t) (e2 : t) : t option =
  let res =
    match (e1.expression_desc, e2.expression_desc) with
    | Bool true, _ -> Some true_
    | _, Bool true -> Some true_
    | Bool false, _ -> Some e2
    | _, Bool false -> Some e1
    | _ -> (
      match (push_negation e1, push_negation e2) with
      | Some e1_, Some e2_ -> (
        match simplify_and_ ~n:(n + 1) e1_ e2_ with
        | Some e -> push_negation e
        | None -> None)
      | _ -> None)
  in
  res

and simplify_or_force ~n (e1 : t) (e2 : t) : t option =
  match simplify_or_ ~n e1 e2 with
  | None ->
    Some {expression_desc = Bin (Or, e1, e2); comment = None; source_loc = None}
  | x -> x

let simplify_and (e1 : t) (e2 : t) : t option =
  if no_side_effect e1 && no_side_effect e2 then simplify_and_ ~n:0 e1 e2
  else None

let simplify_or (e1 : t) (e2 : t) : t option =
  if no_side_effect e1 && no_side_effect e2 then simplify_or_ ~n:0 e1 e2
  else None

let and_ (e1 : t) (e2 : t) : t =
  match (e1.expression_desc, e2.expression_desc) with
  | Var i, Var j when Js_op_util.same_vident i j -> e1
  | Var i, Bin (And, {expression_desc = Var j; _}, _)
    when Js_op_util.same_vident i j ->
    e2
  | Var i, Bin (And, l, ({expression_desc = Var j; _} as r))
    when Js_op_util.same_vident i j ->
    {e2 with expression_desc = Bin (And, r, l)}
  | ( Bin (NotEqEq, {expression_desc = Var i}, {expression_desc = Undefined _}),
      Bin
        (EqEqEq, {expression_desc = Var j}, {expression_desc = Str _ | Number _})
    )
    when Js_op_util.same_vident i j ->
    e2
  | _, _ -> (
    match simplify_and e1 e2 with
    | Some e -> e
    | None ->
      {expression_desc = Bin (And, e1, e2); comment = None; source_loc = None})

let or_ (e1 : t) (e2 : t) =
  match (e1.expression_desc, e2.expression_desc) with
  | Var i, Var j when Js_op_util.same_vident i j -> e1
  | Var i, Bin (Or, {expression_desc = Var j; _}, _)
    when Js_op_util.same_vident i j ->
    e2
  | Var i, Bin (Or, l, ({expression_desc = Var j; _} as r))
    when Js_op_util.same_vident i j ->
    {e2 with expression_desc = Bin (Or, r, l)}
  | _, _ -> (
    match simplify_or e1 e2 with
    | Some e -> e
    | None ->
      {expression_desc = Bin (Or, e1, e2); comment = None; source_loc = None})

let in_ (prop : t) (obj : t) : t =
  {expression_desc = In (prop, obj); comment = None; source_loc = None}

let not (e : t) : t =
  match e.expression_desc with
  | Number (Int {i; _}) -> bool (i = 0l)
  | Js_not e -> e
  | Bool b -> if b then false_ else true_
  | Bin (EqEqEq, e0, e1) -> {e with expression_desc = Bin (NotEqEq, e0, e1)}
  | Bin (NotEqEq, e0, e1) -> {e with expression_desc = Bin (EqEqEq, e0, e1)}
  | Bin (Lt, a, b) -> {e with expression_desc = Bin (Ge, a, b)}
  | Bin (Ge, a, b) -> {e with expression_desc = Bin (Lt, a, b)}
  | Bin (Le, a, b) -> {e with expression_desc = Bin (Gt, a, b)}
  | Bin (Gt, a, b) -> {e with expression_desc = Bin (Le, a, b)}
  | _ -> (
    match push_negation e with
    | Some e_ -> e_
    | None -> {expression_desc = Js_not e; comment = None; source_loc = None})

let not_empty_branch (x : t) =
  match x.expression_desc with
  | Number (Int {i = 0l}) | Undefined _ -> false
  | _ -> true

let rec econd ?comment ?source_loc (pred : t) (ifso : t) (ifnot : t) : t =
  let default () =
    if Js_analyzer.eq_expression ifso ifnot then
      if no_side_effect pred then ifso else seq ?comment pred ifso
    else {expression_desc = Cond (pred, ifso, ifnot); comment; source_loc}
  in
  match (pred.expression_desc, ifso.expression_desc, ifnot.expression_desc) with
  | Bool false, _, _ -> ifnot
  | Number (Int {i = 0l; _}), _, _ -> ifnot
  | (Number _ | Array _ | Caml_block _), _, _ when no_side_effect pred ->
    ifso (* a block can not be false in OCAML, CF - relies on flow inference*)
  | Bool true, _, _ -> ifso
  | _, Bool true, Bool false -> pred
  | _, Cond (pred1, ifso1, ifnot1), _
    when Js_analyzer.eq_expression ifnot1 ifnot ->
    (* {[
         if b then (if p1 then branch_code0 else branch_code1)
         else branch_code1
       ]}
       is equivalent to
       {[
         if b && p1 then branch_code0 else branch_code1
       ]}
    *)
    econd ?source_loc (and_ pred pred1) ifso1 ifnot
  | _, Cond (pred1, ifso1, ifnot1), _ when Js_analyzer.eq_expression ifso1 ifnot
    ->
    econd ?source_loc (and_ pred (not pred1)) ifnot1 ifnot
  | _, _, Cond (pred1, ifso1, ifnot1) when Js_analyzer.eq_expression ifso ifso1
    ->
    econd ?source_loc (or_ pred pred1) ifso ifnot1
  | _, _, Cond (pred1, ifso1, ifnot1) when Js_analyzer.eq_expression ifso ifnot1
    ->
    econd ?source_loc (or_ pred (not pred1)) ifso ifso1
  | Js_not e, _, _ when not_empty_branch ifnot ->
    econd ?comment ?source_loc e ifnot ifso
  | ( _,
      Seq (a, {expression_desc = Undefined _}),
      Seq (b, {expression_desc = Undefined _}) ) ->
    seq
      (econd ?comment ?source_loc pred
         (preserve_source_loc ifso a)
         (preserve_source_loc ifnot b))
      undefined
  | _, _, Bool false -> (
    match simplify_and pred ifso with
    | Some e -> e
    | None -> default ())
  | _, Bool false, _ -> (
    match simplify_and (not pred) ifnot with
    | Some e -> e
    | None -> default ())
  | _ -> default ()

let rec float_equal ?comment (e0 : t) (e1 : t) : t =
  match (e0.expression_desc, e1.expression_desc) with
  | Number (Int {i = i0; _}), Number (Int {i = i1}) -> bool (i0 = i1)
  | Undefined _, Undefined _ -> true_
  | ( ( Bin
          ( Bor,
            {expression_desc = Number (Int {i = 0l; _})},
            ({expression_desc = Caml_block_tag _; _} as a) )
      | Bin
          ( Bor,
            ({expression_desc = Caml_block_tag _; _} as a),
            {expression_desc = Number (Int {i = 0l; _})} ) ),
      Number _ ) ->
    (* for sure [i <> 0 ]*)
    (* since a is integer, if we guarantee there is no overflow
       of a
       then [a | 0] is a nop unless a is undefined
       (which is applicable when applied to tag),
       obviously tag can not be overflowed.
       if a is undefined, then [ a|0===0 ] is true
       while [a === 0 ] is not true
       [a|0 === non_zero] is false and [a===non_zero] is false
       so we can not eliminate when the tag is zero
    *)
    float_equal ?comment a e1
  | Number (Float {f = f0; _}), Number (Float {f = f1}) when f0 = f1 -> true_
  | _ -> {expression_desc = Bin (EqEqEq, e0, e1); comment; source_loc = None}

let int_equal e0 e1 = float_equal e0 e1

(* The JS value a declared tag stands for. *)
let literal_tag = function
  | Variant_runtime.String s -> str s
  | Int i -> small_int i
  | Float f -> float f
  | BigInt i ->
    let sign, i = Bigint_utils.parse_bigint i in
    bigint sign i
  | Bool b -> bool b
  | Null -> nil
  | Undefined -> undefined

(* The [typeof] string an untagged payload answers to, as a [switch] key.
   Instances are told apart by [instanceof] or [Array.isArray], an unknown
   payload is not checked *)
let block_type_name block_type =
  match Variant_runtime.typeof_name block_type with
  | Some name -> str name
  | None -> assert false

let tag_type = function
  | Variant_runtime.Literal d -> literal_tag d
  | Payload_shape b -> block_type_name b

(* Whether a value of a tagged variant is a constant rather than a block,
   given the literals of its constants *)
let is_int_tag ~(literal_tags : Variant_runtime.literal_tag list) e =
  let has_null = List.mem Variant_runtime.Null literal_tags in
  let has_undefined = List.mem Variant_runtime.Undefined literal_tags in
  let has_other =
    List.exists
      (function
        | Variant_runtime.Null | Undefined -> false
        | String _ | Int _ | Float _ | BigInt _ | Bool _ -> true)
      literal_tags
  in
  let is_null = bin EqEqEq e nil in
  let is_undefined = bin EqEqEq e undefined in
  let not_an_object = bin NotEqEq (typeof e) (str "object") in
  match (has_null, has_undefined, has_other) with
  | true, false, false -> is_null
  | true, true, false -> bin Or is_null is_undefined
  | false, true, false -> is_undefined
  | true, _, true -> bin Or is_null not_an_object
  | false, _, _ -> not_an_object

let tag ?(name = Js_dump_lit.tag) e : t =
  {
    expression_desc = Caml_block_tag (e, name);
    comment = None;
    source_loc = None;
  }

(* according to the compiler, [Btype.hash_variant],
   it's reduced to 31 bits for hash
*)

(* TODO: handle arbitrary length of args ..
   we can reduce part of the overhead by using
   `__js` -- a easy ppx {{ x ##.hh }}
   the downside is that no way to swap ocaml/js implementation
   for object part, also need encode arity..
   how about x#|getElementById|2|
*)

(* Note that [lsr] or [bor] are js semantics *)
let rec int32_bor (e1 : J.expression) (e2 : J.expression) : J.expression =
  match (e1.expression_desc, e2.expression_desc) with
  | Number (Int {i = i1}), Number (Int {i = i2}) -> int (Int32.logor i1 i2)
  | _, Bin (Lsr, e2, {expression_desc = Number (Int {i = 0l}); _}) ->
    int32_bor e1 e2
  | Bin (Lsr, e1, {expression_desc = Number (Int {i = 0l}); _}), _ ->
    int32_bor e1 e2
  | Bin (Lsr, _, {expression_desc = Number (Int {i}); _}), Number (Int {i = 0l})
    when Int32.logand i 31l <> 0l ->
    (* a >>> 3 | 0 -> a >>> 3. JS uses only the low 5 bits of the count, so
       a >>> 32 is a >>> 0, which is unsigned and still needs the | 0 *)
    e1
  | ( Bin (Bor, e1, {expression_desc = Number (Int {i = 0l}); _}),
      Number (Int {i = 0l}) ) ->
    int32_bor e1 e2
  | _ ->
    {comment = None; source_loc = None; expression_desc = Bin (Bor, e1, e2)}

let to_int32 (e : J.expression) : J.expression = int32_bor e zero_int_literal
(* TODO: if we already know the input is int32, [x|0] can be reduced into [x] *)

let string_comp (cmp : Lambda.comparison) (e0 : t) (e1 : t) =
  match (string_literal_semantic e0, string_literal_semantic e1) with
  | Some a0, Some a1 -> (
    let equal = String.equal a0 a1 in
    match cmp with
    | Ceq -> bool equal
    | Cneq -> bool (Stdlib.not equal)
    | _ -> bin (Lam_compile_util.jsop_of_comp cmp) e0 e1)
  | _ -> bin (Lam_compile_util.jsop_of_comp cmp) e0 e1

let string_equal (e0 : t) (e1 : t) : t = string_comp Ceq e0 e1

let is_type_object (e : t) : t = string_equal (typeof e) (str "object")

let obj_length e : t =
  to_int32 {expression_desc = Length e; comment = None; source_loc = None}

let compare_int_aux (cmp : Lambda.comparison) (l : int) r =
  match cmp with
  | Ceq -> l = r
  | Cneq -> l <> r
  | Clt -> l < r
  | Cgt -> l > r
  | Cle -> l <= r
  | Cge -> l >= r

(* [compare] of these runtime modules agrees with the JS operators on
   well-typed values, so [compare a b <op> 0] is [a <op> b]. Not so for
   [Primitive_float] (NaN) nor [Primitive_object] (structural). Constant
   variants use the int [compare] too, and fold wrongly where a value is
   neither [<] nor [===] the other, for which the runtime [compare] returns 1:
   an [@as(undefined)] constructor, a NaN typed as an int, or [@as] tags of
   different JS types, such as a string against a number or [null] against
   [0]. [null] against other numbers is safe, as JS orders it as [0]. *)
let compare_agrees_with_js_operators (module_ident : Ident.t) =
  List.mem (Ident.name module_ident)
    Primitive_modules.[int; bool; string; bigint]

(* [a <cmp> b] is [b <swap_comparison cmp> a] *)
let swap_comparison (cmp : Lambda.comparison) : Lambda.comparison =
  match cmp with
  | Ceq -> Ceq
  | Cneq -> Cneq
  | Clt -> Cgt
  | Cgt -> Clt
  | Cle -> Cge
  | Cge -> Cle

let rec int_comp (cmp : Lambda.comparison) (e0 : t) (e1 : t) =
  match (cmp, e0.expression_desc, e1.expression_desc) with
  | _, Number (Int {i = l}), Number (Int {i = r}) ->
    bool (compare_int_aux cmp (Int32.to_int l) (Int32.to_int r))
  | ( _,
      Call
        ( {
            expression_desc =
              Var (Qualified ({kind = Runtime; id}, Some "compare"));
          },
          [l; r],
          _ ),
      Number (Int {i = 0l}) )
    when compare_agrees_with_js_operators id ->
    int_comp cmp l r (* = 0 > 0 < 0 *)
  | ( _,
      Number (Int {i = 0l}),
      Call
        ( {
            expression_desc =
              Var (Qualified ({kind = Runtime; id}, Some "compare"));
          },
          [l; r],
          _ ) )
    when compare_agrees_with_js_operators id ->
    (* [0 > compare l r] is [compare l r < 0] *)
    int_comp (swap_comparison cmp) l r
  | (Ceq, Optional_block _, Undefined _ | Ceq, Undefined _, Optional_block _)
    when no_side_effect e0 && no_side_effect e1 ->
    false_
  | Ceq, _, _ -> int_equal e0 e1
  | Cneq, Optional_block _, Undefined _
  | Cneq, Undefined _, Optional_block _
  | Cneq, Caml_block _, Number _
  | Cneq, Number _, Caml_block _
    when no_side_effect e0 && no_side_effect e1 ->
    true_
  | _ -> bin (Lam_compile_util.jsop_of_comp cmp) e0 e1

let bool_comp (cmp : Lambda.comparison) (e0 : t) (e1 : t) =
  match (e0, e1) with
  | {expression_desc = Bool l}, {expression_desc = Bool r} ->
    bool
      (match cmp with
      | Ceq -> l = r
      | Cneq -> l <> r
      | Clt -> l < r
      | Cgt -> l > r
      | Cle -> l <= r
      | Cge -> l >= r)
  | {expression_desc = Bool true}, rest | rest, {expression_desc = Bool false}
    -> (
    match cmp with
    | Clt -> seq rest false_
    | Cge -> seq rest true_
    | Cle | Cgt | Ceq | Cneq -> bin (Lam_compile_util.jsop_of_comp cmp) e0 e1)
  | rest, {expression_desc = Bool true} | {expression_desc = Bool false}, rest
    -> (
    match cmp with
    | Cle -> seq rest true_
    | Cgt -> seq rest false_
    | Clt | Cge | Ceq | Cneq -> bin (Lam_compile_util.jsop_of_comp cmp) e0 e1)
  | _, _ -> bin (Lam_compile_util.jsop_of_comp cmp) e0 e1

let float_comp (cmp : Lambda.comparison) (e0 : t) (e1 : t) =
  match cmp with
  | Ceq | Cneq -> int_comp cmp e0 e1
  | Clt | Cgt | Cle | Cge -> bin (Lam_compile_util.jsop_of_float_comp cmp) e0 e1

(* The operands may be of any type, so they may be NaN *)
let js_comp cmp e0 e1 = bin (Lam_compile_util.jsop_of_float_comp cmp) e0 e1

let rec int32_lsr ?comment (e1 : J.expression) (e2 : J.expression) :
    J.expression =
  (* JS shifts use only the low 5 bits of the count *)
  let aux i1 i = int (Int32.shift_right_logical i1 (i land 31)) in
  match (e1.expression_desc, e2.expression_desc) with
  | Number (Int {i = i1}), Number (Int {i = i2}) -> aux i1 (Int32.to_int i2)
  | Bin (Lsr, _, _), Number (Int {i = 0l}) ->
    e1 (* TODO: more opportunities here *)
  | ( Bin (Bor, e1, {expression_desc = Number (Int {i = 0l; _}); _}),
      Number (Int {i = 0l}) ) ->
    int32_lsr ?comment e1 e2
  | _, _ -> {comment; source_loc = None; expression_desc = Bin (Lsr, e1, e2)}

(* [op i j] of two int literals, or [None] when [e1] and [e2] aren't int
   literals or the exact result does not fit in an int32. A float operation
   must not wrap, so it only folds when the exact result is representable as
   an int literal. *)
let exact_int32 (op : int64 -> int64 -> int64) (e1 : t) (e2 : t) : int32 option
    =
  match (e1.expression_desc, e2.expression_desc) with
  | Number (Int {i}), Number (Int {i = j}) ->
    let exact = op (Int64.of_int32 i) (Int64.of_int32 j) in
    let wrapped = Int64.to_int32 exact in
    if Int64.equal (Int64.of_int32 wrapped) exact then Some wrapped else None
  | _ -> None

(* TODO:
   we can apply a more general optimization here,
   do some algebraic rewerite rules to rewrite [triple_equal]
*)
let rec float_add (e1 : t) (e2 : t) =
  match exact_int32 Int64.add e1 e2 with
  | Some r -> int r
  | None -> (
    match e2.expression_desc with
    | Number (Int {i = j; c}) when j < 0l && j <> Int32.min_int ->
      float_minus e1
        {e2 with expression_desc = Number (Int {i = Int32.neg j; c})}
    | _ ->
      {comment = None; source_loc = None; expression_desc = Bin (Plus, e1, e2)})

(* associative is error prone due to overflow *)
and float_minus (e1 : t) (e2 : t) : t =
  match exact_int32 Int64.sub e1 e2 with
  | Some r -> int r
  | None ->
    {comment = None; source_loc = None; expression_desc = Bin (Minus, e1, e2)}

(* Int addition wraps, so literals always fold here, and adding [min_int] is
   the same as subtracting it. *)
let int32_add (e1 : t) (e2 : t) =
  match (e1.expression_desc, e2.expression_desc) with
  | Number (Int {i}), Number (Int {i = j}) -> int (Int32.add i j)
  | _, Number (Int {i}) when i = Int32.min_int -> to_int32 (float_minus e1 e2)
  | _ -> to_int32 (float_add e1 e2)

let int32_minus (e1 : t) (e2 : t) : J.expression =
  match (e1.expression_desc, e2.expression_desc) with
  | Number (Int {i}), Number (Int {i = j}) -> int (Int32.sub i j)
  | _ -> to_int32 (float_minus e1 e2)

(* Not [0. - e], which is [0] and not [-0] when [e] is [0] *)
let float_neg e = float_minus negative_zero_float_lit e

let float_div e1 e2 = bin Div e1 e2
let float_pow e1 e2 = bin Pow e1 e2

let int32_asr e1 e2 : J.expression =
  {comment = None; source_loc = None; expression_desc = Bin (Asr, e1, e2)}

(** Division by zero is undefined behavior*)
let int32_div ~checked (e1 : t) (e2 : t) : t =
  match (e1.expression_desc, e2.expression_desc) with
  | Length _, Number (Int {i = 2l}) -> int32_asr e1 one_int_literal
  | e1_desc, Number (Int {i = i1}) when i1 <> 0l -> (
    match e1_desc with
    | Number (Int {i = i0}) -> int (Int32.div i0 i1)
    | _ -> to_int32 (float_div e1 e2))
  | _, _ ->
    if checked then runtime_call Primitive_modules.int "div" [e1; e2]
    else to_int32 (float_div e1 e2)

let int32_mod ~checked e1 (e2 : t) : J.expression =
  match e2.expression_desc with
  | Number (Int {i}) when i <> 0l ->
    {comment = None; source_loc = None; expression_desc = Bin (Mod, e1, e2)}
  | _ ->
    if checked then runtime_call Primitive_modules.int "mod_" [e1; e2]
    else
      {comment = None; source_loc = None; expression_desc = Bin (Mod, e1, e2)}

let float_mul e1 e2 = bin Mul e1 e2

let int32_lsl (e1 : J.expression) (e2 : J.expression) : J.expression =
  match (e1, e2) with
  | ( {expression_desc = Number (Int {i = i0})},
      {expression_desc = Number (Int {i = i1})} ) ->
    (* JS shifts use only the low 5 bits of the count *)
    int (Int32.shift_left i0 (Int32.to_int i1 land 31))
  | _ ->
    {comment = None; source_loc = None; expression_desc = Bin (Lsl, e1, e2)}

let is_pos_pow n =
  let exception E in
  let rec aux c (n : Int32.t) =
    if n <= 0l then -2
    else if n = 1l then c
    else if Int32.logand n 1l = 0l then aux (c + 1) (Int32.shift_right n 1)
    else raise_notrace E
  in
  try aux 0 n with E -> -1

let int32_mul (e1 : J.expression) (e2 : J.expression) : J.expression =
  match (e1, e2) with
  | {expression_desc = Number (Int {i = 0l}); _}, x when no_side_effect x ->
    zero_int_literal
  | x, {expression_desc = Number (Int {i = 0l}); _} when no_side_effect x ->
    zero_int_literal
  | ( {expression_desc = Number (Int {i = i0}); _},
      {expression_desc = Number (Int {i = i1}); _} ) ->
    int (Int32.mul i0 i1)
  | e, {expression_desc = Number (Int {i = i0}); _}
  | {expression_desc = Number (Int {i = i0}); _}, e ->
    let i = is_pos_pow i0 in
    if i >= 0 then int32_lsl e (small_int i) else to_int32 (float_mul e1 e2)
  | _ -> to_int32 (float_mul e1 e2)

let int_bnot (e : t) : J.expression =
  match e.expression_desc with
  | Number (Int {i}) -> int (Int32.lognot i)
  | _ -> {comment = None; source_loc = None; expression_desc = Js_bnot e}

let int32_pow (e1 : t) (e2 : t) : J.expression =
  match (e1.expression_desc, e2.expression_desc) with
  | Number (Int {i = i1}), Number (Int {i = i2}) ->
    int (Ext_int.int32_pow i1 i2)
  | _ -> to_int32 (float_pow e1 e2)

let rec int32_bxor (e1 : t) (e2 : t) : J.expression =
  match (e1.expression_desc, e2.expression_desc) with
  | Number (Int {i = i1}), Number (Int {i = i2}) -> int (Int32.logxor i1 i2)
  | _, Bin (Lsr, e2, {expression_desc = Number (Int {i = 0l}); _}) ->
    int32_bxor e1 e2
  | Bin (Lsr, e1, {expression_desc = Number (Int {i = 0l}); _}), _ ->
    int32_bxor e1 e2
  | _ ->
    {comment = None; source_loc = None; expression_desc = Bin (Bxor, e1, e2)}

let rec int32_band (e1 : J.expression) (e2 : J.expression) : J.expression =
  match e1.expression_desc with
  | Bin (Bor, a, {expression_desc = Number (Int {i = 0l})}) ->
    (* Note that in JS
       {[ -1 >>> 0 & 0xffffffff = -1]} is the same as
       {[ (-1 >>> 0 | 0 ) & 0xffffff ]}
    *)
    int32_band a e2
  | _ ->
    {comment = None; source_loc = None; expression_desc = Bin (Band, e1, e2)}

let bigint_op op (e1 : t) (e2 : t) = bin op e1 e2

let bigint_comp (cmp : Lambda.comparison) (e0 : t) (e1 : t) =
  let normalize s =
    let len = String.length s in
    let buf = Buffer.create len in
    let trim = ref false in
    s
    |> String.iteri (fun i c ->
        match (c, i, !trim) with
        | '0', 0, _ -> trim := true
        | '0', _, true -> ()
        | '_', _, _ -> ()
        | _ ->
          trim := false;
          Buffer.add_char buf c);
    buf |> Buffer.to_bytes |> Bytes.to_string
  in
  match (cmp, e0.expression_desc, e1.expression_desc) with
  | ( Ceq,
      Number (BigInt {positive = p1; value = v1}),
      Number (BigInt {positive = p2; value = v2}) ) ->
    bool (p1 = p2 && String.equal (normalize v1) (normalize v2))
  | ( Cneq,
      Number (BigInt {positive = p1; value = v1}),
      Number (BigInt {positive = p2; value = v2}) ) ->
    not (bool (p1 = p2 && String.equal (normalize v1) (normalize v2)))
  | _ -> bin (Lam_compile_util.jsop_of_comp cmp) e0 e1

let bigint_div ~checked (e0 : t) (e1 : t) =
  if checked then runtime_call Primitive_modules.bigint "div" [e0; e1]
  else bigint_op Div e0 e1

let bigint_mod ~checked (e0 : t) (e1 : t) =
  if checked then runtime_call Primitive_modules.bigint "mod_" [e0; e1]
  else bigint_op Mod e0 e1

let is_null (x : t) = triple_equal x nil

let is_null_undefined_constant (x : t) =
  match x.expression_desc with
  | Null | Undefined _ -> true
  | _ -> false

let is_null_undefined (x : t) : t =
  match x.expression_desc with
  | Null | Undefined _ -> true_
  (* Folding to [false] drops [x], so a literal whose elements run code is kept *)
  | (Number _ | Array _ | Caml_block _) when no_side_effect x -> false_
  | _ ->
    {
      comment = None;
      source_loc = None;
      expression_desc = Is_null_or_undefined x;
    }

let eq_null_undefined_boolean (a : t) (b : t) =
  (* [a == b] when either a or b is null or undefined *)
  match (a.expression_desc, b.expression_desc) with
  | ( (Null | Undefined _),
      (Bool _ | Number _ | Typeof _ | Fun _ | Array _ | Caml_block _) )
    when no_side_effect b ->
    false_
  | ( (Bool _ | Number _ | Typeof _ | Fun _ | Array _ | Caml_block _),
      (Null | Undefined _) )
    when no_side_effect a ->
    false_
  | Null, Undefined _ | Undefined _, Null -> false_
  | Null, Null | Undefined _, Undefined _ -> true_
  | _ ->
    {expression_desc = Bin (EqEqEq, a, b); comment = None; source_loc = None}

let neq_null_undefined_boolean (a : t) (b : t) =
  (* [a != b] when either a or b is null or undefined *)
  match (a.expression_desc, b.expression_desc) with
  | ( (Null | Undefined _),
      (Bool _ | Number _ | Typeof _ | Fun _ | Array _ | Caml_block _) )
    when no_side_effect b ->
    true_
  | ( (Bool _ | Number _ | Typeof _ | Fun _ | Array _ | Caml_block _),
      (Null | Undefined _) )
    when no_side_effect a ->
    true_
  | Null, Null | Undefined _, Undefined _ -> false_
  | Null, Undefined _ | Undefined _, Null -> true_
  | _ ->
    {expression_desc = Bin (NotEqEq, a, b); comment = None; source_loc = None}

let make_exception (s : string) =
  pure_runtime_call Primitive_modules.exceptions Literals.create [str s]

let rec variadic_args (args : t list) =
  match args with
  | [] -> []
  | [last] -> [{last with expression_desc = Spread last}]
  | arg :: args -> arg :: variadic_args args
