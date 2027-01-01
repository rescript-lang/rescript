(* Copyright (C) 2015-2016 Bloomberg Finance L.P.
 * Copyright (C) 2016 - Hongbo Zhang, Authors of ReScript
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

type idents_stats = {
  mutable used_idents: Set_ident.t;
  mutable defined_idents: Set_ident.t;
}

let add_defined_idents (x : idents_stats) ident =
  x.defined_idents <- Set_ident.add ident x.defined_idents

let add_record_rest_field_idents stats fields =
  List.iter
    (fun (field : J.record_rest_field) ->
      match field.record_rest_ident with
      | None -> ()
      | Some ident -> add_defined_idents stats ident)
    fields

(* Assume that functions already calculated closure correctly
   Maybe in the future, we should add a dirty flag, to mark the calcuated
   closure is correct or not

   Note such shaking is done in the toplevel, so that it requires us to
   flatten the statement first
*)
let super = Js_record_iter.super

let free_variables (stats : idents_stats) =
  {
    super with
    variable_declaration =
      (fun self st ->
        add_defined_idents stats st.ident;
        match st.value with
        | Some {expression_desc = Record_rest (fields, source)} ->
          add_record_rest_field_idents stats fields;
          self.expression self source
        | None -> ()
        | Some v -> self.expression self v);
    ident =
      (fun _ id ->
        if not (Set_ident.mem id stats.defined_idents) then
          stats.used_idents <- Set_ident.add id stats.used_idents);
    expression =
      (fun self exp ->
        match exp.expression_desc with
        | Fun {env}
        (* a optimization to avoid walking into function again
            if it's already comuted
        *)
          ->
          stats.used_idents <-
            Set_ident.union (Js_fun_env.get_unbounded env) stats.used_idents
        | _ -> super.expression self exp);
  }

(* Each call gets its own accumulator: compiler requests run concurrently on
   several domains, and a shared one would mix their identifiers. *)
let free_variables_with walk =
  let stats =
    {used_idents = Set_ident.empty; defined_idents = Set_ident.empty}
  in
  walk (free_variables stats);
  Set_ident.diff stats.used_idents stats.defined_idents

let free_variables_of_statement st =
  free_variables_with (fun obj -> obj.statement obj st)

let free_variables_of_expression st =
  free_variables_with (fun obj -> obj.expression obj st)

let is_array_function (e : J.expression) =
  match e.expression_desc with
  | Static_index
      ({expression_desc = Var (Id ({name = "Array"} as ident))}, "isArray", None)
    ->
    Ext_ident.is_js ident
  | _ -> false

let var_may_change ~assignable (id : Ident.t) =
  Ext_ident.is_js id || Set_ident.mem id assignable

let rec no_side_effect_expression_desc (x : J.expression_desc) =
  match x with
  | Undefined _ | Null | Bool _ | Var _ -> true
  | Fun _ -> true
  | Number _ -> true (* Can be refined later *)
  | Json_literal _ -> true
  | Static_index (obj, (_name : string), (_pos : int32 option)) ->
    no_side_effect obj
  | Array_index (a, b) -> no_side_effect a && no_side_effect b
  | Is_null_or_undefined b -> no_side_effect b
  | Str _ | Template_literal _ -> true
  | Interpolated_template {values} -> List.for_all no_side_effect values
  | Array xs | Caml_block (xs, _, _) ->
    (* create [immutable] block,
        does not really mean that this opreation itself is [pure].

        the block is mutable does not mean this operation is non-pure
    *)
    List.for_all no_side_effect xs
  | Optional_block (x, _) -> no_side_effect x
  | Object entries ->
    List.for_all
      (function
        | J.Object_property (_, e) | Record_spread e -> no_side_effect e
        (* A spread reads the source's properties, which may run getters or
         proxy traps *)
        | Object_spread _ -> false)
      entries
  | String_append (a, b) | Seq (a, b) -> no_side_effect a && no_side_effect b
  | Length e | Caml_block_tag (e, _) | Typeof e -> no_side_effect e
  | Bin (Eq, _, _) -> false
  | Bin (((Pow | Div | Mod) as op), a, b) ->
    (* On BigInt operands these throw: [**] on a negative exponent, [/] and
       [%] on a zero divisor. The operand types are not known here, so only a
       literal right operand that cannot throw is taken as pure. *)
    let safe_literal =
      match b.expression_desc with
      | Number (BigInt {positive; value}) ->
        if op = Pow then positive else value <> "0"
      | Number (Int {i}) -> op = Pow || i <> 0l
      | Number (Float _) -> true
      | _ -> false
    in
    safe_literal && no_side_effect a
  | Bin (_, a, b) -> no_side_effect a && no_side_effect b
  | Js_not e | Js_bnot e -> no_side_effect e
  | In (prop, obj) -> no_side_effect prop && no_side_effect obj
  | Cond (a, b, c) -> no_side_effect a && no_side_effect b && no_side_effect c
  | Call (fn, [e], _) when is_array_function fn -> no_side_effect e
  (* A tagged template calls its tag function, which may have effects *)
  | Call _ | Tagged_template _ | Jsx _ | New _
  | Raw_js_code _ (* actually true? *) ->
    false
  | Await _ -> false
  | Spread _ -> false
  | Record_rest _ -> false

and no_side_effect (x : J.expression) =
  no_side_effect_expression_desc x.expression_desc

let no_side_effect_expression (x : J.expression) = no_side_effect x

let super = Js_record_iter.super

let no_side_effect_obj =
  {
    super with
    statement =
      (fun self s ->
        match s.statement_desc with
        | Throw _ | Debugger | Break _ | Variable _ | Continue _ ->
          raise_notrace Not_found
        | Exp e -> self.expression self e
        | ForOf _ | ForAwaitOf _ -> raise_notrace Not_found
        | Int_switch _ | String_switch _ | ForRange _ | If _ | While _ | Block _
        | Return _ | Try _ ->
          super.statement self s);
    expression =
      (fun _ s ->
        if not (no_side_effect_expression s) then raise_notrace Not_found);
  }

let no_side_effect_statement st =
  try
    no_side_effect_obj.statement no_side_effect_obj st;
    true
  with _ -> false

(* The value of a number literal as JavaScript sees it, so that [1] and
   [1.0] are the same number. [None] for a bigint, which is never [===] to
   a number. *)
let number_value (n : J.number) : float option =
  match n with
  | Int {i} -> Some (Int32.to_float i)
  | Float {f} -> float_of_string_opt f
  | BigInt _ -> None

let eq_literal (x : J.expression_desc) (y : J.expression_desc) : bool option =
  match (x, y) with
  | ( Number (BigInt {positive = p0; value = v0}),
      Number (BigInt {positive = p1; value = v1}) ) ->
    Some (p0 = p1 && v0 = v1)
  | Number (BigInt _), Number _ | Number _, Number (BigInt _) -> Some false
  | Number n0, Number n1 -> (
    match (number_value n0, number_value n1) with
    (* Float [=] is IEEE equality like [===]: NaN differs from itself, and
       [0.] equals [-0.] *)
    | Some f0, Some f1 -> Some (f0 = f1)
    | _ -> None)
  | Bool b0, Bool b1 -> Some (b0 = b1)
  | Str s0, Str s1 -> Some (s0 = s1)
  | Null, Null | Undefined _, Undefined _ -> Some true
  | ( (Bool _ | Number _ | Str _ | Null | Undefined _),
      (Bool _ | Number _ | Str _ | Null | Undefined _) ) ->
    Some false
  | _ -> None

(* TODO: generate [fold2]
   This make sense, for example:
   {[
     let string_of_formatting_gen : type a b c d e f .
       (a, b, c, d, e, f) formatting_gen -> string =
       fun formatting_gen -> match formatting_gen with
         | Open_tag (Format (_, str)) -> str
         | Open_box (Format (_, str)) -> str

   ]}
*)
(* Whether two calls of the same callee with the same arguments [args] print
   the same. A single unit argument is left out of a ReScript call and passed
   to a JavaScript function, so [cb()] and [cb(undefined)] differ when one
   call is of each kind. The argument need not be unit yet: in
   [x => c ? count(x) : countAlias(x)], the JS inliner puts [()] in place of
   [x] after the two calls are compared. So any two calls with a single
   argument must be of the same kind. *)
let same_unit_arg (args : J.expression list) (info0 : Js_call_info.t)
    (info1 : Js_call_info.t) =
  match args with
  | [_] ->
    Js_call_info.omits_unit_arg info0.call_info
    = Js_call_info.omits_unit_arg info1.call_info
  | _ -> true

let rec eq_expression ({expression_desc = x0} : J.expression)
    ({expression_desc = y0} : J.expression) =
  match x0 with
  | Null -> y0 = Null
  | Undefined x -> y0 = Undefined x
  | Number (Int {i}) -> (
    match y0 with
    | Number (Int {i = j}) -> i = j
    | _ -> false)
  | Number (BigInt {positive = p0; value = v0}) -> (
    match y0 with
    | Number (BigInt {positive = p1; value = v1}) -> p0 = p1 && v0 = v1
    | _ -> false)
  | Number (Float _) -> false
  (* begin match y0 with
     | Number (Float j) ->
      false (* conservative *)
     | _ -> false
     end *)
  | Array_index (a0, a1) -> (
    match y0 with
    | Array_index (b0, b1) -> eq_expression a0 b0 && eq_expression a1 b1
    | _ -> false)
  | Call (a0, args00, info0) -> (
    match y0 with
    | Call (b0, args10, info1) ->
      eq_expression a0 b0
      && eq_expression_list args00 args10
      && same_unit_arg args00 info0 info1
    | _ -> false)
  | Var x -> (
    match y0 with
    | Var y -> Js_op_util.same_vident x y
    | _ -> false)
  | Bin (op0, a0, b0) -> (
    match y0 with
    | Bin (op1, a1, b1) ->
      op0 = op1 && eq_expression a0 a1 && eq_expression b0 b1
    | _ -> false)
  | Str a0 -> (
    match y0 with
    | Str a1 -> a0 = a1
    | _ -> false)
  | Template_literal segment0 -> (
    match y0 with
    | Template_literal segment1 -> segment0 = segment1
    | _ -> false)
  | Static_index (e0, p0, off0) -> (
    match y0 with
    | Static_index (e1, p1, off1) ->
      p0 = p1 && eq_expression e0 e1 && off0 = off1 (* could be relaxed *)
    | _ -> false)
  | Seq (a0, b0) -> (
    match y0 with
    | Seq (a1, b1) -> eq_expression a0 a1 && eq_expression b0 b1
    | _ -> false)
  | Bool a0 -> (
    match y0 with
    | Bool b0 -> a0 = b0
    | _ -> false)
  | Optional_block (a0, b0) -> (
    match y0 with
    | Optional_block (a1, b1) -> b0 = b1 && eq_expression a0 a1
    | _ -> false)
  | Caml_block (ls0, flag0, info0) -> (
    match y0 with
    | Caml_block (ls1, flag1, info1) ->
      eq_expression_list ls0 ls1 && flag0 = flag1 && info0 = info1
    | _ -> false)
  | Length _ | Is_null_or_undefined _ | String_append _ | Typeof _ | Js_not _
  | Js_bnot _ | In _ | Cond _ | New _ | Fun _ | Json_literal _ | Raw_js_code _
  | Array _ | Caml_block_tag _ | Object _ | Tagged_template _ | Jsx _
  | Interpolated_template _ | Await _ | Record_rest _ ->
    false
  | Spread _ -> false

and eq_expression_list xs ys = Ext_list.for_all2_no_exn xs ys eq_expression

and eq_block (xs : J.block) (ys : J.block) =
  Ext_list.for_all2_no_exn xs ys eq_statement

and eq_statement ({statement_desc = x0} : J.statement)
    ({statement_desc = y0} : J.statement) =
  match x0 with
  | Exp a -> (
    match y0 with
    | Exp b -> eq_expression a b
    | _ -> false)
  | Return a -> (
    match y0 with
    | Return b -> eq_expression a b
    | _ -> false)
  | Debugger -> y0 = Debugger
  | Break label -> y0 = Break label
  | Block xs0 -> (
    match y0 with
    | Block ys0 -> eq_block xs0 ys0
    | _ -> false)
  | Variable _ | If _ | While _ | ForRange _ | ForOf _ | ForAwaitOf _
  | Continue _ | Int_switch _ | String_switch _ | Throw _ | Try _ ->
    false

let rev_flatten_seq (x : J.expression) =
  let rec aux acc (x : J.expression) : J.block =
    match x.expression_desc with
    | Seq (a, b) ->
      let a =
        match (x.source_loc, a.source_loc) with
        | Some _, None -> {a with source_loc = x.source_loc}
        | _ -> a
      in
      aux (aux acc a) b
    | _ -> {statement_desc = Exp x; comment = None; source_loc = None} :: acc
  in
  aux [] x

(* TODO: optimization,
    counter the number to know if needed do a loop gain instead of doing a diff
*)

let rev_toplevel_flatten block =
  let rec aux acc (xs : J.block) : J.block =
    match xs with
    | [] -> acc
    | {
        statement_desc =
          Variable
            ( {ident_info = {used_stats = Dead_pure}; _}
            | {ident_info = {used_stats = Dead_non_pure}; value = None} );
      }
      :: xs ->
      aux acc xs
    | {statement_desc = Block b; _} :: xs -> aux (aux acc b) xs
    | x :: xs -> aux (x :: acc) xs
  in
  aux [] block

(* let rec is_constant (x : J.expression)  =
   match x.expression_desc with
   | Array_index (a,b) -> is_constant a && is_constant b
   | Str (b,_) -> b
   | Number _ -> true (* Can be refined later *)
   | Array xs -> Ext_list.for_all xs is_constant
   | Caml_block(xs, Immutable, _)
    -> Ext_list.for_all xs is_constant && is_constant tag
   | Bin (_op, a, b) ->
    is_constant a && is_constant b
   | _ -> false *)

let rec is_okay_to_duplicate ?(property_reads = true) (e : J.expression) =
  match e.expression_desc with
  | Var _ | Bool _ | Str _ | Template_literal _ | Number _ -> true
  | Static_index (e, _s, off) ->
    (property_reads || off <> None) && is_okay_to_duplicate ~property_reads e
  | _ -> false
