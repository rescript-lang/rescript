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

module E = Js_exp_make

type t = J.statement

let return_stmt e : t =
  {statement_desc = Return e; comment = None; source_loc = None}

let empty_stmt : t =
  {statement_desc = Block []; comment = None; source_loc = None}

let throw_stmt v : t =
  {statement_desc = Throw v; comment = None; source_loc = None}

(* avoid nested block *)
let rec block (b : J.block) : t =
  match b with
  | [{statement_desc = Block bs}] -> block bs
  | [b] -> b
  | [] -> empty_stmt
  | _ -> {statement_desc = Block b; comment = None; source_loc = None}

(* It's a statement, we can discard some values *)
let rec exp ?comment (e : E.t) : t =
  match e.expression_desc with
  | Seq ({expression_desc = Number _ | Undefined _}, b)
  | Seq (b, {expression_desc = Number _ | Undefined _}) ->
    let b =
      match (e.source_loc, b.source_loc) with
      | Some _, None -> {b with source_loc = e.source_loc}
      | _ -> b
    in
    exp ?comment b
  | Number _ | Undefined _ -> block []
  (* TODO: we can do more *)
  | _ -> {statement_desc = Exp e; comment; source_loc = None}

let declare_variable ~kind (ident : Ident.t) : t =
  let property : J.property = kind in
  let ident_info : J.ident_info = {used_stats = NA} in
  {
    statement_desc = Variable {ident; value = None; property; ident_info};
    comment = None;
    source_loc = None;
  }

let define_variable ~kind (v : Ident.t) (exp : J.expression) : t =
  match exp.expression_desc with
  | Undefined _ when not (Js_ts_annot.enabled ()) -> declare_variable ~kind v
  | _ ->
    let property : J.property = kind in
    let ident_info : J.ident_info = {used_stats = NA} in
    {
      statement_desc =
        Variable {ident = v; value = Some exp; property; ident_info};
      comment = None;
      source_loc = None;
    }

(* The statements a switch on a constant runs. A case with an empty body
   that does not break shares the body of the case after it, as
   [Lam_compile] groups cases with the same action. Falling off the last case
   runs the default, which is printed after the cases. *)
let constant_switch_body ~(default : J.block option) ~matches
    (clauses : ('a * J.case_clause) list) : J.block =
  let rec from_clause = function
    | (_, {J.switch_body = []; should_break = false}) :: rest ->
      from_clause rest
    | (_, (x : J.case_clause)) :: _ -> x.switch_body
    | [] -> Option.value default ~default:[]
  in
  let rec find = function
    | (key, _) :: _ as clauses when matches key -> from_clause clauses
    | _ :: rest -> find rest
    | [] -> (
      match default with
      | Some x -> x
      | None -> assert false)
  in
  find clauses

let with_exp_source_loc source_loc (e : J.expression) =
  match (source_loc, e.source_loc) with
  | Some _, None -> {e with source_loc}
  | _ -> e

let int_switch ?source_loc ?(declaration : (J.property * Ident.t) option)
    ?(default : J.block option) (e : J.expression)
    (clauses : (int * J.case_clause) list) : t =
  match e.expression_desc with
  | Number (Int {i; _}) -> (
    let continuation =
      constant_switch_body ~default
        ~matches:(fun switch_case -> switch_case = Int32.to_int i)
        clauses
    in
    match (declaration, continuation) with
    | ( Some (kind, did),
        [
          {
            statement_desc =
              Exp
                {
                  expression_desc =
                    Bin (Eq, {expression_desc = Var (Id id); _}, e0);
                  _;
                };
            source_loc = stmt_loc;
            _;
          };
        ] )
      when Ident.same did id ->
      {
        (define_variable ~kind id (with_exp_source_loc stmt_loc e0)) with
        source_loc = stmt_loc;
      }
    | Some (kind, did), _ -> block (declare_variable ~kind did :: continuation)
    | None, _ -> block continuation)
  | _ -> (
    match declaration with
    | Some (kind, did) ->
      block
        [
          declare_variable ~kind did;
          {
            statement_desc = J.Int_switch (e, clauses, default);
            comment = None;
            source_loc;
          };
        ]
    | None ->
      {
        statement_desc = J.Int_switch (e, clauses, default);
        comment = None;
        source_loc;
      })

let string_switch ?source_loc ?(declaration : (J.property * Ident.t) option)
    ?(default : J.block option) (e : J.expression)
    (clauses : (Variant_runtime.tag_type * J.case_clause) list) : t =
  match e.expression_desc with
  | Str txt -> (
    let continuation =
      constant_switch_body ~default
        ~matches:(fun (switch_case : Variant_runtime.tag_type) ->
          match switch_case with
          | Literal (String s) -> s = txt
          | Literal _ | Payload_shape _ -> false)
        clauses
    in
    match (declaration, continuation) with
    | ( Some (kind, did),
        [
          {
            statement_desc =
              Exp
                {
                  expression_desc =
                    Bin (Eq, {expression_desc = Var (Id id); _}, e0);
                  _;
                };
            source_loc = stmt_loc;
            _;
          };
        ] )
      when Ident.same did id ->
      {
        (define_variable ~kind id (with_exp_source_loc stmt_loc e0)) with
        source_loc = stmt_loc;
      }
    | Some (kind, did), _ ->
      block @@ (declare_variable ~kind did :: continuation)
    | None, _ -> block continuation)
  | _ -> (
    match declaration with
    | Some (kind, did) ->
      block
        [
          declare_variable ~kind did;
          {
            statement_desc = String_switch (e, clauses, default);
            comment = None;
            source_loc;
          };
        ]
    | None ->
      {
        statement_desc = String_switch (e, clauses, default);
        comment = None;
        source_loc;
      })

let rec block_last_is_return_throw_or_continue (x : J.block) =
  match x with
  | [] -> false
  | [x] -> (
    match x.statement_desc with
    | Return _ | Throw _ | Continue _ | Break _ -> true
    | _ -> false)
  | _ :: rest -> block_last_is_return_throw_or_continue rest

(* TODO: it also make sense  to extract some common statements
    between those two branches, it does happen since in OCaml you
    have to write some duplicated code due to the types system restriction
    example:
   {[
     | Format_subst (pad_opt, fmtty, rest) ->
       buffer_add_char buf '%'; bprint_ignored_flag buf ign_flag;
       bprint_pad_opt buf pad_opt; buffer_add_char buf '(';
       bprint_fmtty buf fmtty; buffer_add_char buf '%'; buffer_add_char buf ')';
       fmtiter rest false;

       | Scan_char_set (width_opt, char_set, rest) ->
       buffer_add_char buf '%'; bprint_ignored_flag buf ign_flag;
       bprint_pad_opt buf width_opt; bprint_char_set buf char_set;
       fmtiter rest false;
   ]}

   To hit this branch, we also need [declaration] passed down
           TODO: check how we compile [Lifthenelse]
    The declaration argument is introduced to merge assignment in both branches

   Note we can transfer code as below:
   {[
     if (x){
         return /throw e;
       } else {
     blabla
   }
   ]}
   into
   {[
     if (x){
         return /throw e;
       }
         blabla
   ]}
   Not clear the benefit
*)
let if_ ?source_loc ?declaration ?else_ (e : J.expression) (then_ : J.block) : t
    =
  let declared = ref false in
  let rec aux (e : J.expression) (ifso : J.block) (ifnot : J.block) : t =
    (* An empty block, such as a dropped condition of a nested [if], leaves
       its branch empty *)
    let is_not_empty (s : t) =
      match s.statement_desc with
      | Block [] -> false
      | _ -> true
    in
    let ifso = List.filter is_not_empty ifso in
    let ifnot = List.filter is_not_empty ifnot in
    match (e.expression_desc, ifnot) with
    | Bool boolean, _ -> block (if boolean then ifso else ifnot)
    | Js_not pred_not, _ :: _ -> aux pred_not ifnot ifso
    | _ -> (
      match (ifso, ifnot) with
      | [], [] ->
        (* Both branches are empty: only a condition with side effects
           needs to be kept *)
        if Js_analyzer.no_side_effect_expression e then empty_stmt else exp e
      | [], _ -> aux (E.not e) ifnot [] (*Make sure no infinite loop*)
      | ( [{statement_desc = Return ret_ifso; source_loc = s1}],
          [{statement_desc = Return ret_ifnot; source_loc = s2}] ) ->
        let ret_ifso = with_exp_source_loc s1 ret_ifso in
        let ret_ifnot = with_exp_source_loc s2 ret_ifnot in
        let cond = E.econd ?source_loc e ret_ifso ret_ifnot in
        let stmt_loc =
          match cond.source_loc with
          | Some _ as loc -> loc
          | None -> source_loc
        in
        {statement_desc = Return cond; comment = None; source_loc = stmt_loc}
      | _, [{statement_desc = Return _}] ->
        block
          ({
             statement_desc = If (E.not e, ifnot, []);
             comment = None;
             source_loc;
           }
          :: ifso)
      | _, _ when block_last_is_return_throw_or_continue ifso ->
        block
          ({statement_desc = If (e, ifso, []); comment = None; source_loc}
          :: ifnot)
      | ( [
            {
              statement_desc =
                Exp
                  {
                    expression_desc =
                      Bin
                        ( Eq,
                          ({expression_desc = Var (Id var_ifso); _} as lhs_ifso),
                          rhs_ifso );
                    _;
                  };
              source_loc = s1;
              _;
            };
          ],
          [
            {
              statement_desc =
                Exp
                  {
                    expression_desc =
                      Bin
                        ( Eq,
                          {expression_desc = Var (Id var_ifnot); _},
                          lhs_ifnot );
                    _;
                  };
              source_loc = s2;
              _;
            };
          ] )
        when Ident.same var_ifso var_ifnot -> (
        let rhs_ifso = with_exp_source_loc s1 rhs_ifso in
        let lhs_ifnot = with_exp_source_loc s2 lhs_ifnot in
        let cond = E.econd ?source_loc e rhs_ifso lhs_ifnot in
        let stmt_loc =
          match cond.source_loc with
          | Some _ as loc -> loc
          | None -> source_loc
        in
        match declaration with
        | Some (kind, id) when Ident.same id var_ifso ->
          declared := true;
          {(define_variable ~kind var_ifso cond) with source_loc = stmt_loc}
        | _ -> {(exp (E.assign lhs_ifso cond)) with source_loc = stmt_loc})
      | ( [{statement_desc = Exp exp_ifso; source_loc = s1}],
          [{statement_desc = Exp exp_ifnot; source_loc = s2}] ) ->
        let exp_ifso = with_exp_source_loc s1 exp_ifso in
        let exp_ifnot = with_exp_source_loc s2 exp_ifnot in
        let cond = E.econd ?source_loc e exp_ifso exp_ifnot in
        let stmt_loc =
          match cond.source_loc with
          | Some _ as loc -> loc
          | None -> source_loc
        in
        {(exp cond) with source_loc = stmt_loc}
      | [{statement_desc = If (pred1, ifso1, ifnot1)}], _
        when Js_analyzer.eq_block ifnot1 ifnot ->
        aux (E.and_ e pred1) ifso1 ifnot1
      | [{statement_desc = If (pred1, ifso1, ifnot1)}], _
        when Js_analyzer.eq_block ifso1 ifnot ->
        aux (E.and_ e (E.not pred1)) ifnot1 ifso1
      | _, [{statement_desc = If (pred1, ifso1, else_)}]
        when Js_analyzer.eq_block ifso ifso1 ->
        aux (E.or_ e pred1) ifso else_
      | _, [{statement_desc = If (pred1, ifso1, ifnot1)}]
        when Js_analyzer.eq_block ifso ifnot1 ->
        aux (E.or_ e (E.not pred1)) ifso ifso1
      | _ -> {statement_desc = If (e, ifso, ifnot); comment = None; source_loc})
  in
  let if_block =
    aux e then_
      (match else_ with
      | None -> []
      | Some v -> v)
  in
  match (!declared, declaration) with
  | true, _ | _, None -> if_block
  | false, Some (kind, id) -> block (declare_variable ~kind id :: [if_block])

let assign id e : t =
  {
    statement_desc = J.Exp (E.assign (E.var id) e);
    comment = None;
    source_loc = None;
  }

let while_ ?label (e : E.t) (st : J.block) : t =
  {statement_desc = While (label, e, st); comment = None; source_loc = None}

let for_ ?label for_ident_expression finish_ident_expression id direction
    (b : J.block) : t =
  {
    statement_desc =
      ForRange
        (label, for_ident_expression, finish_ident_expression, id, direction, b);
    comment = None;
    source_loc = None;
  }

let for_of ?label iterable_expression id (b : J.block) : t =
  {
    statement_desc = ForOf (label, id, iterable_expression, b);
    comment = None;
    source_loc = None;
  }

let for_await_of ?label iterable_expression id (b : J.block) : t =
  {
    statement_desc = ForAwaitOf (label, id, iterable_expression, b);
    comment = None;
    source_loc = None;
  }

let try_ ?with_ ?finally body : t =
  {
    statement_desc = Try (body, with_, finally);
    comment = None;
    source_loc = None;
  }

let break_ ?label () : t =
  {statement_desc = Break label; comment = None; source_loc = None}

let continue_ ?label () : t =
  {statement_desc = Continue label; comment = None; source_loc = None}

let debugger_stmt () : t =
  {statement_desc = Debugger; comment = None; source_loc = None}
