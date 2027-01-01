(* ReScript compiler
 * Copyright (C) 2015-2016 Bloomberg Finance L.P.
 * http://www.ocsigen.org/js_of_ocaml/
 * Copyright (C) 2010 Jérôme Vouillon
 * Laboratoire PPS - CNRS Université Paris Diderot
 * Copyright (C) 2017 - Hongbo Zhang, Authors of ReScript
 * This program is free software; you can redistribute it and/or modify
 * it under the terms of the GNU Lesser General Public License as published by
 * the Free Software Foundation, with linking exception;
 * either version 2.1 of the License, or (at your option) any later version.
 *
 * This program is distributed in the hope that it will be useful,
 * but WITHOUT ANY WARRANTY; without even the implied warranty of
 * MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
 * GNU Lesser General Public License for more details.
 *
 * You should have received a copy of the GNU Lesser General Public License
 * along with this program; if not, write to the Free Software
 * Foundation, Inc., 59 Temple Place - Suite 330, Boston, MA 02111-1307, USA.
 *)
(* Authors: Jérôme Vouillon, Hongbo Zhang  *)

(*
  http://stackoverflow.com/questions/2846283/what-are-the-rules-for-javascripts-automatic-semicolon-insertion-asi
  ASI catch up
   {[
     a=b
       ++c
       ---
       a=b ++c
     ====================
     a ++
     ---
     a
     ++
     ====================
     a --
     ---
     a
     --
     ====================
     (continue/break/return/throw) a
     ---
     (continue/break/return/throw)
       a
     ====================
   ]}

*)

let name_symbol = Js_op.Symbol_name

module P = Ext_pp
module E = Js_exp_make
module S = Js_stmt_make
module L = Js_dump_lit

(* Variables that [Lassign] assigns in the program currently being printed;
   used by [ForRange] to bind a mutable finish variable in the loop header. *)
let assignable_key = Request_local.new_key (fun () -> ref Set_ident.empty)

(* There modules are dynamically inserted in the last stage
   {Caml_option}

   They can appear anywhere so even if you have a module
   {
    let module Caml_block = ...

    (* Later would insert the use of Caml_block here which should
      point tto the runtime module
    *)
   }
   There are no sane way to easy detect it ahead of time, we should be
   conservative here.
   (our call Js_fun_env.get_unbounded env) is not precise
*)

type cxt = Ext_pp_scope.t

let semi f = P.string f L.semi
let comma f = P.string f L.comma

let exn_block_as_obj ~(stack : bool) (el : J.expression list) (ext : J.tag_info)
    : J.expression_desc =
  let field_name =
    match ext with
    | Blk_extension -> (
      fun i ->
        match i with
        | 0 -> Literals.exception_id
        | i -> "_" ^ string_of_int i)
    | Blk_record_ext {fields = ss} -> (
      fun i ->
        match i with
        | 0 -> Literals.exception_id
        | i -> ss.(i - 1))
    | _ -> assert false
  in
  Object
    (E.object_entries
       (if stack then
          Ext_list.mapi_append el
            (fun i e -> (Js_op.Lit (field_name i), e))
            [(Js_op.Lit "Error", E.new_ (E.js_global "Error") [])]
        else List.mapi (fun i e -> (Js_op.Lit (field_name i), e)) el))

let rec iter_lst cxt (f : P.t) ls element inter =
  match ls with
  | [] -> cxt
  | [e] -> element cxt f e
  | e :: r ->
    let acxt = element cxt f e in
    inter f;
    iter_lst acxt f r element inter

(* JSX preserve mode: a [J.Jsx] element is printed as JSX only when JSX can
   express it exactly; otherwise it is printed as the call it stands for. *)

let is_jsx_name_char ~dash = function
  | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_' | '$' -> true
  | '-' -> dash
  | _ -> false

(* An attribute name: a JSX identifier, which may contain [-] *)
let is_jsx_attribute_name name =
  match name with
  | "" | "key" | "__proto__" -> false
  | _ -> (
    match name.[0] with
    | 'a' .. 'z' | 'A' .. 'Z' | '_' | '$' ->
      Ext_string.for_all_from name 1 (is_jsx_name_char ~dash:true)
    | _ -> false)

(* An element name that JSX reads as a value rather than an intrinsic
   element: one not starting with a lowercase letter *)
let is_jsx_value_name name =
  name <> ""
  &&
  match name.[0] with
  | 'A' .. 'Z' | '_' | '$' ->
    Ext_string.for_all_from name 1 (is_jsx_name_char ~dash:false)
  | _ -> false

(* How [vident] prints a variable's name *)
let printed_ident_name (id : Ident.t) =
  if Ext_ident.is_js id then id.name else Ext_ident.convert id.name

let rec is_dotted_path (e : J.expression) =
  match e.expression_desc with
  | Var _ -> true
  | Static_index (obj, name, _) ->
    Js_dump_property.obj_property_no_need_quot name && is_dotted_path obj
  | _ -> false

let is_jsx_tag (tag : J.expression) =
  match tag.expression_desc with
  | Str name -> (
    (* an intrinsic element *)
    match name.[0] with
    | 'a' .. 'z' -> Ext_string.for_all_from name 1 (is_jsx_name_char ~dash:true)
    | _ -> false
    | exception Invalid_argument _ -> false)
  | Var
      ( Id id
      | Qualified ({id}, None)
      | Qualified ({id; kind = External {default = true}}, _) ) ->
    is_jsx_value_name (printed_ident_name id)
  | Var (Qualified ({kind = Ml | Runtime}, Some _)) -> true
  | Var (Qualified ({kind = External _}, Some name)) ->
    Js_dump_property.obj_property_no_need_quot name
  | Static_index _ -> is_dotted_path tag
  | _ -> false

let is_empty_fragment ~fragment ~spread ~props ~key =
  fragment && spread = None && props = [] && key = None

let jsx_printable ~tag ~spread ~props ~(children : J.expression list option)
    ~key ~multi ~fragment =
  (* Cross-module inlining can bring an element from a preserve-mode module
     into one compiled without preserve mode *)
  !((Clflags.current ()).jsx_preserve)
  && (is_empty_fragment ~fragment ~spread ~props ~key || is_jsx_tag tag)
  && List.for_all (fun (name, _) -> is_jsx_attribute_name name) props
  &&
  (* JSX makes [children] an array exactly when there are several children *)
  match children with
  | None -> true
  | Some children -> List.length children >= 2 = multi

let rec is_printable_jsx (e : J.expression) =
  match e.expression_desc with
  | Jsx {tag; spread; props; children; key; multi; fragment; callee = _} ->
    jsx_printable ~tag ~spread ~props ~children ~key ~multi ~fragment
  | Optional_block (e, true) -> is_printable_jsx e
  | _ -> false

let raw_snippet_exp_simple_enough (s : string) =
  String.for_all
    (fun c ->
      match c with
      | 'a' .. 'z' | 'A' .. 'Z' | '_' | '.' -> true
      | _ -> false)
    s
(* Parentheses are required when the expression
   starts syntactically with "{" or "function"
   TODO:  be more conservative, since Google Closure will handle
   the precedence correctly, we also need people read the code..
   Here we force parens for some alien operators

   If we move assign into a statement, will be less?
   TODO: construct a test case that do need parenthesisze for expression
   IIE does not apply (will be inlined?)
*)

(* e = function(x){...}(x);  is good
*)
let rec exp_need_paren ?(arrow = false) (e : J.expression) =
  match e.expression_desc with
  | Call ({expression_desc = Raw_js_code _}, _, _) -> true
  | Raw_js_code {code_info = Exp _}
  | Fun _
  | Caml_block
      ( _,
        _,
        ( Blk_record {array = false}
        | Blk_module _ | Blk_poly_var | Blk_extension | Blk_record_ext _
        | Blk_record_inlined _ | Blk_constructor _ ) )
  | Object _ ->
    true
  | Json_literal _ -> true
  | Raw_js_code {code_info = Stmt _}
  | Length _ | Call _ | Caml_block_tag _ | Seq _ | Static_index _ | Cond _
  | Bin _ | Is_null_or_undefined _ | Array_index _ | String_append _ | Var _
  | Undefined _ | Null | Str _ | Template_literal _ | Array _ | Caml_block _
  | Typeof _ | Number _ | Js_not _ | Js_bnot _ | In _ | Bool _ | New _ ->
    false
  | Await _ -> false
  | Spread _ -> false
  | Tagged_template _ | Interpolated_template _ | Jsx _ -> false
  | Record_rest _ -> false
  | Optional_block (e, true) when arrow -> exp_need_paren ~arrow e
  | Optional_block _ -> false

let pp_var_assign cxt f id =
  P.string f L.let_;
  P.space f;
  let acxt = Ext_pp_scope.ident cxt f id in
  P.space f;
  P.string f L.eq;
  P.space f;
  acxt

let pp_var_assign_this cxt f id =
  let cxt = pp_var_assign cxt f id in
  P.string f L.this;
  semi f;
  P.newline f;
  cxt

let pp_var_declare cxt f id =
  P.string f L.let_;
  P.space f;
  let acxt = Ext_pp_scope.ident cxt f id in
  (if Js_ts_annot.enabled () then
     match Js_ts_annot.local_type id with
     | Some ty ->
       P.string f ":";
       P.space f;
       P.string f ty
     | None -> ());
  semi f;
  acxt

let pp_direction f (direction : J.for_direction) =
  match direction with
  | Up | Upto -> P.string f L.plus_plus
  | Downto -> P.string f L.minus_minus

let return_sp f =
  P.string f L.return;
  P.space f

let bool f b = P.string f (if b then L.true_ else L.false_)

let comma_sp f =
  comma f;
  P.space f

let comma_nl f =
  comma f;
  P.newline f

(* let drop_comment (x : J.expression) =
   if x.comment = None then x
   else {x with comment = None} *)

let debugger_nl f =
  P.newline f;
  P.string f L.debugger;
  semi f;
  P.newline f

(* Whether [e] printed at the unary-minus level starts with [-]: a negative
   literal, raw JavaScript or JSON that starts with [-], or [-0 - x] which is
   itself printed as [- x]. An identity [Some] is printed as its payload. *)
let rec prints_with_leading_minus (e : J.expression) =
  match e.expression_desc with
  | Number (Int {i; c = None}) -> i < 0l
  | Number (Float {f}) ->
    let s = Js_number.caml_float_literal_to_js_string f in
    s <> "" && s.[0] = '-'
  | Number (BigInt {positive}) -> not positive
  | Bin (Minus, {expression_desc = Number (Float {f = "-0."})}, _) -> true
  | Optional_block (e, true) -> prints_with_leading_minus e
  | Raw_js_code {code; code_info = Exp (Js_literal _)} | Json_literal code ->
    String.starts_with ~prefix:"-" code
  | Raw_js_code {code_info = Exp (Js_function _ | Js_exp_unknown) | Stmt _}
  | Number (Int {c = Some _})
  | Optional_block (_, false)
  | Length _ | Is_null_or_undefined _ | String_append _ | Bool _ | Typeof _
  | In _ | Js_not _ | Js_bnot _ | Seq _ | Cond _ | Bin _ | Call _ | Jsx _
  | Array_index _ | Tagged_template _ | Interpolated_template _ | Static_index _
  | New _ | Var _ | Fun _ | Str _ | Template_literal _ | Array _ | Caml_block _
  | Caml_block_tag _ | Object _ | Undefined _ | Null | Await _ | Spread _
  | Record_rest _ ->
    false

let rec record_rest_field cxt f
    ({record_rest_label; record_rest_ident} : J.record_rest_field) =
  let key = Js_dump_property.property_key (Lit record_rest_label) in
  match record_rest_ident with
  | None ->
    P.string f key;
    cxt
  | Some id ->
    let str, cxt = Ext_pp_scope.str_of_ident cxt id in
    if key = str then P.string f key
    else (
      P.string f key;
      P.string f L.colon_space;
      P.string f str);
    cxt

and record_rest_pattern cxt f fields rest =
  P.string f "{";
  let cxt =
    match fields with
    | [] -> cxt
    | _ ->
      let cxt = iter_lst cxt f fields record_rest_field comma_sp in
      comma_sp f;
      cxt
  in
  P.string f "...";
  let cxt = Ext_pp_scope.ident cxt f rest in
  P.string f "}";
  cxt

and formal_parameter_list cxt f l = iter_lst cxt f l Ext_pp_scope.ident comma_sp

(* [-bs-emit-ts]: each parameter followed by its type, where the typed tree
   gave one to this identifier. *)
and annotated_parameter_list cxt f l =
  iter_lst cxt f l
    (fun cxt f id ->
      let cxt = Ext_pp_scope.ident cxt f id in
      (match Js_ts_annot.param_type id with
      | Some {ty; optional} ->
        P.string f (if optional then "?:" else ":");
        P.space f;
        P.string f ty
      | None -> ());
      cxt)
    comma_sp

(* IdentMap *)
(*
f/122 -->
  f/122 is in the map
  if in, use the old mapping
  else
    check  f,
     if in last bumped id
     else
        use "f", register it

  check "f"
         if not , use "f", register stamp -> 0
         else
           check stamp
             if in  use it
             else check last bumped id, increase it and register
*)

let is_var (b : J.expression) a =
  match b.expression_desc with
  | Var (Id i) -> Ident.same i a
  | _ -> false

let params_match_call params args fn =
  Ext_list.for_all2_no_exn args params is_var
  &&
  match fn with
  (* This check is needed to avoid some edge cases
        {[function(x){return x(x)}]}
        here the function is also called `x`
     *)
  | J.Id id -> not (List.exists (fun x -> Ident.same x id) params)
  | Qualified _ -> true

type fn_exp_state =
  | Is_return (* for sure no name *)
  | Name_top of Ident.t
  | Name_non_top of Ident.t
  | No_name of {single_arg: bool}
(* true means for sure, false -- not sure *)

let default_fn_exp_state = No_name {single_arg = false}

let rec stmt_first_arm_loc ?skip_loc (s : J.statement) : Location.t option =
  match s.statement_desc with
  | Block b -> block_first_arm_loc ?skip_loc b
  | If (_, s1, s2) -> (
    match s.source_loc with
    | Some _ as loc when loc <> skip_loc -> loc
    | fallback -> (
      match block_first_arm_loc ?skip_loc s1 with
      | Some _ as loc -> loc
      | None -> (
        match block_first_arm_loc ?skip_loc s2 with
        | Some _ as loc -> loc
        | None -> fallback)))
  | Int_switch (_, cc, def) -> (
    match first_case_loc ?skip_loc cc with
    | Some _ as loc -> loc
    | None -> (
      match def with
      | Some b -> block_first_arm_loc ?skip_loc b
      | None -> s.source_loc))
  | String_switch (_, cc, def) -> (
    match first_case_loc ?skip_loc cc with
    | Some _ as loc -> loc
    | None -> (
      match def with
      | Some b -> block_first_arm_loc ?skip_loc b
      | None -> s.source_loc))
  | Return e | Exp e | Throw e -> (
    match s.source_loc with
    | Some _ as loc -> loc
    | None -> e.source_loc)
  | Variable {value = Some e} -> (
    match s.source_loc with
    | Some _ as loc -> loc
    | None -> e.source_loc)
  | _ -> s.source_loc

and first_case_loc :
    'a. ?skip_loc:Location.t -> ('a * J.case_clause) list -> Location.t option =
 fun ?skip_loc -> function
  | [] -> None
  | (_, {source_loc; switch_body}) :: rest -> (
    match source_loc with
    | Some _ as loc -> loc
    | None -> (
      match block_first_arm_loc ?skip_loc switch_body with
      | Some _ as loc -> loc
      | None -> first_case_loc ?skip_loc rest))

and block_first_arm_loc ?skip_loc (b : J.block) : Location.t option =
  match b with
  | [] -> None
  | s :: rest -> (
    match stmt_first_arm_loc ?skip_loc s with
    | Some _ as loc -> loc
    | None -> block_first_arm_loc ?skip_loc rest)

let rec stmt_last_arm_loc (s : J.statement) : Location.t option =
  match s.statement_desc with
  | Block b -> block_last_arm_loc b
  | If (_, s1, s2) -> (
    match block_last_arm_loc s2 with
    | Some _ as loc -> loc
    | None -> (
      match block_last_arm_loc s1 with
      | Some _ as loc -> loc
      | None -> s.source_loc))
  | Int_switch (_, cc, def) -> (
    match def with
    | Some b -> (
      match block_last_arm_loc b with
      | Some _ as loc -> loc
      | None -> last_case_loc cc s.source_loc)
    | None -> last_case_loc cc s.source_loc)
  | String_switch (_, cc, def) -> (
    match def with
    | Some b -> (
      match block_last_arm_loc b with
      | Some _ as loc -> loc
      | None -> last_case_loc cc s.source_loc)
    | None -> last_case_loc cc s.source_loc)
  | Return e | Exp e | Throw e -> (
    match s.source_loc with
    | Some _ as loc -> loc
    | None -> e.source_loc)
  | Variable {value = Some e} -> (
    match s.source_loc with
    | Some _ as loc -> loc
    | None -> e.source_loc)
  | _ -> s.source_loc

and last_case_loc :
    'a. ('a * J.case_clause) list -> Location.t option -> Location.t option =
 fun cc fallback ->
  let rec find_last = function
    | [] -> None
    | (_, ({source_loc; switch_body} : J.case_clause)) :: rest -> (
      match find_last rest with
      | Some _ as loc -> loc
      | None -> (
        match block_last_arm_loc switch_body with
        | Some _ as loc -> loc
        | None -> source_loc))
  in
  match find_last cc with
  | Some _ as loc -> loc
  | None -> fallback

and block_last_arm_loc (b : J.block) : Location.t option =
  match b with
  | [] -> None
  | [s] -> stmt_last_arm_loc s
  | s :: rest -> (
    match block_last_arm_loc rest with
    | Some _ as loc -> loc
    | None -> stmt_last_arm_loc s)

let ensure_ordered_locs start_loc end_loc =
  match (start_loc, end_loc) with
  | Some s, Some e
    when s.Location.loc_start.pos_cnum > e.Location.loc_end.pos_cnum ->
    (Some s, Some s)
  | _ -> (start_loc, end_loc)

let unwrap_else_if (b : J.block) =
  match b with
  | [({statement_desc = If _} as nest)]
  | [{statement_desc = Block [({statement_desc = If _} as nest)]}] ->
    Some nest
  | _ -> None

type else_if_chain = {
  outer_loc: Location.t;
  tail_start: Location.t option;
  tail_end_cnum: int option;
  max_earlier_end: int option;
  has_earlier_dispatch: bool;
}

let is_same_dispatch_block (outer_loc : Location.t option) (b : J.block) =
  match outer_loc with
  | None -> false
  | Some outer ->
    let rec check (b : J.block) =
      match b with
      | {statement_desc = Block bs} :: rest -> check (bs @ rest)
      | [
       {
         statement_desc = If _ | Int_switch _ | String_switch _;
         source_loc = Some inner;
       };
      ] ->
        outer = inner
      | {statement_desc = Variable {value = None}; source_loc} :: rest -> (
        match source_loc with
        | None -> check rest
        | Some loc when loc = outer -> check rest
        | Some _ -> false)
      | {statement_desc = Variable {value = Some e}; source_loc} :: rest -> (
        let loc =
          match source_loc with
          | Some _ as loc -> loc
          | None -> e.source_loc
        in
        match loc with
        | None -> check rest
        | Some loc when loc = outer -> check rest
        | Some _ -> false)
      | _ -> false
    in
    check b

let same_switch_chain_tail (outer_loc : Location.t) (s2 : J.block) :
    Location.t option * int option =
  let outer_opt = Some outer_loc in
  let block_tail b =
    if is_same_dispatch_block outer_opt b then
      (outer_opt, Some outer_loc.Location.loc_start.pos_cnum)
    else
      let tail_start, tail_end =
        ensure_ordered_locs
          (block_first_arm_loc ~skip_loc:outer_loc b)
          (block_last_arm_loc b)
      in
      (tail_start, Option.map (fun l -> l.Location.loc_end.pos_cnum) tail_end)
  in
  let rec walk b =
    match unwrap_else_if b with
    | Some ({statement_desc = If (_, n1, n2); source_loc = nest_loc} as nest) ->
      if nest_loc = outer_opt then
        match n2 with
        | [] | [{statement_desc = Block [] | Exp {expression_desc = Var _}}] ->
          block_tail n1
        | _ -> walk n2
      else
        let tail_start =
          match nest_loc with
          | Some _ -> nest_loc
          | None -> stmt_first_arm_loc ~skip_loc:outer_loc nest
        in
        let tail_end = stmt_last_arm_loc nest in
        (tail_start, Option.map (fun l -> l.Location.loc_end.pos_cnum) tail_end)
    | Some _ -> assert false
    | None -> block_tail b
  in
  walk s2

let update_else_if_chain (chain : else_if_chain) ~s1_is_dispatch ~then_start
    ~then_end : else_if_chain =
  if chain.has_earlier_dispatch || s1_is_dispatch then
    {chain with has_earlier_dispatch = true}
  else
    match (then_start, then_end, chain.tail_end_cnum) with
    | Some ts, Some te, Some tail_end
      when ts.Location.loc_start.pos_fname = chain.outer_loc.loc_start.pos_fname
           && te.Location.loc_end.pos_fname
              = chain.outer_loc.loc_start.pos_fname ->
      if ts.Location.loc_start.pos_cnum <= tail_end then
        let end_cnum = te.Location.loc_end.pos_cnum in
        let max_earlier_end =
          match chain.max_earlier_end with
          | Some prev when prev >= end_cnum -> chain.max_earlier_end
          | _ -> Some end_cnum
        in
        {chain with max_earlier_end}
      else chain
    | None, _, _ | _, None, _ | _, _, None -> chain
    | _ -> {chain with has_earlier_dispatch = true}

let pick_same_switch_else_loc (chain : else_if_chain)
    (cand_start : Location.t option) : Location.t option =
  let safe =
    (not chain.has_earlier_dispatch)
    &&
    match (cand_start, chain.tail_end_cnum) with
    | Some cs, Some te
      when cs.Location.loc_start.pos_fname = chain.outer_loc.loc_start.pos_fname
           && cs.Location.loc_start.pos_cnum <= te -> (
      match chain.max_earlier_end with
      | Some prev_end -> prev_end < cs.Location.loc_start.pos_cnum
      | None -> true)
    | _ -> false
  in
  if safe then cand_start
  else
    match chain.tail_start with
    | Some _ as loc -> loc
    | None -> Some chain.outer_loc

let rec is_no_else_if (s : J.statement) =
  match s.statement_desc with
  | Block b -> (
    let rec last = function
      | [] -> None
      | [x] -> Some x
      | _ :: rest -> last rest
    in
    match last b with
    | Some s -> is_no_else_if s
    | None -> false)
  | If
      ( _,
        _,
        ([] | [{statement_desc = Block [] | Exp {expression_desc = Var _}}]) )
    ->
    true
  | _ -> false

let mark_after_no_else_if f prev next =
  if Js_source_map.is_active () && is_no_else_if prev then
    Js_source_map.mark_source_loc f (stmt_first_arm_loc next)

let brace_vgroup_mapped f ?start_loc ?end_loc ?(end_at_start = false) n action =
  (match start_loc with
  | None -> ()
  | Some _ -> Js_source_map.mark_source_loc f start_loc);
  P.string f "{";
  let v =
    P.vgroup f n (fun _ ->
        P.newline f;
        P.enclosed f action)
  in
  P.force_newline f;
  (match end_loc with
  | None -> ()
  | Some _ ->
    if end_at_start then Js_source_map.mark_source_loc f end_loc
    else Js_source_map.mark_source_loc_end f end_loc);
  P.string f "}";
  v

(* TODO: refactoring
   Note that {!pp_function} could print both statement and expression when [No_name] is given

   [paren] puts a function printed for [No_name] in parentheses, but not the
   name it is printed as when it only calls that name.
*)
let rec pp_function ~return_unit ~async ~is_method ?directive ?(paren = false)
    ?source_loc cxt (f : P.t) ~fn_state (l : Ident.t list) (b : J.block)
    (env : Js_fun_env.t) : cxt =
  match b with
  | [
   {
     statement_desc =
       Return
         {
           expression_desc =
             Call
               ( {expression_desc = Var v; _},
                 ls,
                 {call_info = Call_builtin_runtime | Call_ml} );
         };
   };
  ]
    when (* Eta reduce a wrapper around a saturated call:
            {[ function(x,y){ return u(x,y) } ]} prints as [u].
            Only for a ReScript callee of exactly this arity. Not for
            [Call_ml_unknown_arity], whose callee's arity is not known, nor
            for [Call_js], a JavaScript name, where the wrapper truncates
            extra arguments the JS callee would otherwise see, defers the
            name's resolution to call time, and keeps it from capturing a
            local of the same name. Never for an async function or one
            with a directive, which must stay a function, see
            [Lambda.lfunction_can_be_inlined], or when [u] is not
            initialized yet, as in a recursive group: reading it throws. *)
         (not is_method) && (not async) && directive = None
         && params_match_call l ls v
         && not (Js_fun_env.forwards_to_uninitialized env) -> (
    match fn_state with
    | Name_top i | Name_non_top i ->
      let cxt = pp_var_assign cxt f i in
      let cxt = vident cxt f v in
      semi f;
      cxt
    | Is_return | No_name _ ->
      if fn_state = Is_return then return_sp f;
      vident cxt f v)
  | _ ->
    let set_env : Set_ident.t =
      (* identifiers will be printed following*)
      match fn_state with
      | Is_return | No_name _ -> Js_fun_env.get_unbounded env
      | Name_top id | Name_non_top id ->
        Set_ident.add id (Js_fun_env.get_unbounded env)
    in
    (* the context will be continued after this function *)
    let outer_cxt = Ext_pp_scope.merge cxt set_env in

    (* whether the function output can use arrow syntax *)
    let arrow =
      match fn_state with
      | Name_top _ -> false
      | _ -> not is_method
    in

    (* the context used to be printed inside this function

       when printing a function,
       only the enclosed variables and function name matters,
       if the function does not capture any variable, then the context is empty
    *)
    let inner_cxt = Ext_pp_scope.sub_scope outer_cxt set_env in
    let param_body () : unit =
      if is_method then (
        match l with
        | [] -> assert false
        | this :: arguments ->
          let cxt =
            P.paren_group f 1 (fun _ ->
                formal_parameter_list inner_cxt f arguments)
          in
          P.space f;
          brace_vgroup_mapped f ?end_loc:source_loc 1 (fun _ ->
              (* A directive must be the first statement of the body, so it
                 comes before [let self = this] *)
              print_directive f directive;
              let cxt =
                if Js_fun_env.get_unused env 0 then cxt
                else pp_var_assign_this cxt f this
              in
              function_body ~return_unit cxt f b))
      else
        let ts_top =
          match fn_state with
          | Name_top x when Js_ts_annot.enabled () ->
            Js_ts_annot.report_function x l;
            Some x
          | _ -> None
        in
        let ts_local =
          match fn_state with
          | Name_non_top _ when Js_ts_annot.enabled () ->
            l <> []
            && List.for_all
                 (fun id -> Option.is_some (Js_ts_annot.param_type id))
                 l
          | _ -> false
        in
        let cxt =
          match (l, ts_top) with
          | l, Some x ->
            P.string f (Js_ts_annot.type_params x);
            P.paren_group f 1 (fun _ -> annotated_parameter_list inner_cxt f l)
          | l, None when ts_local ->
            P.paren_group f 1 (fun _ -> annotated_parameter_list inner_cxt f l)
          | [single], None when arrow -> Ext_pp_scope.ident inner_cxt f single
          | l, None ->
            P.paren_group f 1 (fun _ -> formal_parameter_list inner_cxt f l)
        in
        (match ts_top with
        | Some x when not (Js_ts_annot.is_view () && x.name = "default") -> (
          match Js_ts_annot.result_type x with
          | Some ty ->
            P.string f ":";
            P.space f;
            P.string f ty
          | None -> ())
        | Some _ | None -> ());
        P.space f;
        if arrow then (
          P.string f L.arrow;
          P.space f);
        match b with
        | [{statement_desc = Return {expression_desc = Undefined _}}] when arrow
          ->
          P.string f "{";
          Js_source_map.mark_source_loc_end f source_loc;
          P.string f "}"
        | ([{statement_desc = Return e}] | [{statement_desc = Exp e}])
          when arrow && directive == None ->
          (if exp_need_paren ~arrow e then P.paren_group f 0 else P.group f 0)
            (fun _ -> ignore (expression ~level:0 cxt f e))
        | _ ->
          brace_vgroup_mapped f ?end_loc:source_loc 1 (fun _ ->
              function_body ?directive ~return_unit cxt f b)
    in
    let enclose () =
      let handle () =
        match fn_state with
        | Is_return ->
          return_sp f;
          P.string f (L.function_ ~async ~arrow);
          param_body ()
        | No_name _ ->
          P.cond_paren_group f paren (fun _ ->
              P.string f (L.function_ ~async ~arrow);
              param_body ())
        | Name_non_top x ->
          ignore (pp_var_assign inner_cxt f x : cxt);
          P.string f (L.function_ ~async ~arrow);
          param_body ();
          semi f
        | Name_top x ->
          let printed, _ = Ext_pp_scope.str_of_ident inner_cxt x in
          let export = Js_ts_annot.export_inline x ~printed in
          (* [-bs-emit-ts]: the function's overloads, each a declaration
             without a body before the function, which carries its own
             signature. An overload takes no [async]. *)
          if Js_ts_annot.enabled () then
            List.iter
              (fun (typed, result) ->
                if export then (
                  P.string f L.export;
                  P.space f);
                P.string f (L.function_ ~async:false ~arrow:false);
                ignore (Ext_pp_scope.ident inner_cxt f x : cxt);
                P.string f (Js_ts_annot.type_params x);
                ignore
                  (P.paren_group f 1 (fun _ ->
                       iter_lst inner_cxt f l
                         (fun cxt f id ->
                           let cxt = Ext_pp_scope.ident cxt f id in
                           (match Js_ts_annot.overload_param_type typed id with
                           | Some ty ->
                             P.string f ":";
                             P.space f;
                             P.string f ty
                           | None -> ());
                           cxt)
                         comma_sp)
                    : cxt);
                P.string f ":";
                P.space f;
                P.string f result;
                semi f;
                P.newline f)
              (Js_ts_annot.overloads x);
          if export then (
            P.string f L.export;
            P.space f;
            if Js_ts_annot.is_view () && x.name = "default" then (
              P.string f "default";
              P.space f));
          P.string f (L.function_ ~async ~arrow);
          ignore (Ext_pp_scope.ident inner_cxt f x : cxt);
          param_body ()
      in
      handle ()
    in
    enclose ();
    outer_cxt

(* Assume the cond would not change the context,
    since it can be either [int] or [string]
*)
and pp_one_case_clause :
    'a. _ -> P.t -> (P.t -> 'a -> unit) -> 'a * J.case_clause -> _ =
 fun cxt f pp_cond
     ( switch_case,
       ({switch_body; should_break; comment; source_loc} : J.case_clause) ) ->
  P.newline f;
  let cxt =
    P.group f 1 (fun _ ->
        P.group f 0 (fun _ ->
            Js_source_map.mark_source_loc f source_loc;
            P.string f L.case;
            P.space f;
            pp_comment_option f comment;
            pp_cond f switch_case;
            (* could be integer or string *)
            P.space f;
            P.string f L.colon);
        P.group f 0 (fun _ ->
            let cxt =
              match switch_body with
              | [] -> cxt
              | _ ->
                P.newline f;
                statements false cxt f switch_body
            in
            if should_break then (
              P.newline f;
              (if Js_source_map.is_active () then
                 let break_loc =
                   match block_last_arm_loc switch_body with
                   | Some _ as loc -> loc
                   | None -> source_loc
                 in
                 Js_source_map.mark_source_loc_end f break_loc);
              P.string f L.break;
              semi f);
            cxt))
  in
  cxt

and loop_case_clauses :
    'a. cxt -> P.t -> (P.t -> 'a -> unit) -> ('a * J.case_clause) list -> cxt =
 fun cxt f pp_cond cases ->
  List.fold_left (fun acc x -> pp_one_case_clause acc f pp_cond x) cxt cases

and vident cxt f (v : J.vident) =
  match v with
  | Id v
  | Qualified ({id = v}, None)
  | Qualified ({id = v; kind = External {default = true}}, _) ->
    Ext_pp_scope.ident cxt f v
  | Qualified ({id; kind = Ml | Runtime}, Some name) ->
    let cxt = Ext_pp_scope.ident cxt f id in
    P.string f L.dot;
    P.string f (Js_dump_import_export.js_export_name name);
    cxt
  | Qualified ({id; kind = External _}, Some name) -> (
    match Js_ts_annot.named_import id name with
    | Some alias ->
      P.string f alias;
      cxt
    | None ->
      let cxt = Ext_pp_scope.ident cxt f id in
      Js_dump_property.property_access f name;
      cxt)

(* The higher the level, the more likely that inner has to add parens *)
and expression ~level:l cxt f (exp : J.expression) : cxt =
  pp_comment_option f exp.comment;
  Js_source_map.mark_source_loc f exp.source_loc;
  expression_desc ?source_loc:exp.source_loc cxt ~level:l f exp.expression_desc

(* The operand of a prefix operator. [**] has the same level as the prefix
   operators, but JavaScript rejects [-a ** b], so it needs parentheses. An
   identity [Some] is printed as its payload. *)
and unary_operand cxt f (e : J.expression) : cxt =
  let rec is_pow (e : J.expression) =
    match e.expression_desc with
    | Bin (Pow, _, _) -> true
    | Optional_block (e, true) -> is_pow e
    | Optional_block (_, false)
    | Length _ | Is_null_or_undefined _ | String_append _ | Bool _ | Typeof _
    | In _ | Js_not _ | Js_bnot _ | Seq _ | Cond _ | Bin _ | Call _ | Jsx _
    | Array_index _ | Tagged_template _ | Interpolated_template _
    | Static_index _ | New _ | Var _ | Fun _ | Str _ | Template_literal _
    | Raw_js_code _ | Array _ | Json_literal _ | Caml_block _ | Caml_block_tag _
    | Number _ | Object _ | Undefined _ | Null | Await _ | Spread _
    | Record_rest _ ->
      false
  in
  expression ~level:(if is_pow e then 14 else 13) cxt f e

(* The operand of a bitwise operator, which converts it to an int32. This
   loses the sign of a zero, so [0 - x] can be printed as [-x]. An [x] that
   starts with a minus itself is kept apart, as [--] is a decrement. *)
and int32_operand ~level cxt f (e : J.expression) : cxt =
  match e.expression_desc with
  | Bin (Minus, {expression_desc = Number (Int {i = 0l})}, operand) ->
    pp_comment_option f e.comment;
    Js_source_map.mark_source_loc f e.source_loc;
    P.cond_paren_group f (level > 13) (fun _ ->
        P.string f (if prints_with_leading_minus operand then "- " else "-");
        unary_operand cxt f operand)
  | _ -> expression ~level cxt f e

and expression_desc ?source_loc cxt ~(level : int) f x : cxt =
  match x with
  | Null ->
    P.string f L.null;
    cxt
  | Undefined _ ->
    P.string f L.undefined;
    cxt
  | Var v -> vident cxt f v
  | Record_rest (fields, source) ->
    P.cond_paren_group f (level > 15) (fun _ ->
        P.string f "(({";
        fields
        |> List.iteri (fun i ({record_rest_label; _} : J.record_rest_field) ->
            if i > 0 then comma_sp f;
            let key = Js_dump_property.property_key (Lit record_rest_label) in
            P.string f key;
            P.string f L.colon_space;
            P.string f ("__unused" ^ string_of_int i));
        (match fields with
        | [] -> ()
        | _ -> comma_sp f);
        P.string f "...__rest}) => __rest)(";
        let cxt = expression ~level:0 cxt f source in
        P.string f ")";
        cxt)
  | Bool b ->
    bool f b;
    cxt
  | Seq (e1, e2) ->
    P.cond_paren_group f (level > 0) (fun () ->
        let cxt = expression ~level:0 cxt f e1 in
        comma_sp f;
        expression ~level:0 cxt f e2)
  | Fun {is_method; params; body; env; return_unit; async; directive} ->
    (* TODO: dump for comments *)
    (* An arrow function takes parentheses where a conditional does: as an
       operand and as the object of a call or member access. A [function]
       expression takes them there too, as it would otherwise start a
       declaration at the start of a statement. *)
    pp_function ?directive ?source_loc ~is_method ~return_unit ~async
      ~paren:(level > 2) ~fn_state:default_fn_exp_state cxt f params body env
  | Jsx {callee; tag; spread; props; children; key; multi; fragment} ->
    if jsx_printable ~tag ~spread ~props ~children ~key ~multi ~fragment then
      print_jsx cxt f ~tag ~spread ~props ~children ~key ~fragment
    else
      (* not writable as JSX: print the call the element stands for *)
      let children_prop =
        match children with
        | None -> []
        | Some [child] when not multi -> [(Js_op.Lit "children", child)]
        | Some children -> [(Js_op.Lit "children", E.array children)]
      in
      let props =
        List.map (fun (name, value) -> (Js_op.Lit name, value)) props
      in
      let props =
        match (spread, props @ children_prop) with
        (* the PPX passes a lone spread itself, not a copy of it *)
        | Some spread, [] -> spread
        | spread, props -> E.obj ?dup:spread props
      in
      (* An explicit undefined key is still passed, as by the call *)
      let key = Option.to_list key in
      expression_desc cxt ~level f
        (Call (callee, tag :: props :: key, Js_call_info.js_call))
  | Call (e, el, info) ->
    P.cond_paren_group f (level > 15) (fun _ ->
        P.group f 0 (fun _ ->
            let cxt = expression ~level:15 cxt f e in
            P.paren_group f 0 (fun _ ->
                match el with
                | [
                 {
                   expression_desc =
                     Fun
                       {
                         is_method;
                         params;
                         body;
                         env;
                         return_unit;
                         async;
                         directive;
                       };
                   comment = fn_comment;
                   source_loc = fn_loc;
                 };
                ] ->
                  pp_comment_option f fn_comment;
                  Js_source_map.mark_source_loc f fn_loc;
                  pp_function ?directive ?source_loc:fn_loc ~is_method
                    ~return_unit ~async
                    ~fn_state:(No_name {single_arg = true})
                    cxt f params body env
                | _ ->
                  let el =
                    match el with
                    (* A ReScript function ignores a single unit argument,
                       so [f(())] prints as [f()]. A JavaScript function
                       gets it as [undefined], so [dst->Array.push(())]
                       prints [dst.push(undefined)] and pushes an element. *)
                    | [{expression_desc = Undefined {is_unit = true}}]
                      when Js_call_info.omits_unit_arg info.call_info ->
                      []
                    | _ -> el
                  in
                  arguments cxt f el)))
  | Tagged_template (call_expr, string_args, value_args) ->
    let cxt = expression ~level:15 cxt f call_expr in
    P.string f "`";
    let rec aux cxt xs ys =
      match (xs, ys) with
      | [], [] -> ()
      | [source], [] -> P.string f source
      | source :: x_rest, y :: y_rest ->
        P.string f source;
        P.string f "${";
        let cxt = expression ~level:0 cxt f y in
        P.string f "}";
        aux cxt x_rest y_rest
      | _ -> assert false
    in
    aux cxt string_args value_args;
    P.string f "`";
    cxt
  | Interpolated_template {segments; values} ->
    P.string f "`";
    let rec print_segments cxt segments values =
      match (segments, values) with
      | [segment], [] ->
        P.string f (String_literal.template_source segment);
        cxt
      | segment :: segments, value :: values ->
        P.string f (String_literal.template_source segment);
        P.string f "${";
        let cxt = expression cxt ~level:0 f value in
        P.string f "}";
        print_segments cxt segments values
      | _ -> assert false
    in
    let cxt = print_segments cxt segments values in
    P.string f "`";
    cxt
  | Str txt ->
    Js_dump_string.pp_string f txt;
    cxt
  | Template_literal segment ->
    P.string f ("`" ^ String_literal.template_source segment ^ "`");
    cxt
  | Json_literal source ->
    P.string f source;
    cxt
  | Raw_js_code {code = s; code_info = info; ends_in_line_comment} -> (
    match info with
    | Exp exp_info ->
      let raw_paren =
        not
          (match exp_info with
          | Js_literal _ -> true
          | Js_function _ | Js_exp_unknown ->
            false || raw_snippet_exp_simple_enough s)
      in
      if raw_paren then P.string f L.lparen;
      P.string f s;
      if ends_in_line_comment then P.newline f;
      if raw_paren then P.string f L.rparen;
      cxt
    | Stmt stmt_info ->
      if stmt_info = Js_stmt_comment then P.string f s
      else (
        P.newline f;
        P.string f s;
        P.newline f);
      cxt)
  | Number v ->
    let s =
      match v with
      | Float {f} -> Js_number.caml_float_literal_to_js_string f
      (* attach string here for float constant folding?*)
      | Int {i; c = Some c} ->
        Format.asprintf "/* %s */%ld" (Pprintast.string_of_int_as_char c) i
      | Int {i; c = None} ->
        Int32.to_string i
        (* check , js convention with ocaml lexical convention *)
      | BigInt {positive; value} ->
        Format.asprintf "%sn" (Bigint_utils.to_string positive value)
    in
    let need_paren =
      if s.[0] = '-' then level > 13
        (* Negative numbers may need to be parenthesized. *)
      else
        level = 15 (* Parenthesize as well when followed by a dot. *)
        && s.[0] <> 'I' (* Infinity *)
        && s.[0] <> 'N' (* NaN *)
    in
    let action _ = P.string f s in
    if need_paren then P.paren f action else action ();
    cxt
  | Is_null_or_undefined e ->
    (* Printed as [e == null], which binds like [===] *)
    let out, lft, _ = Js_op_util.op_prec EqEqEq in
    P.cond_paren_group f (level > out) (fun _ ->
        let cxt = expression ~level:lft cxt f e in
        P.space f;
        P.string f "==";
        P.space f;
        P.string f L.null;
        cxt)
  | Js_not e ->
    P.cond_paren_group f (level > 13) (fun _ ->
        P.string f "!";
        unary_operand cxt f e)
  | Js_bnot e ->
    P.cond_paren_group f (level > 13) (fun _ ->
        P.string f "~";
        unary_operand cxt f e)
  | In (prop, obj) ->
    (* Binds like the other relational operators *)
    let out, lft, rght = Js_op_util.op_prec InstanceOf in
    P.cond_paren_group f
      (level > out || P.in_operator_forbidden f)
      (fun _ ->
        let cxt = expression ~level:lft cxt f prop in
        P.string f " in ";
        expression ~level:rght cxt f obj)
  | Typeof e ->
    P.cond_paren_group f (level > 13) (fun _ ->
        P.string f "typeof";
        P.space f;
        unary_operand cxt f e)
  | Bin (Minus, {expression_desc = Number (Float {f = "-0."})}, e) ->
    (* [-0 - x] is [-x] for every [x], while [0 - x] is [0] and not [-0] when
       [x] is [0] *)
    P.cond_paren_group f (level > 13) (fun _ ->
        P.string f "- ";
        unary_operand cxt f e)
  | Bin
      ( Or,
        {expression_desc = Bin (EqEqEq, e1, {expression_desc = Null})},
        {expression_desc = Bin (EqEqEq, e2, {expression_desc = Undefined _})} )
  | Bin
      ( Or,
        {expression_desc = Bin (EqEqEq, e1, {expression_desc = Undefined _})},
        {expression_desc = Bin (EqEqEq, e2, {expression_desc = Null})} )
    when Js_analyzer.eq_expression e1 e2
         && Js_analyzer.no_side_effect_expression e1 ->
    (* [e == null] evaluates [e] once, where the two checks may evaluate it
       twice, so they are merged only for an [e] without side effects.
       [eq_expression] ignores source locations, which differ between the two
       operands when source maps are on. *)
    expression_desc cxt ~(level : int) f (Is_null_or_undefined e1)
  | Bin (op, e1, e2) ->
    let out, lft, rght = Js_op_util.op_prec op in
    let need_paren =
      level > out
      ||
      match op with
      | Lsl | Lsr | Asr -> true
      | _ -> false
    in
    (* We are more conservative here, to make the generated code more readable
          to the user *)
    let operand =
      match op with
      | Bor | Bxor | Band | Lsl | Lsr | Asr -> int32_operand
      | Eq | Or | And | EqEqEq | NotEqEq | Lt | Le | Gt | Ge | Float_lt
      | Float_le | Float_gt | Float_ge | Plus | Minus | Mul | Div | Mod | Pow
      | InstanceOf ->
        expression
    in
    P.cond_paren_group f need_paren (fun _ ->
        let cxt = operand ~level:lft cxt f e1 in
        P.space f;
        P.string f (Js_op_util.op_str op);
        P.space f;
        operand ~level:rght cxt f e2)
  | String_append (e1, e2) ->
    let op : Js_op.binop = Plus in
    let out, lft, rght = Js_op_util.op_prec op in
    let need_paren =
      level > out
      ||
      match op with
      | Lsl | Lsr | Asr -> true
      | _ -> false
    in
    P.cond_paren_group f need_paren (fun _ ->
        let cxt = expression ~level:lft cxt f e1 in
        P.space f;
        P.string f "+";
        P.space f;
        expression ~level:rght cxt f e2)
  | Array el -> (
    (* TODO: simplify for singleton list *)
    match el with
    | [] | [_] -> P.bracket_group f 1 (fun _ -> array_element_list cxt f el)
    | _ -> P.bracket_vgroup f 1 (fun _ -> array_element_list cxt f el))
  | Optional_block (e, identity) ->
    expression ~level cxt f
      (if identity then e
       else E.runtime_call Primitive_modules.option "some" [e])
  | Caml_block (el, _, Blk_module fields) ->
    expression_desc cxt ~level f
      (Object
         (E.object_entries
            (Ext_list.map_combine fields el (fun x ->
                 Js_op.Lit (Ext_ident.convert x)))))
  (*name convention of Record is slight different from modules*)
  | Caml_block (el, _, Blk_record {fields; array}) ->
    if array then expression_desc cxt ~level f (Array el)
    else
      let fields =
        Ext_list.array_list_filter_map fields el (fun (f, opt) x ->
            match x.expression_desc with
            | Undefined _ when opt -> None
            | _ -> Some (Js_op.Lit f, x))
      in
      expression_desc cxt ~level f (Object (E.object_entries fields))
  | Caml_block (el, _, Blk_poly_var) -> (
    match el with
    | [tag; value] ->
      expression_desc cxt ~level f
        (Object
           (E.object_entries
              [
                (Js_op.Lit Literals.polyvar_hash, tag);
                (Lit Literals.polyvar_value, value);
              ]))
    | _ -> assert false)
  | Caml_block (el, _, ((Blk_extension | Blk_record_ext _) as ext)) ->
    expression_desc cxt ~level f (exn_block_as_obj ~stack:false el ext)
  | Caml_block (el, _, Blk_record_inlined p) ->
    let objs =
      let tails =
        Ext_list.combine_array p.fields el (fun (i, opt) -> (Js_op.Lit i, opt))
      in
      let tails =
        List.filter_map
          (fun ((f, optional), (x : J.expression)) ->
            match x.expression_desc with
            | Undefined _ when optional -> None
            | _ -> Some (f, x))
          tails
      in
      match p.runtime with
      | Untagged _ -> tails
      | Tagged {tag; tag_name} ->
        ( Js_op.Lit (Option.value tag_name ~default:L.tag),
          (* TAG:xx for inline records *)
          E.literal_tag tag.literal )
        :: tails
    in
    expression_desc cxt ~level f (Object (E.object_entries objs))
  | Caml_block ([hd; tl], _, Blk_constructor p) when p.name = Literals.cons ->
    (* A list cell is printed on one line, so a list literal keeps the same
       indentation however long it is, instead of nesting one level deeper per
       element. *)
    P.cond_paren_group f (level > 1) (fun _ ->
        P.brace f (fun _ ->
            let cxt =
              property_name_and_value cxt f (Js_op.Lit Literals.hd, hd)
            in
            comma_sp f;
            property_name_and_value cxt f (Js_op.Lit Literals.tl, tl)))
  | Caml_block (el, _, Blk_constructor p) ->
    let not_is_cons = p.name <> Literals.cons in
    let {Variant_runtime.tag; tag_name} = p.runtime in
    let literal = tag.literal in
    let tag_name = Option.value tag_name ~default:L.tag in
    let objs =
      let tails =
        Ext_list.mapi_append el
          (fun i e ->
            ( (match (not_is_cons, i) with
              | false, 0 -> Js_op.Lit Literals.hd
              | false, 1 -> Js_op.Lit Literals.tl
              | _ -> Js_op.Lit ("_" ^ string_of_int i)),
              e ))
          (if !((Js_config.current ()).debug) && not_is_cons then
             [(name_symbol, E.str p.name)]
           else [])
      in
      if not_is_cons = false then tails
      else
        ( Js_op.Lit tag_name,
          (* TAG:xx *)
          E.literal_tag literal )
        :: tails
    in
    expression_desc cxt ~level f (J.Object (E.object_entries objs))
  | Caml_block (_, _, Blk_module_export _) -> assert false
  | Caml_block (el, _, Blk_tuple) -> expression_desc cxt ~level f (Array el)
  | Caml_block_tag (e, tag) ->
    P.group f 1 (fun _ ->
        let cxt = expression ~level:15 cxt f e in
        P.string f L.dot;
        P.string f tag;
        cxt)
  | Array_index (e, p) ->
    P.cond_paren_group f (level > 15) (fun _ ->
        P.group f 1 (fun _ ->
            let cxt = expression ~level:15 cxt f e in
            P.bracket_group f 1 (fun _ -> expression ~level:0 cxt f p)))
  | Static_index (e, s, _) ->
    P.cond_paren_group f (level > 15) (fun _ ->
        let cxt = expression ~level:15 cxt f e in
        Js_dump_property.property_access f s;
        (* See [ .obj_of_exports]
           maybe in the ast level we should have
           refer and export
        *)
        cxt)
  | Length e ->
    (*Todo: check parens *)
    P.cond_paren_group f (level > 15) (fun _ ->
        let cxt = expression ~level:15 cxt f e in
        P.string f L.dot;
        P.string f L.length;
        cxt)
  | New (e, args) ->
    P.cond_paren_group f (level > 15) (fun _ ->
        P.group f 0 (fun _ ->
            P.string f L.new_;
            P.space f;
            (* Keep [new ns.Box()] when the path is an explicit property
               read. A call in the path still needs [new (f().Box)()]. *)
            let level = if is_dotted_path e then 15 else 16 in
            let cxt = expression ~level cxt f e in
            P.paren_group f 0 (fun _ -> arguments cxt f args)))
  | Cond (e, e1, e2) ->
    let action () =
      let cxt = expression ~level:3 cxt f e in
      P.space f;
      P.string f L.question;
      P.space f;
      (*
            [level 1] is correct, however
            to make nice indentation , force nested conditional to be parenthesized.
            A function takes no parentheses here either, also as an option
            known to be present, which is printed as the function.
          *)
      let rec branch_level (e : J.expression) =
        match e.expression_desc with
        | Fun _ -> 1
        | Optional_block (e, true) -> branch_level e
        | _ -> 3
      in
      let cxt =
        P.group f 1 (fun _ -> expression ~level:(branch_level e1) cxt f e1)
      in

      P.space f;
      P.string f L.colon_space;
      (* idem *)
      P.group f 1 (fun _ -> expression ~level:(branch_level e2) cxt f e2)
    in
    if level > 2 then P.paren_vgroup f 1 action else action ()
  | Object entries ->
    (* #1946 object literal is easy to be
       interpreted as block statement
       here we avoid parens in such case
       {[
         var f = { x : 2 , y : 2}
       ]}
    *)
    P.cond_paren_group f (level > 1) (fun _ ->
        let entry cxt f = function
          | J.Object_spread e | Record_spread e ->
            expression ~level:1 cxt f {e with expression_desc = J.Spread e}
          | Object_property (name, value) ->
            property_name_and_value cxt f (name, value)
        in
        (* Only spreads, e.g. [{...a, ...b}], on one line *)
        if
          List.for_all
            (function
              | J.Object_spread _ | Record_spread _ -> true
              | Object_property _ -> false)
            entries
        then P.brace f (fun _ -> iter_lst cxt f entries entry comma_sp)
        else P.brace_vgroup f 1 (fun _ -> iter_lst cxt f entries entry comma_nl))
  | Await e ->
    P.cond_paren_group f (level > 13) (fun _ ->
        P.string f "await ";
        unary_operand cxt f e)
  | Spread e ->
    P.cond_paren_group f (level > 13) (fun _ ->
        P.string f "...";
        expression ~level:13 cxt f e)

and print_indented_list (f : P.t) (parent_expr_level : int) (cxt : cxt)
    (items : 'a list) (print_item_func : int -> cxt -> P.t -> 'a -> cxt) : cxt =
  if List.length items = 0 then cxt
  else
    P.group f 1 (fun () ->
        (* Increment indent level by 1 for this block of items *)
        P.newline f;
        (* Start the block on a new, fully indented line for the first item *)
        let rec process_items current_cxt_for_fold remaining_items =
          match remaining_items with
          | [] ->
            current_cxt_for_fold
            (* Base case for recursion, though initial check avoids empty items *)
          | [last_item] ->
            (* Print the last item, but DO NOT print a newline after it *)
            print_item_func parent_expr_level current_cxt_for_fold f last_item
          | current_item :: next_items ->
            let cxt_after_current =
              print_item_func parent_expr_level current_cxt_for_fold f
                current_item
            in
            P.newline f;
            (* Add a newline AFTER the current item, to prepare for the NEXT item *)
            process_items cxt_after_current next_items
        in
        (* Initial call to the recursive helper; initial check ensures items is not empty *)
        process_items cxt items)

and print_jsx cxt f ~(tag : J.expression) ~(spread : J.expression option)
    ~(props : (string * J.expression) list)
    ~(children : J.expression list option) ~(key : J.expression option)
    ~(fragment : bool) : cxt =
  let empty_fragment = is_empty_fragment ~fragment ~spread ~props ~key in
  let print_tag cxt =
    match tag.expression_desc with
    | _ when empty_fragment -> cxt
    | J.Str txt ->
      P.string f txt;
      cxt
    | _ -> expression ~level:15 cxt f tag
  in
  (* Fragments without children print as <></>, since </> is invalid *)
  let children =
    match children with
    | None when empty_fragment -> Some []
    | _ -> children
  in
  let rec literal_string (value : J.expression) =
    match value.expression_desc with
    | Str text
      when String.for_all
             (function
               | '"' | '&' | '<' | '>' | '\\' -> false
               | ' ' .. '~' -> true
               | _ -> false)
             text ->
      Some text
    | Optional_block (value, true) -> literal_string value
    | _ -> None
  in
  let rec literal_true (value : J.expression) =
    match value.expression_desc with
    | Bool true -> true
    | Optional_block (value, true) -> literal_true value
    | _ -> false
  in
  let print_attribute name (value : J.expression) cxt =
    P.string f name;
    let print_expression () =
      P.string f "={";
      let cxt = expression ~level:1 cxt f value in
      P.string f "}";
      cxt
    in
    if Js_ts_annot.is_view () then
      if literal_true value then cxt
      else
        match (if name = "class" then literal_string value else None) with
        | Some text ->
          (* JSX attribute strings do not use JavaScript escapes. Only print
             literal text when it can be represented verbatim. *)
          P.string f "=\"";
          P.string f text;
          P.string f "\"";
          cxt
        | None -> print_expression ()
    else print_expression ()
  in
  let attributes =
    (* The key goes before the spread so that tools like esbuild keep using
       the automatic runtime's jsx() rather than createElement() *)
    (match key with
      | None -> []
      | Some key -> [print_attribute "key" key])
    @ (match spread with
      | None -> []
      | Some spread ->
        [
          (fun cxt ->
            P.string f "{...";
            let cxt = expression ~level:1 cxt f spread in
            P.string f "}";
            cxt);
        ])
    @ List.map (fun (name, value) -> print_attribute name value) props
  in
  let print_child _level cxt f (child : J.expression) =
    let bare = is_printable_jsx child in
    if not bare then P.string f "{";
    let cxt = expression ~level:1 cxt f child in
    if not bare then P.string f "}";
    cxt
  in
  P.string f "<";
  let cxt = print_tag cxt in
  let cxt =
    match attributes with
    | [] ->
      if children = None then P.space f;
      cxt
    | _ ->
      P.group f 1 (fun () ->
          List.fold_left
            (fun cxt print_attribute ->
              P.newline f;
              print_attribute cxt)
            cxt attributes)
  in
  if attributes <> [] then P.newline f;
  match children with
  | None ->
    P.string f "/>";
    cxt
  | Some children ->
    P.string f ">";
    let cxt = print_indented_list f 1 cxt children print_child in
    if attributes <> [] || children <> [] then P.newline f;
    P.string f "</";
    let cxt = print_tag cxt in
    P.string f ">";
    cxt

and property_name_and_value cxt f ((pn, e) : J.property_name * J.expression) =
  match e.expression_desc with
  | Var (Id v | Qualified ({id = v; _}, None)) ->
    let key = Js_dump_property.property_key pn in
    let str, cxt = Ext_pp_scope.str_of_ident cxt v in
    let content =
      (* if key = str then key
         else *)
      key ^ L.colon_space ^ str
    in
    P.string f content;
    cxt
  | _ ->
    let key = Js_dump_property.property_key pn in
    P.string f key;
    P.string f L.colon_space;
    expression ~level:1 cxt f e

and array_element_list cxt f (el : E.t list) : cxt =
  iter_lst cxt f el (expression ~level:1) comma_nl

and arguments cxt f (l : E.t list) : cxt =
  iter_lst cxt f l (expression ~level:1) comma_sp

and variable_declaration top cxt f (variable : J.variable_declaration) : cxt =
  (* TODO: print [const/var] for different backends  *)
  match variable with
  | {ident = i; value = None; ident_info; _} ->
    if ident_info.used_stats = Dead_pure then cxt else pp_var_declare cxt f i
  | {ident = name; value = Some e; property; ident_info = {used_stats; _}} -> (
    match used_stats with
    | Dead_pure -> cxt
    | Dead_non_pure ->
      (* Make sure parens are added correctly *)
      statement_desc top cxt f (J.Exp e)
    | _ -> (
      match e.expression_desc with
      | Fun {is_method; params; body; env; return_unit; async; directive} ->
        pp_comment_option f e.comment;
        Js_source_map.mark_source_loc f e.source_loc;
        pp_function ?directive ?source_loc:e.source_loc ~is_method ~return_unit
          ~async
          ~fn_state:(if top then Name_top name else Name_non_top name)
          cxt f params body env
      | Record_rest (fields, source) ->
        P.string f L.let_;
        P.space f;
        let cxt = record_rest_pattern cxt f fields name in
        P.space f;
        P.string f L.eq;
        P.space f;
        let cxt = expression ~level:1 cxt f source in
        semi f;
        cxt
      | _ ->
        let cxt =
          if top && Js_ts_annot.enabled () then (
            let is_const = property <> Variable in
            let printed, _ = Ext_pp_scope.str_of_ident cxt name in
            if is_const && Js_ts_annot.export_inline name ~printed then (
              P.string f L.export;
              P.space f);
            P.string f (if is_const then L.const_ else L.let_);
            P.space f;
            let cxt = Ext_pp_scope.ident cxt f name in
            (match Js_ts_annot.value_type name with
            | Some ty ->
              P.string f ":";
              P.space f;
              P.string f ty
            | None -> ());
            P.space f;
            P.string f L.eq;
            P.space f;
            cxt)
          else if Js_ts_annot.enabled () then
            match
              (property, e.expression_desc, Js_ts_annot.local_type name)
            with
            | Variable, _, Some ty | _, (Undefined _ | Array []), Some ty ->
              P.string f L.let_;
              P.space f;
              let cxt = Ext_pp_scope.ident cxt f name in
              P.string f ":";
              P.space f;
              P.string f ty;
              P.space f;
              P.string f L.eq;
              P.space f;
              cxt
            | _ -> pp_var_assign cxt f name
          else pp_var_assign cxt f name
        in
        let cxt = expression ~level:1 cxt f e in
        semi f;
        cxt))

and ipp_comment : 'a. P.t -> 'a -> unit = fun _f _comment -> ()

(** don't print a new line -- ASI
    FIXME: this still does not work in some cases...
    {[
      return /* ... */
      [... ]
    ]}
*)

and pp_comment f comment =
  if String.length comment > 0 then (
    P.string f "/* ";
    P.string f comment;
    P.string f " */")

and pp_comment_option f comment =
  match comment with
  | None -> ()
  | Some x -> pp_comment f x

and statement top cxt f
    ({statement_desc = s; comment; source_loc} : J.statement) : cxt =
  pp_comment_option f comment;
  Js_source_map.mark_source_loc f source_loc;
  statement_desc ?source_loc top cxt f s

and statement_desc ?source_loc top cxt f (s : J.statement_desc) : cxt =
  match s with
  | Block [] ->
    ipp_comment f L.empty_block;
    (* debugging*)
    cxt
  | Exp {expression_desc = Var _} ->
    (* Does it make sense to optimize here? *)
    (* semi f; *)
    cxt
  | Exp e -> (
    match e.expression_desc with
    | Raw_js_code {code; code_info = Stmt Js_stmt_comment} ->
      P.string f code;
      cxt
    | Raw_js_code {code_info = Exp (Js_literal {comment})} ->
      (match comment with
      (* The %raw is just a comment *)
      | Some s -> P.string f s
      | None -> ());
      cxt
    | Str _ | Template_literal _ | Json_literal _ -> cxt
    | _ ->
      let cxt =
        (if exp_need_paren e then P.paren_group f 1 else P.group f 0) (fun _ ->
            expression ~level:0 cxt f e)
      in
      semi f;
      cxt)
  | Block b ->
    (* No braces needed here *)
    ipp_comment f L.start_block;
    let cxt = statements top cxt f b in
    ipp_comment f L.end_block;
    cxt
  | Variable l -> variable_declaration top cxt f l
  | If (e, s1, s2) -> pp_if ?source_loc cxt f e s1 s2
  | While (label, e, s) ->
    (*  FIXME: print scope as well *)
    let cxt =
      let cxt =
        match label with
        | None -> cxt
        | Some label ->
          P.string f label;
          P.string f L.colon;
          P.space f;
          cxt
      in
      match e.expression_desc with
      | Number (Int {i = 1l}) ->
        P.string f L.while_;
        P.space f;
        P.string f L.lparen;
        P.string f L.true_;
        P.string f L.rparen;
        P.space f;
        cxt
      | _ ->
        P.string f L.while_;
        P.space f;
        let cxt = P.paren_group f 1 (fun _ -> expression ~level:0 cxt f e) in
        P.space f;
        cxt
    in
    let cxt = brace_block cxt f s in
    semi f;
    cxt
  | ForRange (label, for_ident_expression, finish, id, direction, s) ->
    let action cxt =
      P.vgroup f 0 (fun _ ->
          let cxt =
            match label with
            | None -> cxt
            | Some label ->
              P.string f label;
              P.string f L.colon;
              P.space f;
              cxt
          in
          let cxt =
            P.group f 0 (fun _ ->
                (* The only place that [semi] may have semantics here *)
                P.string f L.for_;
                P.space f;
                let ctx =
                  P.paren_group f 1 (fun _ ->
                      let cxt, new_id =
                        P.for_init f @@ fun () ->
                        match finish.expression_desc with
                        | Number _ | Var (Qualified _) ->
                          let cxt = pp_var_assign cxt f id in
                          (expression ~level:1 cxt f for_ident_expression, None)
                        | Var (Id finish_id)
                          when not
                                 (Js_analyzer.var_may_change
                                    ~assignable:!(Domain.DLS.get assignable_key)
                                    finish_id) ->
                          let cxt = pp_var_assign cxt f id in
                          (expression ~level:1 cxt f for_ident_expression, None)
                        | _ ->
                          let cxt = pp_var_assign cxt f id in
                          let cxt =
                            expression ~level:1 cxt f for_ident_expression
                          in
                          comma f;
                          P.space f;
                          let id =
                            Ext_ident.create_tmp
                              ~name:
                                (Ext_ident.derived_name id ~suffix:"_finish")
                              ()
                          in
                          let cxt = Ext_pp_scope.ident cxt f id in
                          P.space f;
                          P.string f L.eq;
                          P.space f;
                          (expression ~level:1 cxt f finish, Some id)
                      in
                      semi f;
                      P.space f;
                      let cxt = Ext_pp_scope.ident cxt f id in
                      P.space f;
                      let right_prec =
                        match direction with
                        | Upto ->
                          let _, _, right = Js_op_util.op_prec Le in
                          P.string f L.le;
                          right
                        | Up ->
                          let _, _, right = Js_op_util.op_prec Lt in
                          P.string f L.lt;
                          right
                        | Downto ->
                          let _, _, right = Js_op_util.op_prec Ge in
                          P.string f L.ge;
                          right
                      in
                      P.space f;
                      let cxt =
                        expression ~level:right_prec cxt f
                          (match new_id with
                          | Some i -> E.var i
                          | None -> finish)
                      in
                      semi f;
                      P.space f;
                      pp_direction f direction;
                      Ext_pp_scope.ident cxt f id)
                in
                P.space f;
                ctx)
          in
          brace_block cxt f s)
    in
    action cxt
  | ForOf (label, id, iterable, s) ->
    P.vgroup f 0 (fun _ ->
        let cxt =
          P.group f 0 (fun _ ->
              let cxt =
                match label with
                | None -> cxt
                | Some label ->
                  P.string f label;
                  P.string f L.colon;
                  P.space f;
                  cxt
              in
              P.string f L.for_;
              P.space f;
              P.paren_group f 1 (fun _ ->
                  P.string f L.let_;
                  P.space f;
                  let cxt = Ext_pp_scope.ident cxt f id in
                  P.space f;
                  P.string f L.of_;
                  P.space f;
                  expression ~level:1 cxt f iterable))
        in
        P.space f;
        brace_block cxt f s)
  | ForAwaitOf (label, id, iterable, s) ->
    P.vgroup f 0 (fun _ ->
        let cxt =
          P.group f 0 (fun _ ->
              let cxt =
                match label with
                | None -> cxt
                | Some label ->
                  P.string f label;
                  P.string f L.colon;
                  P.space f;
                  cxt
              in
              P.string f L.for_;
              P.space f;
              P.string f L.await;
              P.space f;
              P.paren_group f 1 (fun _ ->
                  P.string f L.let_;
                  P.space f;
                  let cxt = Ext_pp_scope.ident cxt f id in
                  P.space f;
                  P.string f L.of_;
                  P.space f;
                  expression ~level:1 cxt f iterable))
        in
        P.space f;
        brace_block cxt f s)
  | Continue label ->
    P.string f L.continue;
    (match label with
    | None -> ()
    | Some label ->
      P.space f;
      P.string f label);
    semi f;
    cxt
  (* P.newline f;  #2642 *)
  | Debugger ->
    debugger_nl f;
    cxt
  | Break label ->
    P.string f L.break;
    (match label with
    | None -> ()
    | Some label ->
      P.space f;
      P.string f label);
    semi f;
    cxt
  | Return e -> (
    match e.expression_desc with
    | Fun {is_method; params; body; env; return_unit; async; directive} ->
      Js_source_map.mark_source_loc f e.source_loc;
      let cxt =
        pp_function ?directive ?source_loc:e.source_loc ~return_unit ~is_method
          ~async ~fn_state:Is_return cxt f params body env
      in
      semi f;
      cxt
    | Undefined _ ->
      Js_source_map.mark_source_loc f e.source_loc;
      P.string f L.return;
      semi f;
      cxt
    | _ ->
      return_sp f;
      (* P.string f "return ";(\* ASI -- when there is a comment*\) *)
      P.group f 0 (fun _ ->
          let cxt = expression ~level:0 cxt f e in
          semi f;
          cxt)
      (* There MUST be a space between the return and its
         argument. A line return will not work *)
    )
  | Int_switch (e, cc, def) ->
    P.string f L.switch;
    P.space f;
    let cxt = P.paren_group f 1 (fun _ -> expression ~level:0 cxt f e) in
    P.space f;
    brace_vgroup_mapped f ?end_loc:source_loc 1 (fun _ ->
        let cxt =
          loop_case_clauses cxt f (fun f i -> P.string f (string_of_int i)) cc
        in
        match def with
        | None -> cxt
        | Some def ->
          P.newline f;
          P.group f 1 (fun _ ->
              if Js_source_map.is_active () then
                Js_source_map.mark_source_loc f (block_first_arm_loc def);
              P.string f L.default;
              P.string f L.colon;
              P.newline f;
              statements false cxt f def))
  | String_switch (e, cc, def) ->
    P.string f L.switch;
    P.space f;
    let cxt = P.paren_group f 1 (fun _ -> expression ~level:0 cxt f e) in
    P.space f;
    brace_vgroup_mapped f ?end_loc:source_loc 1 (fun _ ->
        let pp_as_value f (tag_type : Variant_runtime.tag_type) =
          let e = E.tag_type tag_type in
          ignore @@ expression_desc cxt ~level:0 f e.expression_desc
        in
        let cxt = loop_case_clauses cxt f pp_as_value cc in
        match def with
        | None -> cxt
        | Some def ->
          P.newline f;
          P.group f 1 (fun _ ->
              if Js_source_map.is_active () then
                Js_source_map.mark_source_loc f (block_first_arm_loc def);
              P.string f L.default;
              P.string f L.colon;
              P.newline f;
              statements false cxt f def))
  | Throw e ->
    let e =
      match e.expression_desc with
      | Caml_block (el, _, ((Blk_extension | Blk_record_ext _) as ext)) ->
        {e with expression_desc = exn_block_as_obj ~stack:true el ext}
      | _ -> e
    in
    P.string f L.throw;
    P.space f;
    P.group f 0 (fun _ ->
        let cxt = expression ~level:0 cxt f e in
        semi f;
        cxt)
  (* There must be a space between the return and its
     argument. A line return would not work *)
  | Try (b, ctch, fin) ->
    P.vgroup f 0 (fun _ ->
        P.string f L.try_;
        P.space f;
        let cxt = brace_block cxt f b in
        let cxt =
          match ctch with
          | None -> cxt
          | Some (i, b) ->
            P.string f " catch (";
            let cxt = Ext_pp_scope.ident cxt f i in
            P.string f ") ";
            brace_block cxt f b
        in
        match fin with
        | None -> cxt
        | Some b ->
          P.space f;
          P.string f L.finally;
          P.space f;
          brace_block cxt f b)

and print_directive f directive =
  match directive with
  | None -> ()
  | Some directive ->
    P.newline f;
    P.string f directive;
    P.string f ";";
    P.newline f

and function_body ?directive (cxt : cxt) f ~return_unit (b : J.block) : unit =
  print_directive f directive;
  match b with
  | [] -> ()
  | [s] -> (
    match s.statement_desc with
    | If
        ( bool,
          then_,
          [{statement_desc = Return {expression_desc = Undefined _}}] ) ->
      ignore
        (statement false cxt f {s with statement_desc = If (bool, then_, [])}
          : cxt)
    (* A function whose body is only [return;] prints an empty body, except
       under [-bs-emit-ts]: TypeScript requires a [return] in a function
       whose declared result type is other than [undefined], [void] or
       [any]. *)
    | Return {expression_desc = Undefined _} when not (Js_ts_annot.enabled ())
      ->
      ()
    | Return exp when return_unit ->
      ignore (statement false cxt f (S.exp exp) : cxt)
    | _ -> ignore (statement false cxt f s : cxt))
  | [s; {statement_desc = Return {expression_desc = Undefined _}}] ->
    ignore (statement false cxt f s : cxt)
  | s :: (next :: _ as r) ->
    let cxt = statement false cxt f s in
    mark_after_no_else_if f s next;
    P.newline f;
    function_body cxt f r ~return_unit

and pp_if ?chain ?source_loc cxt f e s1 s2 =
  (* TODO: always brace those statements *)
  let source_map_active = Js_source_map.is_active () in
  P.string f L.if_;
  P.space f;
  let cxt = P.paren_group f 1 (fun _ -> expression ~level:0 cxt f e) in
  P.space f;
  let s1_is_dispatch, then_start, then_end, cxt =
    if not source_map_active then (false, None, None, brace_block cxt f s1)
    else if is_same_dispatch_block source_loc s1 then
      ( true,
        source_loc,
        source_loc,
        brace_block_mapped cxt f ?start_loc:source_loc ?end_loc:source_loc
          ~end_at_start:true s1 )
    else
      let then_start, then_end =
        ensure_ordered_locs
          (block_first_arm_loc ?skip_loc:source_loc s1)
          (block_last_arm_loc s1)
      in
      ( false,
        then_start,
        then_end,
        brace_block_mapped cxt f ?start_loc:then_start ?end_loc:then_end s1 )
  in
  match s2 with
  | [] | [{statement_desc = Block [] | Exp {expression_desc = Var _}}] -> cxt
  | _ -> (
    match unwrap_else_if s2 with
    | Some
        ({statement_desc = If (ne, n1, n2); comment; source_loc = nest_loc} as
         nest) -> (
      if not source_map_active then (
        P.space f;
        P.string f L.else_;
        P.space f;
        statement false cxt f nest)
      else
        match (source_loc, nest_loc) with
        | Some outer_loc, Some nl when outer_loc = nl ->
          let chain =
            match chain with
            | Some c when c.outer_loc = outer_loc -> c
            | _ ->
              let tail_start, tail_end_cnum =
                same_switch_chain_tail outer_loc s2
              in
              {
                outer_loc;
                tail_start;
                tail_end_cnum;
                max_earlier_end = None;
                has_earlier_dispatch = false;
              }
          in
          let chain =
            update_else_if_chain chain ~s1_is_dispatch ~then_start ~then_end
          in
          let cand_start = block_first_arm_loc ~skip_loc:outer_loc n1 in
          let else_loc = pick_same_switch_else_loc chain cand_start in
          Js_source_map.mark_source_loc f else_loc;
          P.space f;
          P.string f L.else_;
          P.space f;
          pp_comment_option f comment;
          Js_source_map.mark_source_loc f nest_loc;
          pp_if ~chain ?source_loc:nest_loc cxt f ne n1 n2
        | _ ->
          let else_loc =
            match nest_loc with
            | Some _ as loc when loc <> source_loc -> loc
            | fallback -> (
              match block_first_arm_loc ?skip_loc:source_loc n1 with
              | Some _ as loc -> loc
              | None -> fallback)
          in
          Js_source_map.mark_source_loc f else_loc;
          P.space f;
          P.string f L.else_;
          P.space f;
          statement false cxt f nest)
    | Some _ -> assert false
    | None ->
      if not source_map_active then (
        P.space f;
        P.string f L.else_;
        P.space f;
        brace_block cxt f s2)
      else if is_same_dispatch_block source_loc s2 then (
        Js_source_map.mark_source_loc f source_loc;
        P.space f;
        P.string f L.else_;
        P.space f;
        brace_block_mapped cxt f ?start_loc:source_loc ?end_loc:source_loc
          ~end_at_start:true s2)
      else
        let else_start, else_end =
          ensure_ordered_locs
            (block_first_arm_loc ?skip_loc:source_loc s2)
            (block_last_arm_loc s2)
        in
        Js_source_map.mark_source_loc f else_start;
        P.space f;
        P.string f L.else_;
        P.space f;
        brace_block_mapped cxt f ?start_loc:else_start ?end_loc:else_end s2)

and brace_block cxt f b =
  (* This one is for '{' *)
  P.brace_vgroup f 1 (fun _ -> statements false cxt f b)

and brace_block_mapped cxt f ?start_loc ?end_loc ?end_at_start b =
  brace_vgroup_mapped f ?start_loc ?end_loc ?end_at_start 1 (fun _ ->
      statements false cxt f b)

(* main entry point *)
and statements top cxt f b =
  let sep = if top then P.at_least_two_lines else P.newline in
  let rec loop cxt = function
    | [] -> cxt
    | [s] -> statement top cxt f s
    | s :: (next :: _ as rest) ->
      let cxt = statement top cxt f s in
      if not top then mark_after_no_else_if f s next;
      sep f;
      loop cxt rest
  in
  loop cxt b

let statements ~assignable top cxt f b =
  let cell = Domain.DLS.get assignable_key in
  let saved = !cell in
  cell := assignable;
  Fun.protect
    ~finally:(fun () -> cell := saved)
    (fun () -> statements top cxt f b)

let string_of_expression (e : J.expression) =
  let buffer = Buffer.create 50 in
  let f = P.from_buffer buffer in
  let (_ : cxt) = expression ~level:0 Ext_pp_scope.empty f e in
  P.flush f ();
  Buffer.contents buffer
