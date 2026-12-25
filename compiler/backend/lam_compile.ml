(* Copyright (C) 2015 - 2016 Bloomberg Finance L.P.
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
module S = Js_stmt_make

let source_map_loc = Js_source_map.source_loc_of_loc

let loc_strictly_encloses (outer : Location.t) (inner : Location.t) =
  inner.loc_start.pos_cnum < inner.loc_end.pos_cnum
  && outer.loc_start.pos_fname = inner.loc_start.pos_fname
  && outer.loc_start.pos_cnum <= inner.loc_start.pos_cnum
  && inner.loc_end.pos_cnum <= outer.loc_end.pos_cnum
  && (outer.loc_start.pos_cnum < inner.loc_start.pos_cnum
     || inner.loc_end.pos_cnum < outer.loc_end.pos_cnum)

let source_map_loc_start (loc : Location.t) =
  match source_map_loc loc with
  | Some l -> Some {l with Location.loc_end = l.loc_start}
  | None -> None

let with_exp_source_loc_opt source_loc (exp : J.expression) =
  match (source_loc, exp.source_loc) with
  | Some _, None -> {exp with source_loc}
  | Some fb, Some ex when loc_strictly_encloses ex fb -> {exp with source_loc}
  | _ -> exp

let with_source_loc loc (exp : J.expression) =
  with_exp_source_loc_opt (source_map_loc loc) exp

let loc_if_valid (loc : Location.t) =
  if Lambda.has_loc loc then Some loc else None

let source_map_body_loc (arm_loc : Lambda.branch_loc) =
  if not (Js_source_map.enabled ()) then None
  else
    match arm_loc with
    | No_branch_loc -> None
    | Branch_loc {pat_loc; body_loc} -> (
      match loc_if_valid body_loc with
      | Some _ as loc -> loc
      | None -> loc_if_valid pat_loc)

let source_map_case_loc (arm_loc : Lambda.branch_loc) =
  if not (Js_source_map.enabled ()) then None
  else
    match arm_loc with
    | No_branch_loc -> None
    | Branch_loc {pat_loc; body_loc} -> (
      match loc_if_valid pat_loc with
      | Some _ as loc -> loc
      | None -> loc_if_valid body_loc)

let rec source_loc_of_lam (lam : Lambda.t) =
  match lam with
  | Lapply {ap_loc} -> Some ap_loc
  | Lprim {loc} | Lfunction {loc} -> Some loc
  | Llet (_, _, arg, body) -> (
    match source_loc_of_lam arg with
    | Some _ as loc -> loc
    | None -> source_loc_of_lam body)
  | Lletrec (_, body) | Lsequence (_, body) -> source_loc_of_lam body
  | Lifthenelse (_, _, _, No_if_locs) -> None
  | Lifthenelse (_, _, _, If_locs {if_loc}) -> loc_if_valid if_loc
  | Lstaticcatch (body, _, _, _) | Ltrywith (body, _, _) | Ltryfinally (body, _)
    ->
    source_loc_of_lam body
  | Lstringswitch (_, _, _, loc) -> loc_if_valid loc
  | Lswitch (_, {sw_loc}) -> loc_if_valid sw_loc
  | Lstaticraise (_, args) -> (
    match args with
    | arg :: _ -> source_loc_of_lam arg
    | [] -> None)
  | Lwhile (_, body)
  | Lfor (_, _, _, _, body)
  | Lfor_of (_, _, body)
  | Lfor_await_of (_, _, body) ->
    source_loc_of_lam body
  | Lassign (_, body) -> source_loc_of_lam body
  | Lvar _ | Lglobal_module _ | Lconst _ | Lbreak | Lcontinue -> None

let with_statement_source_loc source_loc (stmt : J.statement) =
  match source_loc with
  | None -> stmt
  | Some _ ->
    let inner_loc, statement_desc =
      match stmt.statement_desc with
      | Return e ->
        let e' = with_exp_source_loc_opt source_loc e in
        (e'.source_loc, if e' == e then stmt.statement_desc else Return e')
      | Exp ({expression_desc = Bin (Eq, lhs, rhs)} as exp) ->
        let rhs' = with_exp_source_loc_opt source_loc rhs in
        ( rhs'.source_loc,
          if rhs' == rhs then stmt.statement_desc
          else Exp {exp with expression_desc = Bin (Eq, lhs, rhs')} )
      | Exp e ->
        let e' = with_exp_source_loc_opt source_loc e in
        (e'.source_loc, if e' == e then stmt.statement_desc else Exp e')
      | Variable ({value = Some e} as vd) ->
        let e' = with_exp_source_loc_opt source_loc e in
        ( e'.source_loc,
          if e' == e then stmt.statement_desc
          else Variable {vd with value = Some e'} )
      | _ -> (source_loc, stmt.statement_desc)
    in
    let stmt_loc =
      match stmt.source_loc with
      | Some _ -> stmt.source_loc
      | None -> inner_loc
    in
    if statement_desc == stmt.statement_desc && stmt_loc == stmt.source_loc then
      stmt
    else {stmt with statement_desc; source_loc = stmt_loc}

let source_map_loc_of_lam lam =
  if not (Js_source_map.enabled ()) then None
  else
    match source_loc_of_lam lam with
    | Some loc -> loc_if_valid loc
    | None -> None

let with_branch_block_source_loc (arm_loc : Lambda.branch_loc) lam block =
  if not (Js_source_map.enabled ()) then block
  else
    match block with
    | [] -> []
    | stmt :: rest -> (
      let loc =
        match source_map_body_loc arm_loc with
        | Some _ as loc -> loc
        | None -> source_map_loc_of_lam lam
      in
      match loc with
      | None -> block
      | Some _ ->
        let stmt' = with_statement_source_loc loc stmt in
        if stmt' == stmt then block else stmt' :: rest)

let with_branch_output_source_loc (arm_loc : Lambda.branch_loc) lam
    (out : Js_output.t) =
  if not (Js_source_map.enabled ()) then out
  else
    match out.block with
    | _ :: _ ->
      let block = with_branch_block_source_loc arm_loc lam out.block in
      if block == out.block then out else {out with block}
    | [] -> (
      match out.value with
      | None -> out
      | Some exp ->
        let loc =
          match source_map_body_loc arm_loc with
          | Some _ as loc -> loc
          | None -> source_map_loc_of_lam lam
        in
        let exp' = with_exp_source_loc_opt loc exp in
        if exp' == exp then out else {out with value = Some exp'})

let branch_block arm_loc lam out =
  Js_output.output_as_block out |> with_branch_block_source_loc arm_loc lam

let case_source_loc arm_loc lam =
  if not (Js_source_map.enabled ()) then None
  else
    match source_map_case_loc arm_loc with
    | Some _ as loc -> loc
    | None -> source_map_loc_of_lam lam

let plan_case_source_loc (lam, arm_loc) = case_source_loc arm_loc lam

let econd_with_locs if_source_loc then_source_loc else_source_loc e out1 out2 =
  match (if_source_loc, then_source_loc, else_source_loc) with
  | None, None, None -> E.econd e out1 out2
  | _ ->
    E.econd ?source_loc:if_source_loc e
      (with_exp_source_loc_opt then_source_loc out1)
      (with_exp_source_loc_opt else_source_loc out2)

let rec const_block_tag (c : Lambda.structured_constant) =
  match c with
  | Const_block (tag_info, _) -> Some tag_info
  | Const_some inner -> const_block_tag inner
  | _ -> None

let rec is_dups_alias dups (lam : Lambda.t) =
  match lam with
  | Lvar src -> Set_ident.mem src dups
  | Lprim {primitive = Psome | Psome_not_nest; args = [inner]} ->
    is_dups_alias dups inner
  | _ -> false

(* The tag of the block that [lam] builds at the end of a chain of sequences,
   lets, recursive lets and [Psome] / [Psome_not_nest] option wrappers, with
   the expressions evaluated to build it: those before it and its fields.
   Such a chain is the one [Lam_pass_deep_flatten] leaves when it hoists the
   bindings of a spread source out of a record. Both option wrappers preserve
   the block's JS representation when their payload is a known block. The
   block is built by [Pmakeblock], is a constant when its fields are all
   constants (as [transl_record] makes [{...s, next: None}]), or is a shallow
   copy built by [Pduprecord] followed by field assignments and ending in the
   copy's variable (as [transl_record] makes for a partial spread of a record
   with optional fields). *)
let tail_block (lam : Lambda.t) =
  let rec find ~before ~dups (lam : Lambda.t) =
    match lam with
    | Lprim {primitive = Psome | Psome_not_nest; args = [body]} ->
      find ~before ~dups body
    | Llet (_, id, Lprim {primitive = Pduprecord; args}, body) ->
      find ~before:(args @ before) ~dups:(Set_ident.add id dups) body
    | Llet (_, id, rhs, body) when is_dups_alias dups rhs ->
      find ~before ~dups:(Set_ident.add id dups) body
    | Lsequence (Lprim {primitive = Psetfield _; args = [Lvar id; value]}, body)
      when Set_ident.mem id dups ->
      find ~before:(value :: before) ~dups body
    | Lsequence (prefix, body) | Llet (_, _, prefix, body) ->
      find ~before:(prefix :: before) ~dups body
    | Lletrec (bindings, body) ->
      find ~before:(List.map snd bindings @ before) ~dups body
    | Lprim {primitive = Pmakeblock tag_info; args} ->
      Some (tag_info, args @ before)
    | Lconst c -> (
      match const_block_tag c with
      | Some tag_info -> Some (tag_info, before)
      | None -> None)
    | Lvar id when Set_ident.mem id dups ->
      Some (Lambda.blk_record [||] Immutable ~array:false, before)
    | _ -> None
  in
  find ~before:[] ~dups:Set_ident.empty lam

(* Whether evaluating the expressions [evaluated] may read a binding of
   [group]. A function reads none of them when it is built, whatever it refers
   to; any other expression reads one when it refers to it. *)
let reads_any group (evaluated : Lambda.t list) =
  List.exists
    (fun (arg : Lambda.t) ->
      match arg with
      | Lfunction _ -> false
      | _ -> Lam_hit.hit_variables group arg)
    evaluated

(* The tag of the block that [lam] builds after evaluating other expressions,
   when the block or the expressions before it may read one of the recursive
   [all_bindings], as in [let rec r = {...f(), next: r}], whose spread source
   [f()] is evaluated for its side effects first, or in
   [let rec r = {...{let rec s = {next: r}; s}, next: base}], whose source
   reads [r] while it is built. Such a binding is declared as a dummy before
   those expressions run, and the block is copied into it. A bare block is
   compiled into a dummy by the caller already. *)
let block_after_effects ~(all_bindings : (Ident.t * Lambda.t) list)
    (lam : Lambda.t) =
  match tail_block lam with
  | Some (tag_info, evaluated)
    when reads_any (Set_ident.of_list (List.map fst all_bindings)) evaluated ->
    Some tag_info
  | Some _ | None -> None

(* The expressions evaluated to build [lam] that may read a variable while
   they are evaluated: those evaluated to build its block or, for any other
   value, [lam] itself. A function reads none when it is built, so a group of
   functions, the common [let rec], has none to look at. *)
let evaluated_reads (lam : Lambda.t) =
  let evaluated =
    match tail_block lam with
    | Some (_, evaluated) -> evaluated
    | None -> [lam]
  in
  List.filter
    (fun (arg : Lambda.t) ->
      match arg with
      | Lfunction _ -> false
      | _ -> true)
    evaluated

(* The bindings of the recursive group [id_args], listed in the order they are
   built, that a binding built before them reads, as [a] in
   [let rec b = {next: Some(a), f: () => b} and a = {next: None, f: () => b}].
   Such a binding must be declared before that read, so it is built into a
   dummy even when it could be declared directly where it is built. Only the
   bindings built after a binding are looked for in what it reads, and only
   when it evaluates something other than functions, so a group of functions
   costs one walk over its bindings. *)
let read_before_built (id_args : (Ident.t * Lambda.t) list) =
  let rec mark read_before (id_args : (Ident.t * Lambda.t) list) =
    match id_args with
    | [] -> read_before
    | (_, arg) :: later -> (
      match evaluated_reads arg with
      | [] -> mark read_before later
      | evaluated ->
        let read_before =
          List.fold_left
            (fun read_before (id, _) ->
              if List.exists (Lam_hit.hit_variable id) evaluated then
                Set_ident.add id read_before
              else read_before)
            read_before later
        in
        mark read_before later)
  in
  mark Set_ident.empty id_args

let args_either_function_or_const (args : Lambda.t list) =
  List.for_all
    (fun (x : Lambda.t) ->
      match x with
      | Lfunction _ | Lconst _ -> true
      | _ -> false)
    args

(* Whether the callee's arity is known and this call saturates it. The printer
   uses it to decide whether a wrapper around the call may be eta reduced,
   which is only sound for a ReScript value of exactly that arity - never for
   an FFI name, whose wrapper carries argument adaptation. Looked up here
   rather than stamped on the application by an earlier pass. *)
let call_info_of_apply (meta : Lam_stats.t) (appinfo : Lambda.lambda_apply) :
    Js_call_info.t =
  let saturated =
    match
      Lam_arity.extract_arity
        (Lam_arity_analysis.get_arity meta appinfo.ap_func)
    with
    | x :: _ -> x = List.length appinfo.ap_args
    | [] -> false
  in
  if saturated then Js_call_info.ml_full_call else Js_call_info.na_full_call

let change_tail_type_in_try (x : Lam_compile_context.tail_type) :
    Lam_compile_context.tail_type =
  match x with
  | Maybe_tail_is_return (Tail_with_name _) -> Maybe_tail_is_return Tail_in_try
  | Not_tail | Maybe_tail_is_return Tail_in_try -> x

let in_staticcatch (x : Lam_compile_context.tail_type) :
    Lam_compile_context.tail_type =
  match x with
  | Maybe_tail_is_return (Tail_with_name ({in_staticcatch = false} as x)) ->
    Maybe_tail_is_return (Tail_with_name {x with in_staticcatch = true})
  | _ -> x

(* let change_tail_type_in_static
   (x : Lam_compile_context.tail_type)
   : Lam_compile_context.tail_type =
   match x with
   | Maybe_tail_is_return (Tail_with_name ({in_staticcatch=false} as z) ) ->
    Maybe_tail_is_return (Tail_with_name {z with in_staticcatch=true})
   | Maybe_tail_is_return (Tail_with_name {in_staticcatch=true} )
   | Not_tail | Maybe_tail_is_return Tail_in_try
    -> x *)

(* assume outer is [Lstaticcatch] *)
let rec flat_catches (acc : Lam_compile_context.handler list) (x : Lambda.t) :
    Lam_compile_context.handler list * Lambda.t =
  match x with
  | Lstaticcatch (l, (label, bindings), handler, handler_loc)
    when acc = []
         || not
              (Lam_exit_code.has_exit_code handler (fun exit ->
                   List.exists
                     (fun (x : Lam_compile_context.handler) -> x.label = exit)
                     acc)) ->
    (* #1698 should not crush exit code here without checking *)
    flat_catches ({label; handler; handler_loc; bindings} :: acc) l
  | _ -> (acc, x)

let flatten_nested_caches (x : Lambda.t) :
    Lam_compile_context.handler list * Lambda.t =
  flat_catches [] x

let morph_declare_to_assign (cxt : Lam_compile_context.t) k =
  match cxt.continuation with
  | Declare (kind, did) ->
    k {cxt with continuation = Assign did} (Some (kind, did))
  | _ -> k cxt None

let group_apply cases callback =
  List.concat_map
    (fun group -> Ext_list.map_last group callback)
    (Ext_list.stable_group cases (fun (_, lam, _) (_, lam1, _) ->
         Lambda.eq_approx lam lam1))
(* TODO:
    for expression generation,
    name, should_return  is not needed,
    only jmp_table and env needed
*)

type default_case =
  | Default of Lambda.t * Lambda.branch_loc
  | Complete
  | NonComplete

let default_action ~saturated failaction =
  match failaction with
  | None -> Complete
  | Some (x, loc) -> if saturated then Complete else Default (x, loc)

let tag_of_switch_key : _ -> Variant_runtime.tag_type option = function
  | Lambda.Switch_int _ -> None
  | Switch_constructor (Constant {literal} | Block (Tagged {tag = {literal}}))
    ->
    Some (Literal literal)
  | Switch_constructor (Block (Untagged {block_type})) ->
    Some (Payload_shape block_type)

let dispatch_info = function
  | Lambda.Switch_direct -> (Js_dump_lit.tag, [])
  | Switch_variant {Variant_runtime.tag_name; literal_tags} ->
    (Option.value tag_name ~default:Js_dump_lit.tag, literal_tags)

let no_effects_const = lazy true
(* let has_effects_const = lazy false *)

(* We drop the ability of cross-compiling
        the compiler has to be the same running
*)

type initialization = J.block

(* since it's only for alias, there is no arguments,
   we should not inline function definition here, even though
   it is very small
   TODO: add comment here, we should try to add comment for
   cross module inlining

   if we do too agressive inlining here:

   if we inline {!List.length} which will call {!A_list.length},
   then we if we try inline {!A_list.length}, this means if {!A_list}
   is rebuilt, this module should also be rebuilt,

   But if the build system is content-based, suppose {!A_list}
   is changed, cmj files in {!List} is unchnaged, however,
   {!List.length} call {!A_list.length} which is changed, since
   [ocamldep] only detect that we depend on {!List}, it will not
   get re-built, then we are screwed.

   This is okay for stamp based build system.

   Another solution is that we add dependencies in the compiler

   -: we should not do functor application inlining in a
      non-toplevel, it will explode code very quickly
*)

(* Semantic SCC already ran in [Lambda_scc.bind_rec]. JS still wants
   functions before values so dummy / updateDummy init is well-ordered. *)
let functions_before_values (group : (Ident.t * Lambda.t) list) =
  if
    List.for_all
      (fun (_, (x : Lambda.t)) ->
        match x with
        | Lfunction _ -> true
        | _ -> false)
      group
  then group
  else
    List.sort
      (fun (_, lama) (_, lamb) ->
        match ((lama : Lambda.t), (lamb : Lambda.t)) with
        | Lfunction _, Lfunction _ -> 0
        | Lfunction _, _ -> -1
        | _, Lfunction _ -> 1
        | _, _ -> 0)
      group

(* Whether evaluating [e] later, after other code, gives the same value and
   the same effects as evaluating it now: constants, functions, immutable
   local variables and pure operations on them. [assignable] are the local
   variables some [Lassign] assigns; the other code, or a closure it calls,
   may assign them. JS globals ([@val]) and reads of the heap (fields, array
   elements, lengths) may change as well. *)
let rec delay_safe ~assignable (e : J.expression) =
  match e.expression_desc with
  | Undefined _ | Null | Bool _ | Number _ | Str _ | Template_literal _
  | Json_literal _ | Fun _
  | Var (Qualified _) ->
    true
  | Var (Id id) -> not (Js_analyzer.var_may_change ~assignable id)
  | Bin (Eq, _, _) -> false
  | Bin (_, a, b) ->
    Js_analyzer.no_side_effect_expression e
    && delay_safe ~assignable a && delay_safe ~assignable b
  | String_append (a, b) -> delay_safe ~assignable a && delay_safe ~assignable b
  | Js_not a
  | Js_bnot a
  | Typeof a
  | Is_null_or_undefined a
  | Optional_block (a, _) ->
    delay_safe ~assignable a
  | Cond (a, b, c) ->
    delay_safe ~assignable a && delay_safe ~assignable b
    && delay_safe ~assignable c
  | Interpolated_template {values} ->
    List.for_all (delay_safe ~assignable) values
  | Array xs | Caml_block (xs, _, _) -> List.for_all (delay_safe ~assignable) xs
  | Object entries ->
    List.for_all
      (function
        | J.Object_property (_, v) -> delay_safe ~assignable v
        | Record_spread _ | Object_spread _ -> false)
      entries
  | _ -> false

(* Whether evaluating [a] and [b] in the other order can change a value or the
   order of effects: neither is [delay_safe], and one has side effects. A read
   of a property, such as [o.x] or [o[k]], counts as free of side effects, as
   it does in [Js_analyzer], although a getter or a Proxy can see the order. *)
let order_matters ~assignable (a : J.expression) (b : J.expression) =
  not
    (delay_safe ~assignable a || delay_safe ~assignable b
    || Js_analyzer.no_side_effect_expression a
       && Js_analyzer.no_side_effect_expression b)

(* Statements that evaluate [e] now, and the expression that stands for its
   value afterwards. A sequence's leading expressions become statements of
   their own, and the last one gets a temporary unless it is [delay_safe].
   Building an array, block or object literal is pure, so a literal stays in
   place and its elements are evaluated now instead. That also keeps the
   literal visible to translations that look into their arguments, such as
   the rows of a dict literal or a [@variadic] array. So does an
   [Optional_block], which keeps an optional argument known to be present. *)
let rec evaluate_now ?name ~assignable (e : J.expression) :
    J.block * J.expression =
  match e.expression_desc with
  | _ when delay_safe ~assignable e -> ([], e)
  | Seq (a, b) ->
    let rest, b = evaluate_now ?name ~assignable b in
    if Js_analyzer.no_side_effect_expression a then (rest, b)
    else
      ({J.statement_desc = Exp a; comment = None; source_loc = None} :: rest, b)
  | Optional_block (a, identity) ->
    let held, a = evaluate_now ~assignable a in
    (held, {e with expression_desc = Optional_block (a, identity)})
  (* An array literal with spreads, such as the copy [[...xs]] of
     [copy_array_spread], is held whole below: a spread is no value that can be
     held on its own *)
  | Array xs
    when not
           (List.exists
              (fun (x : J.expression) ->
                match x.expression_desc with
                | Spread _ -> true
                | _ -> false)
              xs) ->
    let held, xs = evaluate_all_now ~assignable xs in
    (held, {e with expression_desc = Array xs})
  | Caml_block (xs, mutable_flag, tag) ->
    let held, xs = evaluate_all_now ~assignable xs in
    (held, {e with expression_desc = Caml_block (xs, mutable_flag, tag)})
  | Object entries
    when List.for_all
           (function
             | J.Object_property _ -> true
             | Record_spread _ | Object_spread _ -> false)
           entries ->
    let held, values =
      evaluate_all_now ~assignable
        (List.filter_map
           (function
             | J.Object_property (_, v) -> Some v
             | Record_spread _ | Object_spread _ -> None)
           entries)
    in
    let entries =
      List.map2
        (fun entry v ->
          match entry with
          | J.Object_property (k, _) -> J.Object_property (k, v)
          | Record_spread _ | Object_spread _ -> assert false)
        entries values
    in
    (held, {e with expression_desc = Object entries})
  | _ ->
    let tmp = Ext_ident.create_tmp ?name () in
    ([S.define_variable ~kind:Strict tmp e], E.var tmp)

(* [evaluate_now] on each of [xs], left to right. The elements left in place
   are [delay_safe], so no other element's statements can change them. *)
and evaluate_all_now ~assignable (xs : J.expression list) :
    J.block * J.expression list =
  let blocks, xs = Ext_list.split_map xs (evaluate_now ~assignable) in
  (List.concat blocks, xs)

(* Whether evaluating [e] runs no code: it has no side effects and reads no JS
   property, which may run a getter. A record field counts. *)
let runs_no_code (e : J.expression) =
  Js_analyzer.is_okay_to_duplicate ~property_reads:false e

(* Whether [block] only defines variables as values that run no code, as a
   temporary bound to a record field does *)
let defines_pure_values (block : J.block) =
  List.for_all
    (fun (s : J.statement) ->
      match s.statement_desc with
      | Variable {value = None} -> true
      | Variable {value = Some e} -> runs_no_code e
      | _ -> false)
    block

(* Assembles compiled arguments for a call or a literal that evaluates them
   left to right. Each argument comes with the statements that have to run
   before its value is read. Putting all statements first and then the
   values would move the statements of an argument in front of the values of
   the arguments to its left, so when an argument has statements, every
   argument to its left is evaluated before them with [evaluate_now]. An
   argument that runs no code stays in place when the statements after it
   only define values that run none either, since then neither can change
   the other.

   A value that statements after it can change, such as a spread of a
   literal, is turned into a copy with [copy], given its index among [args],
   before it is held, so the literal still reads it where it stands.

   With [~method_callee:true], the first argument is a JS method read
   [obj.m] being called: the object is held and the property read stays in
   the call, so the call still passes the object as [this]. *)
let sequence_arguments ?(method_callee = false) ?(copy = fun _ value -> value)
    ~assignable (args : (J.block * J.expression) list) :
    J.block * J.expression list =
  let later_statements =
    match args with
    | [] -> false
    | _ :: rest -> Ext_list.exists_fst rest (fun block -> block <> [])
  in
  if not later_statements then (List.concat_map fst args, List.map snd args)
  else
    let last = List.length args - 1 in
    let _, code, values =
      List.fold_right
        (fun (block, value) (i, code, values) ->
          let held, value =
            if code = [] || (runs_no_code value && defines_pure_values code)
            then ([], value)
            else
              let value =
                if defines_pure_values code then value else copy i value
              in
              match value.expression_desc with
              | Static_index (obj, name, pos) when method_callee && i = 0 ->
                let held, obj = evaluate_now ~assignable obj in
                ( held,
                  {value with expression_desc = Static_index (obj, name, pos)}
                )
              | _ -> evaluate_now ~assignable value
          in
          (i - 1, List.append block (List.append held code), value :: values))
        args (last, [], [])
    in
    (code, values)

let set_field_name (fld_info : Lambda.set_field_dbg_info) =
  match fld_info with
  | Fld_record_set name
  | Fld_record_inline_set name
  | Fld_record_extension_set name ->
    name

(* Like [runs_no_code], but also looks into pure operations, literals and reads
   of record fields, whose values other code may change. An index read
   [a[i]] can run code: [Dict.getUnsafe] and other [@get_index] externals
   compile to one on any JS object, where it may run a getter. *)
let rec can_run_code (e : J.expression) =
  match e.expression_desc with
  | Undefined _ | Null | Json_literal _ | Fun _ -> false
  | Array_index _ -> true
  | Static_index (a, _, Some _)
  | Length a
  | Caml_block_tag (a, _)
  | Typeof a
  | Is_null_or_undefined a
  | Js_not a
  | Js_bnot a
  | Optional_block (a, _) ->
    can_run_code a
  | Seq (a, b) | String_append (a, b) -> can_run_code a || can_run_code b
  | Bin (_, a, b) ->
    (not (Js_analyzer.no_side_effect_expression e))
    || can_run_code a || can_run_code b
  | Cond (a, b, c) -> can_run_code a || can_run_code b || can_run_code c
  | Interpolated_template {values} -> List.exists can_run_code values
  | Array xs | Caml_block (xs, _, _) -> List.exists can_run_code xs
  | Object entries ->
    List.exists
      (function
        | J.Object_property (_, v) | Record_spread v -> can_run_code v
        | Object_spread _ -> true)
      entries
  | _ -> not (runs_no_code e)

(* The copy [{...e}] of an object, as [sequence_arguments] makes it of the
   spread of a [Pdict_spread] or a [Pjsx] before later statements that can
   change it. An object or record literal is fresh and needs none. *)
let copy_object (e : J.expression) =
  match e.expression_desc with
  | Object _ | Caml_block _ -> e
  | _ -> E.obj_entries [Object_spread e]

(* The compiled arguments of a [Pdict_has], the dict and the key, prepared for
   [k in d], which evaluates the key first. The dict is evaluated now, with
   [evaluate_now], when the order matters. A key with statements makes
   [sequence_arguments] evaluate the dict before them anyway. Index reads
   count as pure in [order_matters], so [Dict.has(o["x"], o["y"])] keeps
   [o["y"] in o["x"]], where a getter or a Proxy sees the key read first. *)
let hold_dict_has ~assignable (args : (J.block * J.expression) list) =
  match args with
  | [(block, dict); ((_, key) as compiled_key)]
    when order_matters ~assignable dict key ->
    let held, dict = evaluate_now ~assignable dict in
    [(block @ held, dict); compiled_key]
  | _ -> args

(* The copy of the argument at [index] of a [Pjsx] with a props spread. The
   spread comes right after the tag; the later arguments, the props, children
   and key, are no spreads and are not copied. *)
let copy_jsx_spread index (e : J.expression) =
  if index = 1 then copy_object e else e

(* The elements a part of a [Parray_spread] stands for. A part that is an array
   literal is a group of elements, or a spread that needs no copy; any other
   part is a spread. *)
let array_spread_elements (part : J.expression) =
  match part.expression_desc with
  | Array elements -> elements
  | _ -> [{part with expression_desc = Spread part}]

(* A part of a [Parray_spread], as [sequence_arguments] copies it before later
   statements that can change it: a spread becomes the array literal [[...xs]] *)
let copy_array_spread (e : J.expression) =
  match e.expression_desc with
  | Array _ -> e
  | _ -> E.array (array_spread_elements e)

(* Whether the parts of a [Parray_spread] have to become an array literal with
   the spreads in it, [[...xs, f(x)]], rather than a [Primitive_array.spread]
   call, which reads the spreads only after all parts are evaluated: a later
   part's value can run code that changes a spread before it. [parts] are the
   values [sequence_arguments] leaves in the literal, after the statements it
   puts in front of it. *)
let spreads_in_place (parts : J.expression list) =
  let _, in_place =
    List.fold_right
      (fun (value : J.expression) (later_value, in_place) ->
        let spread =
          match value.expression_desc with
          | Array _ -> false
          | _ -> true
        in
        (later_value || can_run_code value, in_place || (spread && later_value)))
      parts (false, false)
  in
  in_place

(* A binding compiles to a declaration statement, so a branch that starts with
   one is never a plain value. The exception is a record spread, which
   [try_compile_record_spread] can turn into an object literal. *)
let starts_with_binding (lam : Lambda.t) =
  match lam with
  | Llet (_, _, Lprim {primitive = Pduprecord}, _) -> false
  | Llet _ | Lletrec (_ :: _, _) -> true
  | _ -> false

let compile output_prefix =
  (* When compiling a read from another module, a nested source path like
     Other.A.B.make reaches this point as nested module-field reads:

       Pfield "make" (Pfield "B" (Pfield "A" (Lglobal_module Other)))

     Every nested [make] is also exported under a flat name (see
     [Translmod.implementation]), so it is read as Other.A$B$make rather
     than through the module objects. The same holds below a local bound to
     the awaited module, [let d = await import(Other)]. Other reads query
     only the first field, "A", and emit the remaining fields as JS property
     access. *)
  let rec extract_field_path awaited_units segments primitive args =
    match (primitive, args) with
    | Lambda.Pfield (_, Fld_module {name}), [Lambda.Lprim {primitive; args; _}]
      ->
      extract_field_path awaited_units (name :: segments) primitive args
    | Lambda.Pfield (_, Fld_module {name}), [Lambda.Lglobal_module id] ->
      Some (E.ml_var_dot id, name :: segments)
    | Lambda.Pfield (_, Fld_module {name}), [Lambda.Lvar id]
      when Set_ident.mem id awaited_units ->
      Some (E.dot (E.var id), name :: segments)
    | _ -> None
  in
  let flat_make_field (lambda_cxt : Lam_compile_context.t) primitive args =
    match
      extract_field_path lambda_cxt.meta.awaited_units [] primitive args
    with
    | Some (read, segments) ->
      Translmod.flat_make_name segments |> Option.map read
    | None -> None
  in
  let rec compile_external_field (* Like [List.empty]*)
      (lamba_cxt : Lam_compile_context.t) (id : Ident.t) name : Js_output.t =
    match Lam_compile_env.query_external_id_info id name with
    | {persistent_closed_lambda = Some lam} when Lam_util.not_function lam ->
      compile_lambda lamba_cxt lam
    | _ ->
      Js_output.output_of_expression lamba_cxt.continuation
        ~no_effects:no_effects_const (E.ml_var_dot id name)
  (* TODO: how nested module call would behave,
     In the future, we should keep in track  of if
     it is fully applied from [Lapply]
     Seems that the module dependency is tricky..
     should we depend on [Pervasives] or not?

     we can not do this correctly for the return value,
     however we can inline the definition in Pervasives
     TODO:
     [Pervasives.print_endline]
     [Pervasives.prerr_endline]
     @param id external module id
     @param number the index of the external function
     @param env typing environment
     @param args arguments
  *)
  (* This can not happen since this id should be already consulted by type checker
            Worst case
      {[
        E.array_index_by_int m pos
      ]}
  *)

  (* when module is passed as an argument - unpack to an array
      for the function, generative module or functor can be a function,
      however it can not be global -- global can only module
  *)
  and compile_external_field_apply (appinfo : Lambda.lambda_apply)
      (module_id : Ident.t) (field_name : string)
      (lambda_cxt : Lam_compile_context.t) : Js_output.t =
    (* A call that the alias pass did not inline is compiled as a call *)
    let args_code, args = compile_arguments lambda_cxt appinfo.ap_args in
    let fn = E.ml_var_dot module_id field_name in
    let expression =
      E.call ~info:(call_info_of_apply lambda_cxt.meta appinfo) fn args
    in
    let expression = with_source_loc appinfo.ap_loc expression in
    Js_output.output_of_block_and_expression lambda_cxt.continuation args_code
      expression
  (*
    The second return value holds declarations, such as [dummy_obj]
   placeholders, that are emitted before the bindings

   Invariant:  jmp_table can not across function boundary,
       here we share env

*)
  and compile_recursive_let ~all_bindings (cxt : Lam_compile_context.t)
      (id : Ident.t) (arg : Lambda.t) : Js_output.t * initialization =
    match arg with
    | Lfunction
        {
          params;
          body;
          attr = {return_unit; async; one_unit_arg; directive};
          loc;
        } ->
      (* TODO: Think about recursive value
         {[
           let rec v = ref (fun _ ...
                           )
         ]}
          [Alias] may not be exact
      *)
      let params = if one_unit_arg then [] else params in
      let ret : Lam_compile_context.return_label =
        {
          id;
          params;
          immutable_mask = Array.make (List.length params) true;
          new_params = Map_ident.empty;
          triggered = false;
        }
      in
      let output =
        compile_lambda
          {
            cxt with
            continuation =
              EffectCall
                (Maybe_tail_is_return
                   (Tail_with_name {label = Some ret; in_staticcatch = false}));
            jmp_table = Lam_compile_context.empty_handler_map;
            switch_depth = 0;
            loop_stack = [];
          }
          body
      in
      let result =
        if ret.triggered then
          let body_block = Js_output.output_as_block output in
          E.ocaml_fun
          (* TODO:  save computation of length several times
             Here we always create [ocaml_fun],
             it will be renamed into [method]
             when it is detected by a primitive
          *)
            ~return_unit ~async ~one_unit_arg ?directive
            ~immutable_mask:ret.immutable_mask
            (List.map
               (fun x ->
                 match Map_ident.find_opt x ret.new_params with
                 | Some y -> y
                 | None -> x)
               params)
            [
              S.while_ E.true_
                (Map_ident.fold
                   (fun old new_param acc ->
                     S.define_variable ~kind:Alias old (E.var new_param) :: acc)
                   ret.new_params body_block);
            ]
        else
          (* TODO:  save computation of length several times *)
          E.ocaml_fun params
            (Js_output.output_as_block output)
            ~return_unit ~async ~one_unit_arg ?directive
      in
      let result = with_source_loc loc result in
      ( Js_output.output_of_expression
          (Declare (Alias, id))
          result
          ~no_effects:(lazy (Lam_analysis.no_side_effects arg)),
        [] )
    | Lprim {primitive = Pmakeblock _; args}
      when args_either_function_or_const args ->
      (compile_lambda {cxt with continuation = Declare (Alias, id)} arg, [])
    (* case of lazy blocks, treat it as usual *)
    | Lprim
        {
          primitive =
            Pmakeblock
              (( Blk_record _
               | Blk_constructor {num_nonconst = 1}
               | Blk_record_inlined {num_nonconst = 1} ) as tag_info);
          args = ls;
        }
      when List.for_all
             (fun (x : Lambda.t) ->
               match x with
               | Lvar pid ->
                 Ident.same pid id
                 || not
                    @@ List.exists
                         (fun (other, _) -> Ident.same other pid)
                         all_bindings
               | Lconst _ -> true
               | _ -> false)
             ls ->
      (* capture cases like for {!Queue}
         {[let rec cell = { content = x; next = cell} ]}
         #1716: be careful not to optimize such cases:
         {[ let rec a = { b} and b = { a} ]} they are indeed captured
         and need to be declared first
         TODO: this should be inlined based on tag info
      *)
      ( Js_output.make
          (S.define_variable ~kind:Variable id (E.dummy_obj tag_info)
          :: List.mapi
               (fun i (x : Lambda.t) ->
                 S.exp
                   (Js_of_lam_block.set_field
                      (match tag_info with
                      | Blk_record {fields = xs} -> Fld_record_set (fst xs.(i))
                      | Blk_record_inlined xs ->
                        Fld_record_inline_set (fst xs.fields.(i))
                      | Blk_constructor p -> (
                        let is_cons = p.name = Literals.cons in
                        match (is_cons, i) with
                        | true, 0 -> Fld_record_inline_set Literals.hd
                        | true, 1 -> Fld_record_inline_set Literals.tl
                        | _, _ -> Fld_record_inline_set ("_" ^ string_of_int i))
                      | _ -> assert false)
                      (E.var id) (Int32.of_int i)
                      (match x with
                      | Lvar lid -> E.var lid
                      | Lconst x -> Lam_compile_const.translate x
                      | _ -> assert false)))
               ls),
        [] )
    | Lprim {primitive = Pmakeblock tag_info} ->
      (* Lconst should not appear here if we do [scc]
         optimization, since it's faked recursive value,
         however it would affect scope issues, we have to declare it first
      *)
      compile_into_dummy cxt id tag_info arg
    | _ -> (
      (* pathological case:
          fail to capture taill call?
         {[ let rec a =
              if  g > 30 then .. fun () -> a ()
         ]}

          Neither  below is not allowed in ocaml:
         {[
           let rec v =
             if sum 0 10 > 20 then
               1::v
             else 2:: v
         ]}
         {[
           let rec v =
             if sum 0 10 > 20 then
               fun _ -> print_endline "hi"; v ()
             else
               fun _-> print_endline "hey"; v ()
         ]}
      *)
      match block_after_effects ~all_bindings arg with
      | Some tag_info -> compile_into_dummy cxt id tag_info arg
      | None ->
        (compile_lambda {cxt with continuation = Declare (Alias, id)} arg, []))
  (* [id] is declared as a dummy object, which the block [arg] evaluates to is
     copied into *)
  and compile_into_dummy cxt id tag_info arg =
    match compile_lambda {cxt with continuation = NeedValue Not_tail} arg with
    | {block = b; value = Some v} ->
      (* TODO: check recursive value ..
          could be improved for simple cases
      *)
      ( Js_output.make
          (List.append b
             [
               S.exp
                 (E.runtime_call Primitive_modules.object_ "updateDummy"
                    [E.var id; v]);
             ]),
        [S.define_variable ~kind:Variable id (E.dummy_obj tag_info)] )
    | _ -> assert false
  and compile_recursive_lets_aux cxt (id_args : (Ident.t * Lambda.t) list) :
      Js_output.t =
    (* #1716 *)
    let read_before = read_before_built id_args in
    let output_code, ids =
      List.fold_right
        (fun (ident, arg) (acc, ids) ->
          (* A binding read before it is built that builds no block, such as
             an array, cannot be a dummy and is declared where it is built *)
          let code, declare_ids =
            match tail_block arg with
            | Some (tag_info, _) when Set_ident.mem ident read_before ->
              compile_into_dummy cxt ident tag_info arg
            | Some _ | None ->
              compile_recursive_let ~all_bindings:id_args cxt ident arg
          in
          (Js_output.append_output code acc, List.append declare_ids ids))
        id_args (Js_output.dummy, [])
    in
    match ids with
    | [] -> output_code
    | _ -> Js_output.append_output (Js_output.make ids) output_code
  and compile_recursive_lets cxt id_args : Js_output.t =
    match id_args with
    | [] -> Js_output.dummy
    | _ -> compile_recursive_lets_aux cxt (functions_before_values id_args)
  and compile_general_cases :
      'a.
      make_exp:('a -> J.expression) ->
      eq_exp:
        ('a option -> J.expression -> 'a option -> J.expression -> J.expression) ->
      cxt:Lam_compile_context.t ->
      switch:
        (?source_loc:Location.t ->
        ?default:J.block ->
        ?declaration:Lambda.let_kind * Ident.t ->
        _ ->
        ('a * J.case_clause) list ->
        J.statement) ->
      switch_exp:J.expression ->
      sw_loc:Location.t ->
      default:default_case ->
      ('a * Lambda.t * Lambda.branch_loc) list ->
      J.block =
   fun (type a) ~(make_exp : a -> J.expression)
       ~(eq_exp :
          a option -> J.expression -> a option -> J.expression -> J.expression)
       ~(cxt : Lam_compile_context.t)
       ~(switch :
          ?source_loc:Location.t ->
          ?default:J.block ->
          ?declaration:Lambda.let_kind * Ident.t ->
          _ ->
          (a * J.case_clause) list ->
          J.statement) ~(switch_exp : J.expression) ~(sw_loc : Location.t)
       ~(default : default_case)
       (cases : (a * Lambda.t * Lambda.branch_loc) list) ->
    let sw_source_loc = source_map_loc sw_loc in
    let output_default cxt = function
      | Default (lam, arm_loc) ->
        branch_block arm_loc lam (compile_lambda cxt lam)
      | Complete | NonComplete -> []
    in
    match (cases, default) with
    | [], Default _ -> output_default cxt default
    | [], (Complete | NonComplete) -> []
    | [(_, lam, arm_loc)], Complete ->
      (* To take advantage of such optimizations,
          when we generate code using switch,
          we should always have a default,
          otherwise the compiler engine would think that
          it's also complete
      *)
      branch_block arm_loc lam (compile_lambda cxt lam)
    | [(id, lam, arm_loc)], NonComplete ->
      morph_declare_to_assign cxt (fun cxt define ->
          [
            S.if_ ?source_loc:sw_source_loc ?declaration:define
              (eq_exp None switch_exp (Some id) (make_exp id))
              (branch_block arm_loc lam (compile_lambda cxt lam));
          ])
    | [(id, lam, arm_loc)], Default (x, x_loc)
    | [(id, lam, arm_loc); (_, x, x_loc)], Complete ->
      morph_declare_to_assign cxt (fun cxt define ->
          let else_block = branch_block x_loc x (compile_lambda cxt x) in
          let then_block = branch_block arm_loc lam (compile_lambda cxt lam) in
          [
            S.if_ ?source_loc:sw_source_loc ?declaration:define
              (eq_exp None switch_exp (Some id) (make_exp id))
              then_block ~else_:else_block;
          ])
    | _, _ ->
      (* TODO: this is not relevant to switch case
          however, in a subset of switch-case if we can analysis
          its branch are the same, we can propogate which
          might encourage better inlining strategey
          ---
          TODO: grouping can be delayed untile JS IR

          see #2413
          In general, we know it is last call,
          there is no need to print [break];
          But we need make sure the last call lambda does not
          have `(exit ..)` due to we pass should_return from Lstaticcath downwards
          Since this is a rough approximation, some `(exit ..)` does not destroy
          last call property, we use exiting should_break to improve preciseness
          (and it indeed help catch
         - tailcall or not does not matter, if it is the tailcall
            break still should not be printed (it will be continuned)
           TOOD: disabled temporarily since it's not perfect yet *)
      morph_declare_to_assign cxt (fun cxt declaration ->
          (* Exclude cases that are the same as the default if the default is defined *)
          let cases =
            match default with
            | Default (lam, _) ->
              List.filter
                (fun (_, lam1, _) -> not (Lambda.eq_approx lam lam1))
                cases
            | _ -> cases
          in
          let switch_cxt = Lam_compile_context.enter_switch cxt in
          let default =
            match output_default switch_cxt default with
            | [] -> None
            | statements -> Some statements
          in
          let body =
            group_apply cases (fun last (switch_case, lam, arm_loc) ->
                if last then
                  (* merge and shared *)
                  let switch_body, should_break =
                    Js_output.to_break_block (compile_lambda switch_cxt lam)
                  in
                  let switch_body =
                    with_branch_block_source_loc arm_loc lam switch_body
                  in
                  let should_break =
                    if
                      not
                      @@ Lam_compile_context.continuation_is_return
                           cxt.continuation
                    then should_break
                    else should_break && Lam_exit_code.has_exit lam
                  in
                  ( switch_case,
                    J.
                      {
                        switch_body;
                        should_break;
                        comment = None;
                        source_loc = case_source_loc arm_loc lam;
                      } )
                else
                  ( switch_case,
                    {
                      switch_body = [];
                      should_break = false;
                      comment = None;
                      source_loc = case_source_loc arm_loc lam;
                    } ))
            (* TODO: we should also group default *)
            (* The last clause does not need [break]
                common break through, *)
          in

          [
            switch ?source_loc:sw_source_loc ?default ?declaration switch_exp
              body;
          ])
  and use_compile_literal_cases table =
    List.fold_right
      (fun (key, lam, arm_loc) acc ->
        match (tag_of_switch_key key, acc) with
        | Some tag_type, Some string_table ->
          Some ((tag_type, lam, arm_loc) :: string_table)
        | _, _ -> None)
      table (Some [])
  and compile_cases ~cxt ~(switch_exp : E.t) ?(sw_loc = Location.none)
      ?(default = NonComplete) cases : initialization =
    match use_compile_literal_cases cases with
    | Some string_cases ->
      compile_string_cases ~cxt ~switch_exp ~sw_loc ~default string_cases
    | None ->
      cases
      |> compile_general_cases
           ~make_exp:(function
             | Lambda.Switch_int i -> E.small_int i
             | Switch_constructor _ -> assert false)
           ~eq_exp:(fun _ x _ y -> E.int_equal x y)
           ~cxt
           ~switch:(fun ?source_loc ?default ?declaration e clauses ->
             S.int_switch ?source_loc ?default ?declaration e
               (List.map
                  (fun (key, clause) ->
                    match key with
                    | Lambda.Switch_int i -> (i, clause)
                    | Switch_constructor _ -> assert false)
                  clauses))
           ~switch_exp ~sw_loc ~default
  and compile_switch (switch_arg : Lambda.t) (sw : Lambda.lambda_switch)
      (lambda_cxt : Lam_compile_context.t) =
    (* TODO: if default is None, we can do some optimizations
        Use switch vs if/then/else

        TODO: switch based optimiztion - hash, group, or using array,
              also if last statement is throw -- should we drop remaining
              statement?
    *)
    let ({
           sw_consts_full;
           sw_consts;
           sw_blocks_full;
           sw_blocks;
           sw_failaction;
           sw_dispatch;
           sw_loc;
         }
          : Lambda.lambda_switch) =
      sw
    in
    let sw_source_loc = source_map_loc sw_loc in
    let sw_num_default =
      default_action ~saturated:sw_consts_full sw_failaction
    in
    let sw_blocks_default =
      default_action ~saturated:sw_blocks_full sw_failaction
    in
    let tag_name, literal_cases = dispatch_info sw_dispatch in
    let payload_only = sw_consts_full && sw_consts = [] in
    let compile_whole (cxt : Lam_compile_context.t) =
      match
        compile_lambda {cxt with continuation = NeedValue Not_tail} switch_arg
      with
      | {value = None; _} -> assert false
      | {block; value = Some e} -> (
        (* [e] is used more than once *)
        let with_variable dispatch =
          match e.expression_desc with
          | J.Var _ -> dispatch e
          | _ ->
            let v = Ext_ident.create_tmp () in
            S.define_variable ~kind:Variable v e :: dispatch (E.var v)
        in
        block
        @
        match Lambda.untagged_plan sw with
        | Some plan ->
          let compile e =
            compile_untagged_plan ~cxt ~switch_exp:e ~sw_loc
              ~fallback:sw_failaction plan
          in
          if payload_only then compile e else with_variable compile
        | None ->
          if payload_only then
            compile_cases ~cxt ~switch_exp:(E.tag ~name:tag_name e) ~sw_loc
              ~default:sw_blocks_default sw_blocks
          else if sw_blocks_full && sw_blocks = [] then
            compile_cases ~cxt ~switch_exp:e ~sw_loc ~default:sw_num_default
              sw_consts
          else
            with_variable (fun e ->
                [
                  S.if_ ?source_loc:sw_source_loc
                    (E.is_int_tag ~literal_tags:literal_cases e)
                    (compile_cases ~cxt ~switch_exp:e ~sw_loc
                       ~default:sw_num_default sw_consts)
                    ~else_:
                      (compile_cases ~cxt ~switch_exp:(E.tag ~name:tag_name e)
                         ~sw_loc ~default:sw_blocks_default sw_blocks);
                ]))
    in
    match lambda_cxt.continuation with
    (* Needs declare first *)
    | NeedValue _ ->
      (* Necessary since switch is a statement, we need they return
         the same value for different branches -- can be optmized
         when branches are minimial (less than 2)
      *)
      let v = Ext_ident.create_tmp () in
      Js_output.make
        (S.declare_variable ~kind:Variable v
        :: compile_whole {lambda_cxt with continuation = Assign v})
        ~value:(E.var v)
    | Declare (kind, id) ->
      Js_output.make
        (S.declare_variable ~kind id
        :: compile_whole {lambda_cxt with continuation = Assign id})
    | EffectCall _ | Assign _ -> Js_output.make (compile_whole lambda_cxt)
  and compile_string_cases ~cxt ~switch_exp ~sw_loc ~default cases :
      initialization =
    cases
    |> compile_general_cases ~make_exp:E.tag_type
         ~eq_exp:(fun _ x _ y -> E.string_equal x y)
         ~cxt
         ~switch:(fun ?source_loc ?default ?declaration e clauses ->
           S.string_switch ?source_loc ?default ?declaration e clauses)
         ~switch_exp ~sw_loc ~default
  and compile_untagged_plan ~(cxt : Lam_compile_context.t) ~switch_exp ~sw_loc
      ~fallback (plan : (Lambda.t * Lambda.branch_loc) Untagged_dispatch.tree) :
      J.block =
    (* Prints the plan: each node is one statement. A body in a [switch]
       statement is compiled in a [switch] context, a body of an [if] is
       not *)
    let sw_source_loc = source_map_loc sw_loc in
    let e = switch_exp in
    let rec test_exp : Untagged_dispatch.test -> J.expression = function
      | Equals literal -> E.string_equal e (E.tag_type (Literal literal))
      | Typeof block_type -> (
        match Variant_runtime.typeof_name block_type with
        | Some name -> E.string_equal (E.typeof e) (E.str name)
        | None -> assert false)
      | Instance Array -> E.is_array e
      | Instance (Class {name}) ->
        E.instanceof e
          (Lam_compile_external_call.class_constructor ~loc:sw_loc name)
      | Not_null -> E.not (E.is_null e)
      | Not test -> E.not (test_exp test)
      | And (test1, test2) -> E.and_ (test_exp test1) (test_exp test2)
      | Or (test1, test2) -> E.or_ (test_exp test1) (test_exp test2)
    in
    let output_block cxt (lam, arm_loc) =
      branch_block arm_loc lam (compile_lambda cxt lam)
    in
    (* The default action is compiled once and shared by every path to it *)
    let fallback_blocks = ref [] in
    let fallback_block (cxt : Lam_compile_context.t) =
      let in_switch = cxt.switch_depth > 0 in
      match List.assoc_opt in_switch !fallback_blocks with
      | Some block -> block
      | None ->
        let block =
          match fallback with
          | Some arm -> output_block cxt arm
          | None -> assert false
        in
        fallback_blocks := (in_switch, block) :: !fallback_blocks;
        block
    in
    let rec emit ~cxt
        (tree : (Lambda.t * Lambda.branch_loc) Untagged_dispatch.tree) : J.block
        =
      match tree with
      | Run arm -> output_block cxt arm
      | Fallback -> fallback_block cxt
      | Skip -> []
      | If (test, then_, else_) ->
        (* Bodies are compiled in the order they are printed, which numbers
           loop labels top to bottom *)
        let then_ = emit ~cxt then_ in
        let else_ = emit ~cxt else_ in
        [S.if_ ?source_loc:sw_source_loc (test_exp test) then_ ~else_]
      | Block tree -> [S.block (emit ~cxt tree)]
      | Switch_value (clauses, default) ->
        let cxt = Lam_compile_context.enter_switch cxt in
        let default =
          match emit ~cxt default with
          | [] -> None
          | statements -> Some statements
        in
        let clauses =
          List.map
            (fun (literal, clause) ->
              (Variant_runtime.Literal literal, emit_clause ~cxt clause))
            clauses
        in
        [S.string_switch ?source_loc:sw_source_loc ?default e clauses]
      | Switch_typeof ([(block_type, (Body _ as clause))], default) ->
        (* One kind is an [if], so its bodies are not in a [switch] *)
        let clause = emit_clause ~cxt clause in
        let default = emit ~cxt default in
        [
          S.if_ ?source_loc:sw_source_loc
            (test_exp (Typeof block_type))
            clause.switch_body ~else_:default;
        ]
      | Switch_typeof (clauses, default) ->
        let cxt = Lam_compile_context.enter_switch cxt in
        let default = emit ~cxt default in
        let clauses =
          List.map
            (fun (block_type, clause) ->
              (Variant_runtime.Payload_shape block_type, emit_clause ~cxt clause))
            clauses
        in
        [
          S.string_switch ?source_loc:sw_source_loc ~default (E.typeof e) clauses;
        ]
    and emit_clause ~cxt
        (clause : (Lambda.t * Lambda.branch_loc) Untagged_dispatch.clause) :
        J.case_clause =
      match clause with
      | Falls_through arm ->
        {
          switch_body = [];
          should_break = false;
          comment = None;
          source_loc = Option.bind arm plan_case_source_loc;
        }
      | Body (Run (lam, arm_loc)) ->
        let switch_body, should_break =
          Js_output.to_break_block (compile_lambda cxt lam)
        in
        let should_break =
          if not (Lam_compile_context.continuation_is_return cxt.continuation)
          then should_break
          else should_break && Lam_exit_code.has_exit lam
        in
        {
          switch_body = with_branch_block_source_loc arm_loc lam switch_body;
          should_break;
          comment = None;
          source_loc = case_source_loc arm_loc lam;
        }
      | Body Fallback ->
        let block = fallback_block cxt in
        {
          switch_body = block;
          should_break = not (S.block_last_is_return_throw_or_continue block);
          comment = None;
          source_loc = Option.bind fallback plan_case_source_loc;
        }
      | Body (Skip | If _ | Block _ | Switch_value _ | Switch_typeof _) ->
        assert false
    in
    emit ~cxt plan
  and compile_stringswitch l cases default sw_loc
      (lambda_cxt : Lam_compile_context.t) =
    (* TODO might better optimization according to the number of cases
        Be careful: we should avoid multiple evaluation of l,
        The [gen] can be elimiated when number of [cases] is less than 3
    *)
    let cases =
      cases
      |> List.map (fun (s, l, arm_loc) ->
          (Variant_runtime.Literal (String s), l, arm_loc))
    in
    match
      compile_lambda {lambda_cxt with continuation = NeedValue Not_tail} l
    with
    | {value = None} -> assert false
    | {block; value = Some e} -> (
      (* when should_return is true -- it's passed down
         otherwise it's ok *)
      let default =
        match default with
        | Some (x, arm_loc) -> Default (x, arm_loc)
        | None -> Complete
      in
      match lambda_cxt.continuation with
      (* TODO: can be avoided when cases are less than 3 *)
      | NeedValue _ ->
        let v = Ext_ident.create_tmp () in
        Js_output.make
          (List.append block
             (compile_string_cases
                ~cxt:{lambda_cxt with continuation = Declare (Variable, v)}
                ~switch_exp:e ~sw_loc ~default cases))
          ~value:(E.var v)
      | _ ->
        Js_output.make
          (List.append block
             (compile_string_cases ~cxt:lambda_cxt ~switch_exp:e ~sw_loc
                ~default cases)))
  (*
         This should be optimized in lambda layer
         (let (match/1038 = (apply g/1027 x/1028))
         (catch
         (stringswitch match/1038
         case "aabb": 0
         case "bbc": 1
         default: (exit 1))
         with (1) 2))
      *)
  and compile_staticraise i (largs : Lambda.t list)
      (lambda_cxt : Lam_compile_context.t) =
    (* [i] is the jump table, [largs] is the arguments passed to [Lstaticcatch]*)
    match Lam_compile_context.find_exn lambda_cxt i with
    | {exit_id; bindings; order_id} ->
      List.fold_right2
        (fun (larg : Lambda.t) bind acc ->
          let new_output =
            match larg with
            | Lvar id -> Js_output.make [S.assign bind (E.var id)]
            | _ ->
              (* TODO: should be Assign -- Assign is an optimization *)
              compile_lambda {lambda_cxt with continuation = Assign bind} larg
          in
          Js_output.append_output new_output acc)
        largs bindings
        (Js_output.make
           (if order_id >= 0 then [S.assign exit_id (E.small_int order_id)]
            else []))
  (* Invariant: exit_code can not be reused
      (catch l with (32)
      (handler))
      32 should not be used in another catch
      Invariant:
      This is true in current ocaml compiler
      currently exit only appears in should_return position relative to staticcatch
      if not we should use ``javascript break`` or ``continue``
     if exit_code_id == code
       handler -- ids are not useful, since
       when compiling `largs` we will do the binding there
     - when exit_code is undefined internally,
         it should PRESERVE  ``tail`` property
     - if it uses `staticraise` only once
         or handler is minimal, we can inline
     - always inline also seems to be ok, but it might bloat the code
     - another common scenario is that we have nested catch
         (catch (catch (catch ..))
       checkout example {!Digest.file}, you can not inline handler there,
       we can spot such patten and use finally there?
     {[
       let file filename =
         let ic = open_in_bin filename in
         match channel ic (-1) with
         | d -> close_in ic; d
         | exception e -> close_in ic; raise e

     ]}
  *)
  and compile_staticcatch (lam : Lambda.t) (lambda_cxt : Lam_compile_context.t)
      =
    let code_table, body = flatten_nested_caches lam in
    let exit_id = Ext_ident.create_tmp ~name:"exit" () in
    match (lambda_cxt.continuation, code_table) with
    | ( EffectCall
          (Maybe_tail_is_return (Tail_with_name {in_staticcatch = false}) as
           tail_type),
        [code_table] )
    (* tail position and only one exit code *)
      when Lam_compile_context.no_static_raise_in_handler code_table ->
      let jmp_table, (handler, handler_loc) =
        Lam_compile_context.add_pseudo_jmp lambda_cxt.jmp_table exit_id
          code_table
      in
      let new_cxt =
        {
          lambda_cxt with
          jmp_table;
          continuation = EffectCall (in_staticcatch tail_type);
        }
      in

      let lbody = compile_lambda new_cxt body in
      let declares =
        List.map
          (fun x -> S.declare_variable ~kind:Variable x)
          code_table.bindings
      in
      let handler_output =
        let out = compile_lambda lambda_cxt handler in
        let block =
          with_branch_block_source_loc handler_loc handler
            (Js_output.output_as_block out)
        in
        Js_output.make block ~output_finished:out.output_finished
      in
      Js_output.append_output (Js_output.make declares)
        (Js_output.append_output lbody handler_output)
    | _ -> (
      let exit_expr = E.var exit_id in
      let jmp_table, handlers =
        Lam_compile_context.add_jmps lambda_cxt.jmp_table exit_id code_table
      in
      let handlers =
        List.map
          (fun (i, handler, handler_loc) ->
            (Lambda.Switch_int i, handler, handler_loc))
          handlers
      in

      (* Declaration First, body and handler have the same value *)
      let declares =
        S.define_variable ~kind:Variable exit_id E.zero_int_literal
        (* we should always make it zero here, since [zero] is reserved in our mapping*)
        :: List.concat_map
             (fun ({bindings} : Lam_compile_context.handler) ->
               List.map (fun x -> S.declare_variable ~kind:Variable x) bindings)
             code_table
      in
      match lambda_cxt.continuation with
      (* could be optimized when cases are less than 3 *)
      | NeedValue _ ->
        let v = Ext_ident.create_tmp () in
        let new_cxt = {lambda_cxt with jmp_table; continuation = Assign v} in
        let lbody = compile_lambda new_cxt body in
        Js_output.append_output
          (Js_output.make (S.declare_variable ~kind:Variable v :: declares))
          (Js_output.append_output lbody
             (Js_output.make
                (compile_cases ~cxt:new_cxt ~switch_exp:exit_expr handlers)
                ~value:(E.var v)))
      | Declare (kind, id) (* declare first this we will do branching*) ->
        let declares = S.declare_variable ~kind id :: declares in
        let new_cxt = {lambda_cxt with jmp_table; continuation = Assign id} in
        let lbody = compile_lambda new_cxt body in
        Js_output.append_output (Js_output.make declares)
          (Js_output.append_output lbody
             (Js_output.make
                (compile_cases ~cxt:new_cxt ~switch_exp:exit_expr handlers)))
      (* place holder -- tell the compiler that
         we don't know if it's complete
      *)
      | EffectCall tail_type as cont ->
        let continuation =
          let new_tail_type = in_staticcatch tail_type in
          if new_tail_type == tail_type then cont else EffectCall new_tail_type
        in
        let new_cxt = {lambda_cxt with jmp_table; continuation} in
        let lbody = compile_lambda new_cxt body in
        Js_output.append_output (Js_output.make declares)
          (Js_output.append_output lbody
             (Js_output.make
                (compile_cases ~cxt:new_cxt ~switch_exp:exit_expr handlers)))
      | Assign _ ->
        let new_cxt = {lambda_cxt with jmp_table} in
        let lbody = compile_lambda new_cxt body in
        Js_output.append_output (Js_output.make declares)
          (Js_output.append_output lbody
             (Js_output.make
                (compile_cases ~cxt:new_cxt ~switch_exp:exit_expr handlers))))
  and compile_sequand (loc : Location.t) (l : Lambda.t) (r : Lambda.t)
      (lambda_cxt : Lam_compile_context.t) =
    if Lam_compile_context.continuation_is_return lambda_cxt.continuation then
      compile_lambda lambda_cxt (Lambda.sequand ~loc l r)
    else
      let source_loc = source_map_loc loc in
      let new_cxt = {lambda_cxt with continuation = NeedValue Not_tail} in
      match compile_lambda new_cxt l with
      | {value = None} -> assert false
      | {block = l_block; value = Some l_expr} -> (
        match compile_lambda new_cxt r with
        | {value = None} -> assert false
        | {block = []; value = Some r_expr} ->
          Js_output.output_of_block_and_expression lambda_cxt.continuation
            l_block
            (with_exp_source_loc_opt source_loc (E.and_ l_expr r_expr))
        | {block = r_block; value = Some r_expr} -> (
          match lambda_cxt.continuation with
          | Assign v ->
            (* Refernece Js_output.output_of_block_and_expression *)
            Js_output.make
              (l_block
              @ [
                  S.if_ ?source_loc l_expr
                    (r_block @ [S.assign v r_expr])
                    ~else_:
                      [
                        with_statement_source_loc (source_map_loc_start loc)
                          (S.assign v E.false_);
                      ];
                ])
          | Declare (_kind, v) ->
            (* Refernece Js_output.output_of_block_and_expression *)
            Js_output.make
              (l_block
              @ [
                  S.define_variable ~kind:Variable v E.false_;
                  S.if_ ?source_loc l_expr (r_block @ [S.assign v r_expr]);
                ])
          | EffectCall _ | NeedValue _ ->
            let v = Ext_ident.create_tmp () in
            Js_output.make
              ((S.define_variable ~kind:Variable v E.false_ :: l_block)
              @ [S.if_ ?source_loc l_expr (r_block @ [S.assign v r_expr])])
              ~value:(E.var v)))
  and compile_sequor (loc : Location.t) (l : Lambda.t) (r : Lambda.t)
      (lambda_cxt : Lam_compile_context.t) =
    if Lam_compile_context.continuation_is_return lambda_cxt.continuation then
      compile_lambda lambda_cxt (Lambda.sequor ~loc l r)
    else
      let source_loc = source_map_loc loc in
      let new_cxt = {lambda_cxt with continuation = NeedValue Not_tail} in
      match compile_lambda new_cxt l with
      | {value = None} -> assert false
      | {block = l_block; value = Some l_expr} -> (
        match compile_lambda new_cxt r with
        | {value = None} -> assert false
        | {block = []; value = Some r_expr} ->
          let exp = with_exp_source_loc_opt source_loc (E.or_ l_expr r_expr) in
          Js_output.output_of_block_and_expression lambda_cxt.continuation
            l_block exp
        | {block = r_block; value = Some r_expr} -> (
          match lambda_cxt.continuation with
          | Assign v ->
            (* Reference Js_output.output_of_block_and_expression *)
            Js_output.make
              (l_block
              @ [
                  S.if_ ?source_loc (E.not l_expr)
                    (r_block @ [S.assign v r_expr])
                    ~else_:
                      [
                        with_statement_source_loc (source_map_loc_start loc)
                          (S.assign v E.true_);
                      ];
                ])
          | Declare (_kind, v) ->
            Js_output.make
              (l_block
              @ [
                  S.define_variable ~kind:Variable v E.true_;
                  S.if_ ?source_loc (E.not l_expr)
                    (r_block @ [S.assign v r_expr]);
                ])
          | EffectCall _ | NeedValue _ ->
            let v = Ext_ident.create_tmp () in
            Js_output.make
              (l_block
              @ [
                  S.define_variable ~kind:Variable v E.true_;
                  S.if_ ?source_loc (E.not l_expr)
                    (r_block @ [S.assign v r_expr]);
                ])
              ~value:(E.var v)))
  (* Note that ``J.While(expression * statement )``
              idealy if ocaml expression does not need fresh variables, we can generate
              while expression, here we generate for statement, leave optimization later.
              (Sine OCaml expression can be really complex..)
  *)
  and compile_while (predicate : Lambda.t) (body : Lambda.t)
      (lambda_cxt : Lam_compile_context.t) =
    match
      (* A condition that compiles to statements runs inside the loop (see
         below), so a break or continue in it for an enclosing loop needs that
         loop's label, as in a switch *)
      compile_lambda
        {
          (Lam_compile_context.enter_switch lambda_cxt) with
          continuation = NeedValue Not_tail;
        }
        predicate
    with
    | {value = None} -> assert false
    | {block; value = Some e} ->
      let loop_cxt, loop_frame = Lam_compile_context.push_loop lambda_cxt in
      let body_block =
        Js_output.output_as_block
        @@ compile_lambda
             {loop_cxt with continuation = EffectCall Not_tail}
             body
      in
      (* A condition with statements becomes
         [while (true) { block; if (!e) break; body }]. It is still evaluated
         before each iteration, also after a continue, and its statements stay
         in the enclosing function, where they may await, rather than in a
         closure called for every iteration. *)
      let e, body_block =
        match block with
        | [] -> (e, body_block)
        | _ :: _ ->
          ( E.true_,
            List.append block (S.if_ (E.not e) [S.break_ ()] :: body_block) )
      in
      (* The label stays absent for ordinary loops and is filled in lazily if a
         nested switch emits break/continue for this loop. *)
      let block = [S.while_ ?label:loop_frame.label e body_block] in
      Js_output.output_of_block_and_expression lambda_cxt.continuation block
        E.unit
  (* Neither start nor finish is in tail position, and [id] is not in scope in
     either. Start is evaluated before finish, and each only once:
     [for i in 0 to {Console.log("x"); 10}] must not print on each iteration. A
     JS loop test runs on each iteration, so [Js_dump] binds the end in the loop
     header unless it is a number or a variable that cannot change. *)
  and compile_for (id : J.for_ident) (start : Lambda.t) (finish : Lambda.t)
      (direction : Js_op.direction_flag) (body : Lambda.t)
      (lambda_cxt : Lam_compile_context.t) =
    let new_cxt = {lambda_cxt with continuation = NeedValue Not_tail} in
    let block =
      match (compile_lambda new_cxt start, compile_lambda new_cxt finish) with
      | {value = None}, _ | _, {value = None} -> assert false
      | {block = b1; value = Some e1}, {block = b2; value = Some e2} -> (
        (* The evaluation order is b1, e1, b2, e2. The loop header evaluates e1
           and then e2, so e1 goes there if b2 is empty or cannot affect its
           value, and into a temporary before b2 otherwise. *)
        let loop_cxt, loop_frame = Lam_compile_context.push_loop lambda_cxt in
        let block_body =
          Js_output.output_as_block
            (compile_lambda
               {loop_cxt with continuation = EffectCall Not_tail}
               body)
        in
        let make_for start =
          (* See compile_while above: only loops that need labeled control flow
             end up with a concrete JS label. *)
          S.for_ ?label:loop_frame.label start e2 id direction block_body
        in
        match b2 with
        | [] -> b1 @ [make_for e1]
        | _ ->
          (* e1 must be evaluated before b2. Unless it is safe to delay, hold
             it in a temporary rather than declaring [id] before the loop:
             that would make [id] one variable shared by every iteration, so
             closures in the body would all see its final value. *)
          let held, e1 =
            evaluate_now
              ~name:(Ext_ident.derived_name id ~suffix:"_start")
              ~assignable:lambda_cxt.meta.assignable e1
          in
          b1 @ held @ b2 @ [make_for e1])
    in
    Js_output.output_of_block_and_expression lambda_cxt.continuation block
      E.unit
  and compile_for_of (id : J.for_ident) (iterable : Lambda.t) (body : Lambda.t)
      (lambda_cxt : Lam_compile_context.t) =
    let new_cxt = {lambda_cxt with continuation = NeedValue Not_tail} in
    let emitted_id =
      if Set_ident.mem id (Lambda_traverse.free_variables body) then id
      else Ext_ident.create_tmp ~name:"_for_of" ()
    in
    let block =
      match compile_lambda new_cxt iterable with
      | {value = None} -> assert false
      | {block = b1; value = Some e1} ->
        let loop_cxt, loop_frame = Lam_compile_context.push_loop lambda_cxt in
        let block_body =
          Js_output.output_as_block
            (compile_lambda
               {loop_cxt with continuation = EffectCall Not_tail}
               body)
        in
        List.append b1
          [S.for_of ?label:loop_frame.label e1 emitted_id block_body]
    in
    Js_output.output_of_block_and_expression lambda_cxt.continuation block
      E.unit
  and compile_for_await_of (id : J.for_ident) (iterable : Lambda.t)
      (body : Lambda.t) (lambda_cxt : Lam_compile_context.t) =
    let new_cxt = {lambda_cxt with continuation = NeedValue Not_tail} in
    let emitted_id =
      if Set_ident.mem id (Lambda_traverse.free_variables body) then id
      else Ext_ident.create_tmp ~name:"_for_await_of" ()
    in
    let block =
      match compile_lambda new_cxt iterable with
      | {value = None} -> assert false
      | {block = b1; value = Some e1} ->
        let loop_cxt, loop_frame = Lam_compile_context.push_loop lambda_cxt in
        let block_body =
          Js_output.output_as_block
            (compile_lambda
               {loop_cxt with continuation = EffectCall Not_tail}
               body)
        in
        List.append b1
          [S.for_await_of ?label:loop_frame.label e1 emitted_id block_body]
    in
    Js_output.output_of_block_and_expression lambda_cxt.continuation block
      E.unit
  and compile_assign id (lambda : Lambda.t) (lambda_cxt : Lam_compile_context.t)
      =
    let block =
      match lambda with
      | _ -> (
        match
          compile_lambda
            {lambda_cxt with continuation = NeedValue Not_tail}
            lambda
        with
        | {value = None} -> assert false
        | {block; value = Some v} -> block @ [S.assign id v])
    in
    Js_output.output_of_block_and_expression lambda_cxt.continuation block
      E.unit
  (*
         tail --> should be renamed to `shouldReturn`
          in most cases ``shouldReturn`` == ``tail``, however, here is not,
          should return, but it is not a tail call in js
          (* could be optimized using javascript style exceptions *)
   {[
     {try
        {var $js=g(x);}
          catch(exn){if(exn=Not_found){var $js=0;}else{throw exn;}}
     return h($js);
   }
   ]}
*)
  and compile_try lam (catch : (Ident.t * Lambda.t) option)
      (finally : Lambda.t option) (lambda_cxt : Lam_compile_context.t) =
    let aux (with_context : Lam_compile_context.t)
        (body_context : Lam_compile_context.t) =
      (* should_return is passed down
         #1701, try should prevent tailcall.
         A finally block runs after the catch handler, so the handler is not
         in tail position either. *)
      let with_context =
        match finally with
        | None -> with_context
        | Some _ -> body_context
      in
      [
        S.try_
          (Js_output.output_as_block (compile_lambda body_context lam))
          ?with_:
            (Option.map
               (fun (id, catch) ->
                 ( id,
                   Js_output.output_as_block (compile_lambda with_context catch)
                 ))
               catch)
          ?finally:
            (Option.map
               (fun finally ->
                 Js_output.output_as_block
                   (compile_lambda
                      {lambda_cxt with continuation = EffectCall Not_tail}
                      finally))
               finally);
      ]
    in
    match lambda_cxt.continuation with
    | Declare (kind, id) ->
      let context = {lambda_cxt with continuation = Assign id} in
      Js_output.make (S.declare_variable ~kind id :: aux context context)
    | Assign _ -> Js_output.make (aux lambda_cxt lambda_cxt)
    | NeedValue _ ->
      let v = Ext_ident.create_tmp () in
      let context = {lambda_cxt with continuation = Assign v} in
      Js_output.make
        (S.declare_variable ~kind:Variable v :: aux context context)
        ~value:(E.var v)
    | EffectCall return_type ->
      let new_return_type = change_tail_type_in_try return_type in
      if new_return_type == return_type then
        Js_output.make (aux lambda_cxt lambda_cxt)
      else
        Js_output.make
          (aux lambda_cxt
             {lambda_cxt with continuation = EffectCall new_return_type})
  (* [branch] compiled to try [c ? a : b], which needs a value without
     statements. A branch that starts with a binding never is one, and gets
     [Js_output.dummy] instead: it is compiled again in another context, so
     compiling it here would repeat that for each enclosing [if]. *)
  and compile_branch_as_value (cxt : Lam_compile_context.t) (branch : Lambda.t)
      =
    if starts_with_binding branch then Js_output.dummy
    else compile_lambda cxt branch
  and compile_ifthenelse (predicate : Lambda.t) (t_branch : Lambda.t)
      (f_branch : Lambda.t) (locs : Lambda.if_locs)
      (lambda_cxt : Lam_compile_context.t) =
    let if_loc, then_loc, else_loc =
      match locs with
      | No_if_locs -> (Location.none, Lambda.no_branch_loc, Lambda.no_branch_loc)
      | If_locs {if_loc; then_loc; else_loc} -> (if_loc, then_loc, else_loc)
    in
    match (t_branch, f_branch) with
    | Lprim {primitive = Praise}, Lconst _ ->
      (* A constant alternative is already as flat as it gets. *)
      compile_ifthenelse_branches predicate t_branch f_branch if_loc then_loc
        else_loc lambda_cxt
    | Lprim {primitive = Praise}, _ ->
      (* Lower [if a then raise e else c] as [(if a then raise e else ()); c]
         here rather than in a Lambda pass so [else_loc] stays attached to
         [c]. *)
      let output_l1 =
        compile_ifthenelse_branches predicate t_branch Lambda.lambda_unit if_loc
          then_loc Lambda.no_branch_loc
          {lambda_cxt with continuation = EffectCall Not_tail}
      in
      let output_l2 =
        with_branch_output_source_loc else_loc f_branch
          (compile_lambda lambda_cxt f_branch)
      in
      Js_output.append_output output_l1 output_l2
    | _ ->
      compile_ifthenelse_branches predicate t_branch f_branch if_loc then_loc
        else_loc lambda_cxt
  and compile_ifthenelse_branches (predicate : Lambda.t) (t_branch : Lambda.t)
      (f_branch : Lambda.t) (if_loc : Location.t) (then_loc : Lambda.branch_loc)
      (else_loc : Lambda.branch_loc) (lambda_cxt : Lam_compile_context.t) =
    let has_source_map = Js_source_map.enabled () in
    let if_source_loc = if has_source_map then loc_if_valid if_loc else None in
    let then_source_loc =
      if has_source_map then source_map_body_loc then_loc else None
    in
    let else_source_loc =
      if has_source_map then source_map_body_loc else_loc else None
    in
    match
      compile_lambda
        {lambda_cxt with continuation = NeedValue Not_tail}
        predicate
    with
    | {value = None} -> assert false
    | {block = b; value = Some e} -> (
      match lambda_cxt.continuation with
      | NeedValue _ -> (
        match
          ( compile_branch_as_value lambda_cxt t_branch,
            compile_branch_as_value lambda_cxt f_branch )
        with
        | {block = []; value = Some out1}, {block = []; value = Some out2} ->
          (* speical optimization *)
          Js_output.make b
            ~value:
              (econd_with_locs if_source_loc then_source_loc else_source_loc e
                 out1 out2)
        | _, _ -> (
          (* we can not reuse -- here we need they have the same name,
                 TODO: could be optimized by inspecting assigment statement *)
          let id = Ext_ident.create_tmp () in
          let assign_cxt = {lambda_cxt with continuation = Assign id} in
          match
            ( compile_lambda assign_cxt t_branch,
              compile_lambda assign_cxt f_branch )
          with
          | out1, out2 ->
            Js_output.make
              (List.append
                 (S.declare_variable ~kind:Variable id :: b)
                 [
                   S.if_ ?source_loc:if_source_loc e
                     (branch_block then_loc t_branch out1)
                     ~else_:(branch_block else_loc f_branch out2);
                 ])
              ~value:(E.var id)))
      | Declare (kind, id) -> (
        let declare_cxt = {lambda_cxt with continuation = NeedValue Not_tail} in
        match
          ( compile_branch_as_value declare_cxt t_branch,
            compile_branch_as_value declare_cxt f_branch )
        with
        | {block = []; value = Some out1}, {block = []; value = Some out2} ->
          (* Invariant: should_return is false*)
          let cond =
            econd_with_locs if_source_loc then_source_loc else_source_loc e out1
              out2
          in
          let stmt_loc =
            match cond.source_loc with
            | Some _ as loc -> loc
            | None -> if_source_loc
          in
          Js_output.make
            (b
            @ [
                with_statement_source_loc stmt_loc
                  (S.define_variable ~kind id cond);
              ])
        | _, _ ->
          Js_output.make
            (b
            @ [
                S.if_ ?source_loc:if_source_loc ~declaration:(kind, id) e
                  (branch_block then_loc t_branch
                     (compile_lambda
                        {lambda_cxt with continuation = Assign id}
                        t_branch))
                  ~else_:
                    (branch_block else_loc f_branch
                       (compile_lambda
                          {lambda_cxt with continuation = Assign id}
                          f_branch));
              ]))
      | Assign _ ->
        let then_output =
          branch_block then_loc t_branch (compile_lambda lambda_cxt t_branch)
        in
        let else_output =
          branch_block else_loc f_branch (compile_lambda lambda_cxt f_branch)
        in
        Js_output.make
          (b
          @ [S.if_ ?source_loc:if_source_loc e then_output ~else_:else_output])
      | EffectCall should_return -> (
        let context1 =
          {lambda_cxt with continuation = NeedValue should_return}
        in
        match
          ( should_return,
            compile_branch_as_value context1 t_branch,
            compile_branch_as_value context1 f_branch )
        with
        (* see PR#83 *)
        | ( Not_tail,
            {block = []; value = Some out1},
            {block = []; value = Some out2} ) -> (
          match
            ( Js_exp_make.remove_pure_sub_exp out1,
              Js_exp_make.remove_pure_sub_exp out2 )
          with
          | None, None ->
            Js_output.make (b @ [S.if_ ?source_loc:if_source_loc e []])
          (* FIX #1762 *)
          | Some out1, Some out2 ->
            Js_output.make b
              ~value:
                (econd_with_locs if_source_loc then_source_loc else_source_loc e
                   out1 out2)
          | Some out1, None ->
            Js_output.make
              (b
              @ [
                  S.if_ ?source_loc:if_source_loc e
                    [with_statement_source_loc then_source_loc (S.exp out1)];
                ])
          | None, Some out2 ->
            Js_output.make
              (b
              @ [
                  S.if_ ?source_loc:if_source_loc (E.not e)
                    [with_statement_source_loc else_source_loc (S.exp out2)];
                ]))
        | Not_tail, {block = []; value = Some out1}, _ ->
          (* assert branch
              TODO: here we re-compile two branches since
              its context is different -- could be improved
          *)
          if Js_analyzer.no_side_effect_expression out1 then
            Js_output.make
              (List.append b
                 [
                   S.if_ ?source_loc:if_source_loc (E.not e)
                     (branch_block else_loc f_branch
                        (compile_lambda lambda_cxt f_branch));
                 ])
          else
            Js_output.make
              (List.append b
                 [
                   S.if_ ?source_loc:if_source_loc e
                     (branch_block then_loc t_branch
                        (compile_lambda lambda_cxt t_branch))
                     ~else_:
                       (branch_block else_loc f_branch
                          (compile_lambda lambda_cxt f_branch));
                 ])
        | Not_tail, _, {block = []; value = Some out2} ->
          let else_ =
            if Js_analyzer.no_side_effect_expression out2 then None
            else
              Some
                (branch_block else_loc f_branch
                   (compile_lambda lambda_cxt f_branch))
          in
          Js_output.make
            (b
            @ [
                S.if_ ?source_loc:if_source_loc e
                  (branch_block then_loc t_branch
                     (compile_lambda lambda_cxt t_branch))
                  ?else_;
              ])
        | ( Maybe_tail_is_return _,
            {block = []; value = Some out1},
            {block = []; value = Some out2} ) ->
          let cond =
            econd_with_locs if_source_loc then_source_loc else_source_loc e out1
              out2
          in
          let stmt_loc =
            match cond.source_loc with
            | Some _ as loc -> loc
            | None -> if_source_loc
          in
          let stmt = S.return_stmt cond in
          let stmt =
            match stmt_loc with
            | None -> stmt
            | Some _ -> {stmt with source_loc = stmt_loc}
          in
          Js_output.make (b @ [stmt]) ~output_finished:True
        | _, _, _ ->
          let then_output =
            branch_block then_loc t_branch (compile_lambda lambda_cxt t_branch)
          in
          let else_output =
            branch_block else_loc f_branch (compile_lambda lambda_cxt f_branch)
          in
          Js_output.make
            (b
            @ [S.if_ ?source_loc:if_source_loc e then_output ~else_:else_output]
            )))
  and compile_apply (appinfo : Lambda.lambda_apply)
      (lambda_cxt : Lam_compile_context.t) =
    match appinfo with
    (* External function call: it can not be tailcall in this case*)
    | {
     ap_func =
       Lprim {primitive = Pfield (_, fld_info); args = [Lglobal_module id]; _};
    } -> (
      match fld_info with
      | Fld_module {name} ->
        compile_external_field_apply appinfo id name lambda_cxt
      | _ -> assert false)
    | _ -> (
      (* TODO: ---
         1. check arity, can be simplified for pure expression
         2. no need create names
      *)
      let ap_func = appinfo.ap_func in
      let args_code, fn_code, args =
        match
          compile_arguments
            ~method_callee:
              (match ap_func with
              | Lprim {primitive = Pjs_object_get _} -> true
              | _ -> false)
            lambda_cxt
            (ap_func :: appinfo.ap_args)
        with
        | args_code, fn_code :: args -> (args_code, fn_code, args)
        | _, [] -> assert false
      in
      match (ap_func, lambda_cxt.continuation) with
      | ( Lvar fn_id,
          ( EffectCall (Maybe_tail_is_return (Tail_with_name {label = Some ret}))
          | NeedValue (Maybe_tail_is_return (Tail_with_name {label = Some ret}))
            ) )
        when Ident.same ret.id fn_id
             && (ret.params = [] || List.compare_lengths ret.params args = 0) ->
        (* A cast such as [Obj.magic] can make the argument count differ from
           the parameter count; such a call is compiled as an ordinary call.
           A function that takes a unit has no JS parameters, so a call to it
           loops whatever it passes. *)
        ret.triggered <- true;
        (* Here we mark [finished] true, since the continuation
            does not make sense any more (due to that we have [continue])
            TODO: [finished] is not a meaningful name, we should use [truncate]
            to mean the following statement should be truncated
        *)
        (*
                actually, there is no easy way to determin
                if the argument depends on an expresion, since
                it can be a function, then it may depend on anything
                http://caml.inria.fr/pub/ml-archives/caml-list/2005/02/5727b4ecaaef6a7a350c9d98f5f68432.en.html
                http://caml.inria.fr/pub/ml-archives/caml-list/2005/02/fe9bc4e23e6dc8c932c8ab34240ff195.en.html

            *)
        (* No parameter holds the argument of a unit function, but its side
           effects still run. *)
        let effects, args =
          if ret.params = [] then
            ( List.filter_map
                (fun arg ->
                  if Js_analyzer.no_side_effect_expression arg then None
                  else Some (S.exp arg))
                args,
              [] )
          else ([], args)
        in
        (* TODO: use [fold]*)
        let _, assigned_params, new_params =
          List.fold_left2
            (fun (i, assigns, new_params) param (arg : J.expression) ->
              match arg with
              | {expression_desc = Var (Id x); _} when Ident.same x param ->
                (i + 1, assigns, new_params)
              | _ ->
                let new_param, m =
                  match Map_ident.find_opt param ret.new_params with
                  | None ->
                    ret.immutable_mask.(i) <- false;
                    let v = Ext_ident.create ("_" ^ param.name) in
                    (v, Map_ident.add param v new_params)
                  | Some v -> (v, new_params)
                in
                (i + 1, (new_param, arg) :: assigns, m))
            (0, [], Map_ident.empty) ret.params args
        in
        ret.new_params <-
          Map_ident.union (fun _ _ _ -> assert false) new_params ret.new_params;
        (* [assigned_params] was accumulated in reverse; assign in argument
           order so the arguments are evaluated left to right. *)
        let block =
          Ext_list.rev_map_append assigned_params
            [S.continue_ ()]
            (fun (param, arg) -> S.assign param arg)
        in
        (* Note true and continue needed to be handled together*)
        Js_output.make ~output_finished:True
          (List.concat [args_code; effects; block])
      | _ ->
        Js_output.output_of_block_and_expression lambda_cxt.continuation
          args_code
          (with_source_loc appinfo.ap_loc
             (E.call
                ~info:(call_info_of_apply lambda_cxt.meta appinfo)
                fn_code args)))
  (* Compiles the arguments of a call or a literal, which are evaluated left to
     right; see [sequence_arguments]. [hold] may add statements to the
     compiled arguments, such as the bindings of
     [Lam_compile_external_call.hold_args]. *)
  and compile_arguments ?method_callee ?(hold = Fun.id) ?copy
      (lambda_cxt : Lam_compile_context.t) (args : Lambda.t list) :
      J.block * J.expression list =
    if args = [] then ([], [])
    else
      sequence_arguments ?method_callee ?copy
        ~assignable:lambda_cxt.meta.assignable
        (hold (compile_argument_values lambda_cxt args))
  (* Each argument compiled to its value and the statements to run before it *)
  and compile_argument_values (lambda_cxt : Lam_compile_context.t)
      (args : Lambda.t list) : (J.block * J.expression) list =
    let arg_cxt = {lambda_cxt with continuation = NeedValue Not_tail} in
    List.map
      (fun arg ->
        match compile_lambda arg_cxt arg with
        | {block; value = Some value} -> (block, value)
        | {value = None} -> assert false)
      args
  and compile_prim (prim_info : Lambda.prim_info)
      (lambda_cxt : Lam_compile_context.t) =
    let compile_primitive_default ?hold ?copy primitive args loc =
      let args_code, args_expr =
        compile_arguments ?hold ?copy lambda_cxt args
      in
      let exp =
        (* TODO: all can be done in [Lam_compile_primitive.translate] *)
        Lam_compile_primitive.translate output_prefix loc lambda_cxt primitive
          args_expr
      in
      Js_output.output_of_block_and_expression lambda_cxt.continuation args_code
        (with_source_loc loc exp)
    in
    match prim_info with
    | {primitive = Pfield (_, Fld_module _); _} -> (
      match flat_make_field lambda_cxt prim_info.primitive prim_info.args with
      | Some read ->
        Js_output.output_of_expression lambda_cxt.continuation
          ~no_effects:no_effects_const read
      | None -> (
        match prim_info with
        | {primitive = Pfield (_, fld_info); args = [Lglobal_module id]; _} -> (
          (* should be before Lglobal_global *)
          match fld_info with
          | Fld_module {name = field} ->
            compile_external_field lambda_cxt id field
          | _ -> assert false)
        | _ ->
          compile_primitive_default prim_info.primitive prim_info.args
            prim_info.loc))
    | {primitive = Praise; args = [e]; loc} -> (
      match
        compile_lambda {lambda_cxt with continuation = NeedValue Not_tail} e
      with
      | {block; value = Some v} ->
        let stmt =
          with_statement_source_loc (source_map_loc loc) (S.throw_stmt v)
        in
        Js_output.make (block @ [stmt]) ~value:E.undefined ~output_finished:True
      (* FIXME -- breaks invariant when NeedValue, reason is that js [throw] is statement
         while ocaml it's an expression, we should remove such things in lambda optimizations
      *)
      | {value = None} -> assert false)
    | {primitive = Psequand; args = [l; r]; loc} ->
      compile_sequand loc l r lambda_cxt
    | {primitive = Psequor; args = [l; r]; loc} ->
      compile_sequor loc l r lambda_cxt
    | {primitive = Pdebugger; args; loc} ->
      (* [debugger(arg)]: the argument is unit, but may have effects, such as
         [debugger(Console.log("x"))], so it runs before the statement. A
         literal [()] compiles to nothing. *)
      let args_block =
        List.concat_map
          (fun arg ->
            Js_output.output_as_block
              (compile_lambda
                 {lambda_cxt with continuation = EffectCall Not_tail}
                 arg))
          args
      in
      let stmt =
        with_statement_source_loc (source_map_loc loc) (S.debugger_stmt ())
      in
      Js_output.output_of_block_and_expression lambda_cxt.continuation
        (args_block @ [stmt]) E.unit
      (* TODO:
         check the arity of fn before wrapping it
         we need mark something that such eta-conversion can not be simplified in some cases
      *)
    | {primitive = Pjs_object_get property; args = [obj]} -> (
      (* property read: obj["height"] *)
      match
        compile_lambda {lambda_cxt with continuation = NeedValue Not_tail} obj
      with
      | {value = None} -> assert false
      | {block; value = Some b} ->
        let blocks, ret =
          if block = [] then ([], E.dot b property)
          else
            match Js_ast_util.named_expression b with
            | None -> (block, E.dot b property)
            | Some (x, b) -> (block @ [x], E.dot (E.var b) property)
        in
        Js_output.output_of_block_and_expression lambda_cxt.continuation blocks
          ret)
    | {primitive = Pjs_object_set property; args = [obj; setter_val]} -> (
      (* property write: obj["height"] = v *)
      match compile_arguments lambda_cxt [obj; setter_val] with
      | args_code, [obj; value] ->
        Js_output.output_of_block_and_expression lambda_cxt.continuation
          args_code
          (E.seq (E.assign (E.dot obj property) value) E.unit)
      | _ -> assert false)
    | {primitive = Pjs_object_get _ | Pjs_object_set _} -> assert false
    | {primitive = Pjs_fn_method; args = args_lambda} -> (
      match args_lambda with
      | [Lfunction {params; body; attr = {return_unit; async; directive}; loc}]
        ->
        Js_output.output_of_block_and_expression lambda_cxt.continuation []
          (with_source_loc loc
             (E.method_ ?directive ~async ~return_unit params
                (* Invariant:  jmp_table can not across function boundary,
                   here we share env
                *)
                (Js_output.output_as_block
                   (compile_lambda
                      {
                        lambda_cxt with
                        continuation =
                          EffectCall
                            (Maybe_tail_is_return
                               (Tail_with_name
                                  {label = None; in_staticcatch = false}));
                        jmp_table = Lam_compile_context.empty_handler_map;
                      }
                      body))))
      | _ -> assert false)
    | {primitive = Pjs_object_create labels; args} ->
      let args_code, args_expr =
        compile_arguments
          ~hold:
            (Lam_compile_external_obj.hold_obj_args
               ~order_matters:
                 (order_matters ~assignable:lambda_cxt.meta.assignable)
               labels)
          lambda_cxt args
      in
      let block, exp =
        Lam_compile_external_obj.assemble_obj_args labels args_expr
      in
      Js_output.output_of_block_and_expression lambda_cxt.continuation
        (List.append args_code block)
        exp
    | {primitive = Pjs_call {arg_types; ffi} as primitive; args; loc} ->
      compile_primitive_default
        ~hold:(Lam_compile_external_call.hold_args ffi arg_types)
        primitive args loc
    | {
     primitive = Parray_spread;
     args = [Lprim {primitive = Pmakearray; args = parts; loc = parts_loc}];
     loc;
    } ->
      let parts_code, parts =
        sequence_arguments
          ~copy:(fun _ -> copy_array_spread)
          ~assignable:lambda_cxt.meta.assignable
          (compile_argument_values lambda_cxt parts)
      in
      let in_place = spreads_in_place parts in
      let translate loc primitive args =
        with_source_loc loc
          (Lam_compile_primitive.translate output_prefix loc lambda_cxt
             primitive args)
      in
      let exp =
        if in_place then
          (* JS evaluates the elements of an array literal, spreads included,
             left to right *)
          with_source_loc loc
            (E.array (List.concat_map array_spread_elements parts))
        else translate loc Parray_spread [translate parts_loc Pmakearray parts]
      in
      Js_output.output_of_block_and_expression lambda_cxt.continuation
        parts_code exp
    | {primitive = Pdict_has as primitive; args; loc} ->
      compile_primitive_default
        ~hold:(hold_dict_has ~assignable:lambda_cxt.meta.assignable)
        primitive args loc
    | {primitive = Pdict_spread as primitive; args; loc} ->
      compile_primitive_default ~copy:(fun _ -> copy_object) primitive args loc
    | {primitive = Pjsx {jsx_spread = true} as primitive; args; loc} ->
      compile_primitive_default ~copy:copy_jsx_spread primitive args loc
    | {primitive; args; loc} -> compile_primitive_default primitive args loc
  (* The fields set on the copy [copy_id] of a record right after it is made, in
     the order they are set: the overrides of a spread, and then the fields
     assigned to it by later code. Returns them with the code that follows. *)
  and collect_dup_overrides (copy_id : Ident.t) (lam : Lambda.t)
      (acc : (int * Lambda.set_field_dbg_info * Location.t * Lambda.t) list) :
      (int * Lambda.set_field_dbg_info * Location.t * Lambda.t) list * Lambda.t
      =
    match lam with
    | Lsequence
        ( Lprim
            {primitive = Psetfield (i, fld_info); args = [Lvar id'; value]; loc},
          rest )
      when Ident.same id' copy_id ->
      collect_dup_overrides copy_id rest ((i, fld_info, loc, value) :: acc)
    | _ -> (List.rev acc, lam)
  and try_compile_record_spread (lambda_cxt : Lam_compile_context.t)
      (let_kind : Lambda.let_kind) (id : Ident.t) (arg : Lambda.t)
      (body : Lambda.t) : Js_output.t option =
    match arg with
    | Lprim {primitive = Pduprecord; args = [init]; loc} -> (
      match collect_dup_overrides id body [] with
      | [], _ -> None
      | overrides, rest ->
        (* The copy is returned right after the fields are set *)
        let returns_copy =
          match rest with
          | Lvar id' -> Ident.same id' id
          | _ -> false
        in
        (* A value that reads the copy, or code after the fields are set, needs
           the copy to exist, and a field set twice would be one property of
           the literal: these are compiled as a copy and assignments. *)
        let reads_copy =
          (not returns_copy)
          || List.exists
               (fun (_, _, _, value) -> Lam_hit.hit_variable id value)
               overrides
        in
        let rec sets_a_field_twice = function
          | [] -> false
          | (i, _, _, _) :: rest ->
            List.exists (fun (j, _, _, _) -> i = j) rest
            || sets_a_field_twice rest
        in
        let needs_copy = reads_copy || sets_a_field_twice overrides in
        let compile_value lam : Js_output.t * J.expression =
          let output =
            compile_lambda
              {lambda_cxt with continuation = NeedValue Not_tail}
              lam
          in
          match output.value with
          | Some value -> (output, value)
          | None -> assert false
        in
        let init_output, init_val = compile_value init in
        let overrides =
          List.map
            (fun (i, fld_info, set_loc, value_lam) ->
              let output, value = compile_value value_lam in
              (i, fld_info, set_loc, output, value))
            overrides
        in
        (* Whether the statements of the overrides can run before [init] is
           copied and the values of the overrides are evaluated, as
           [sequence_arguments] decides for the arguments of a call *)
        let rec fits_literal ~earlier_run_no_code = function
          | [] -> true
          | (_, _, _, (output : Js_output.t), value) :: rest ->
            (output.block = []
            || (earlier_run_no_code && defines_pure_values output.block))
            && fits_literal
                 ~earlier_run_no_code:(earlier_run_no_code && runs_no_code value)
                 rest
        in
        if
          (not needs_copy)
          && fits_literal ~earlier_run_no_code:(runs_no_code init_val) overrides
        then
          let props =
            List.map
              (fun (_, fld_info, _, _, value) ->
                (Js_op.Lit (set_field_name fld_info), value))
              overrides
          in
          let blocks =
            List.concat_map
              (fun (_, _, _, (output : Js_output.t), _) -> output.block)
              overrides
          in
          Some
            (Js_output.output_of_block_and_expression lambda_cxt.continuation
               (init_output.block @ blocks)
               (with_source_loc loc (E.obj ~dup:init_val props)))
        else
          let outputs =
            init_output
            :: List.map (fun (_, _, _, output, _) -> output) overrides
          in
          (* The copy is still made when a value reads it *)
          let copy_is_unused =
            (not reads_copy)
            && ((match lambda_cxt.continuation with
                  | EffectCall Not_tail -> true
                  | EffectCall (Maybe_tail_is_return _)
                  | Declare _ | Assign _ | NeedValue _ ->
                    false)
               || List.exists
                    (fun (output : Js_output.t) ->
                      output.output_finished = True)
                    outputs)
          in
          if copy_is_unused then Some (Js_output.concat outputs)
          else
            (* The object literal [{...init, f: v}] would copy [init] only after
               the statements of every override have run, so they could mutate
               the base before the copy. Copy first, then set each field. *)
            let copy = E.var id in
            let assignments =
              List.concat_map
                (fun (i, fld_info, set_loc, (output : Js_output.t), value) ->
                  output.block
                  @ [
                      S.exp
                        (with_source_loc set_loc
                           (Js_of_lam_block.set_field fld_info copy
                              (Int32.of_int i) value));
                    ])
                overrides
            in
            let block =
              init_output.block
              @ S.define_variable ~kind:let_kind id
                  (with_source_loc loc (E.obj ~dup:init_val []))
                :: assignments
            in
            Some
              (if returns_copy then
                 Js_output.output_of_block_and_expression
                   lambda_cxt.continuation block copy
               else
                 Js_output.append_output (Js_output.make block)
                   (compile_lambda lambda_cxt rest)))
    | _ -> None
  and compile_lambda (lambda_cxt : Lam_compile_context.t) (cur_lam : Lambda.t) :
      Js_output.t =
    match cur_lam with
    | Lfunction
        {
          params;
          body;
          attr = {return_unit; async; one_unit_arg; directive};
          loc;
        } ->
      Js_output.output_of_expression lambda_cxt.continuation
        ~no_effects:no_effects_const
        (with_source_loc loc
           (E.ocaml_fun params ~return_unit ~async ~one_unit_arg ?directive
              (* Invariant:  jmp_table can not across function boundary,
                 here we share env
              *)
              (Js_output.output_as_block
                 (compile_lambda
                    {
                      lambda_cxt with
                      continuation =
                        EffectCall
                          (Maybe_tail_is_return
                             (Tail_with_name
                                {label = None; in_staticcatch = false}));
                      jmp_table = Lam_compile_context.empty_handler_map;
                      switch_depth = 0;
                      loop_stack = [];
                    }
                    body))))
    | Lapply appinfo -> compile_apply appinfo lambda_cxt
    | Llet (let_kind, id, arg, body) -> (
      match try_compile_record_spread lambda_cxt let_kind id arg body with
      | Some output -> output
      | None ->
        (* Order matters..  see comment below in [Lletrec] *)
        let args_code =
          compile_lambda
            {lambda_cxt with continuation = Declare (let_kind, id)}
            arg
        in
        Js_output.append_output args_code (compile_lambda lambda_cxt body))
    | Lletrec (id_args, body) ->
      (* There is a bug in our current design,
         it requires compile args first (register that some objects are jsidentifiers)
         and compile body wiht such effect.
         So here we should compile [id_args] first, then [body] later.

         To fix this,
         1. scan the lambda layer first, register js identifier before proceeding
         2. delay the method call into javascript ast
      *)
      let v = compile_recursive_lets lambda_cxt id_args in
      Js_output.append_output v (compile_lambda lambda_cxt body)
    | Lvar id ->
      Js_output.output_of_expression lambda_cxt.continuation
        ~no_effects:no_effects_const (E.var id)
    | Lconst c ->
      Js_output.output_of_expression lambda_cxt.continuation
        ~no_effects:no_effects_const
        (Lam_compile_const.translate c)
    | Lglobal_module i ->
      (* introduced by
         1. {[ include Array --> let include  = Array  ]}
         2. inline functor application
      *)
      Js_output.output_of_block_and_expression lambda_cxt.continuation []
        (E.ml_module_as_var i)
    | Lprim prim_info -> compile_prim prim_info lambda_cxt
    | Lsequence (l1, l2) ->
      let output_l1 =
        compile_lambda {lambda_cxt with continuation = EffectCall Not_tail} l1
      in
      let output_l2 = compile_lambda lambda_cxt l2 in
      Js_output.append_output output_l1 output_l2
    | Lifthenelse (predicate, t_branch, f_branch, locs) ->
      compile_ifthenelse predicate t_branch f_branch locs lambda_cxt
    | Lstringswitch (l, cases, default, loc) ->
      compile_stringswitch l cases default loc lambda_cxt
    | Lswitch (switch_arg, sw) -> compile_switch switch_arg sw lambda_cxt
    | Lstaticraise (i, largs) -> compile_staticraise i largs lambda_cxt
    | Lstaticcatch _ -> compile_staticcatch cur_lam lambda_cxt
    | Lbreak -> (
      match lambda_cxt.loop_stack with
      | [] -> assert false
      | frame :: _ ->
        let stmt =
          if lambda_cxt.switch_depth > 0 then
            (* In JS, break inside a switch breaks the switch unless we target
               the enclosing loop explicitly. *)
            let label =
              Lam_compile_context.ensure_loop_label lambda_cxt frame
            in
            S.break_ ~label ()
          else S.break_ ()
        in
        (* [break] is accepted inside braced expressions like [{break}], so keep
           the usual NeedValue invariant even though JS only has a statement form. *)
        Js_output.make [stmt] ~value:E.undefined ~output_finished:True)
    | Lcontinue -> (
      match lambda_cxt.loop_stack with
      | [] -> assert false
      | frame :: _ ->
        let stmt =
          if lambda_cxt.switch_depth > 0 then
            (* Keep continue consistent with break by routing nested-switch loop
               control through the same labeled path. *)
            let label =
              Lam_compile_context.ensure_loop_label lambda_cxt frame
            in
            S.continue_ ~label ()
          else S.continue_ ()
        in
        Js_output.make [stmt] ~value:E.undefined ~output_finished:True)
    | Lwhile (p, body) -> compile_while p body lambda_cxt
    | Lfor (id, start, finish, direction, body) -> (
      match (direction, finish) with
      | ( Upto,
          Lprim
            {primitive = Psubint; args = [new_finish; Lconst (Const_int 1l)]} )
        ->
        compile_for id start new_finish Up body lambda_cxt
      | _ ->
        compile_for id start finish
          (if direction = Upto then Upto else Downto)
          body lambda_cxt)
    | Lfor_of (id, iterable, body) -> compile_for_of id iterable body lambda_cxt
    | Lfor_await_of (id, iterable, body) ->
      compile_for_await_of id iterable body lambda_cxt
    | Lassign (id, lambda) -> compile_assign id lambda lambda_cxt
    | Ltrywith (lam, id, catch) ->
      compile_try lam (Some (id, catch)) None lambda_cxt
    | Ltryfinally (Ltrywith (lam, id, catch), finally) ->
      compile_try lam (Some (id, catch)) (Some finally) lambda_cxt
    | Ltryfinally (lam, finally) ->
      compile_try lam None (Some finally) lambda_cxt
  in

  (compile_recursive_lets, compile_lambda)

let compile_recursive_lets ~output_prefix = fst (compile output_prefix)
let compile_lambda ~output_prefix = snd (compile output_prefix)
