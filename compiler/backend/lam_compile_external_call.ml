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

[@@@warning "+9"]

module E = Js_exp_make
module S = Js_stmt_make

let external_var
    ({bundle; module_bind_name; import_attributes} :
      External_ffi_types.external_module_name) =
  let id =
    Lam_compile_env.add_js_module ?import_attributes module_bind_name bundle
      false ~dynamic_import:false
  in
  E.external_var ?import_attributes ~external_name:bundle id

type arg_expression = Js_of_lam_variant.arg_expression =
  | Splice0
  | Splice1 of E.t
  | Splice2 of E.t * E.t

let append_list x xs =
  match x with
  | Splice0 -> xs
  | Splice1 a -> a :: xs
  | Splice2 (a, b) -> a :: b :: xs

(* The JS arguments that a compiled argument of an external is passed as. A
   [unit] argument, which has no label, and an [@ignore] argument are left
   out: [hold_arg] has already made their effects a statement of the
   argument. An optional argument is passed as its payload, or [undefined]
   when it is absent, which an [@int] or [@as] dispatch passes on as
   [undefined]. *)
let ocaml_to_js ~(arg_label : External_arg_spec.label_noname)
    ~(arg_type : External_arg_spec.attr) (raw_arg : E.t) : arg_expression =
  let arg =
    match arg_label with
    | Arg_optional ->
      Js_of_lam_option.get_default_undefined_from_optional raw_arg
    | Arg_label | Arg_empty -> raw_arg
  in
  match arg_type with
  | Arg_cst _ -> assert false
  (* has to be preprocessed by {!Lambda} first *)
  | Extern_unit | Ignore -> Splice0
  | Poly_var_string {descr} -> Splice1 (Js_of_lam_variant.eval arg descr)
  | Poly_var {descr} -> Js_of_lam_variant.eval_as_event arg descr
  (* FIXME: encode invariant below in the signature*)
  (* length of 2
     - the poly var tag
     - the value
  *)
  | Int dispatches -> Splice1 (Js_of_lam_variant.eval_as_int arg dispatches)
  | Unwrap ->
    let single_arg =
      match arg_label with
      | Arg_optional ->
        (*
           If this is an optional arg (like `?arg`), we have to potentially do
           2 levels of unwrapping:
           - if ocaml arg is `None`, let js arg be `undefined` (no unwrapping)
           - if ocaml arg is `Some x`, unwrap the arg to get the `x`, then
             unwrap the `x` itself
           - Here `Some x` is `x` due to the current encoding
             Lets inline here since it depends on the runtime encoding
        *)
        Js_of_lam_option.option_unwrap raw_arg
      | _ -> Js_of_lam_variant.eval_as_unwrap raw_arg
    in
    Splice1 single_arg
  | Nothing -> Splice1 arg

(* Prepares a compiled argument, with the statements that run before its value
   is read, for [ocaml_to_js], so that it is evaluated once and in its place
   among the arguments (see [sequence_arguments] in [Lam_compile]).

   - The translation of an event-style polymorphic variant argument other
     than a literal reads it twice, as [e.NAME] and [e.VAL]. So unless
     reading it twice is the same as reading it once, the argument is bound
     to a temporary after its statements.
   - An [@int] or [@as] argument is passed, in its place, to a function that
     switches on it.
   - A [unit] or [@ignore] argument is not passed, so its effects become a
     statement of the argument, and its value [undefined]. Of an optional
     one, only the payload is evaluated, since its presence does not
     matter. *)
let hold_arg ~(arg_type : External_arg_spec.attr)
    ((block, arg) as compiled : J.block * E.t) : J.block * E.t =
  match arg_type with
  | Poly_var _ when not (Js_of_lam_variant.eval_as_event_in_place arg) ->
    let tmp = Ext_ident.create_tmp () in
    (block @ [S.define_variable ~kind:Strict tmp arg], E.var tmp)
  | Extern_unit | Ignore ->
    let effects =
      match arg.expression_desc with
      | Optional_block (x, _) -> x
      | _ -> arg
    in
    ( (if Js_analyzer.no_side_effect_expression effects then block
       else block @ [S.exp effects]),
      E.unit )
  | Poly_var _ | Poly_var_string _ | Int _ | Arg_cst _ | Nothing | Unwrap ->
    compiled

(* Makes the effects at the start of an argument run before the call reads
   its external function, method or [@scope] path, which JavaScript reads
   before it evaluates the arguments ([Lam_analysis.callee_read] says where).
   A block that does not fit an expression compiles to statements, which
   [sequence_arguments] in [Lam_compile] puts before the call:
   [ext({let x = install(); x + 1})] gives [let x = install(); ext(x + 1)].
   One that fits an expression is a sequence, [ext((install(), 2))], which
   calls the old [ext] when [install] replaces it. So the operand that
   JavaScript evaluates first in the argument, before anything else of it,
   is followed down, and on the way:
   - the leading expressions of a sequence become statements:
     [ext((install(), 2) + 1)] gives [install(); ext(2 + 1)], and
     [ext((install(), r).x)] gives [install(); ext(r.x)];
   - a conditional with a branch that would lift something, or a [&&] or
     [||] whose right operand would, is bound to a temporary, as in
     [let tmp = c ? (install(), 2) : 0; ext(tmp)]. Otherwise it is followed
     into its test or left operand. A plain call in a branch, as in
     [ext(c ? f() : 0)], stays, as the call in [ext(f())] does.
   The match lists every form, so that a new one has to be placed. A form
   evaluates first either one operand, or nothing that can hold a sequence.
   Constants evaluated before that operand are skipped, since no effect can
   change them: in [0 - x], the JS tree's negation, and in
   [[undefined, x]], [x] is followed.
   A call evaluates its callee first and runs after its arguments, so only
   the callee is followed: [ext((install(), f)(1))] gives
   [install(); ext(f(1))]. When the callee itself is a sequence, that is
   only the same call when what is left is a plain variable. Through a
   sequence, a callee is called with [this] undefined and, for [eval], as an
   indirect eval, while [o.m(1)] calls [m] on [o] and [eval(s)] is a direct
   eval. So such a callee ending in a property access, raw code or [eval]
   is bound as a whole: [let tmp = (install(), o.m); ext(tmp(1))]. Effects
   in the receiver of a property access are lifted as anywhere else:
   [ext((install(), dst).push(1))] gives [install(); ext(dst.push(1))].

   The new statements are collected last first and appended to [block]
   once, so that a long sequence takes linear time. *)
(* A literal that an effect cannot change *)
let rec is_constant (e : E.t) =
  match e.expression_desc with
  | Number _ | Str _ | Bool _ | Undefined _ | Null -> true
  (* [Some(1)], printed as [1] or as [Primitive_option.some(1)], whose callee
     is an import that nothing can change *)
  | Optional_block (e, _) -> is_constant e
  | _ -> false

(* Whether [e] may print as a variable: [Var], raw code such as
   [%raw("x")], or an identity [Optional_block] around one, which prints as
   its payload *)
let rec prints_as_variable (e : E.t) =
  match e.expression_desc with
  | Var _ | Raw_js_code _ -> true
  | Optional_block (e, true) -> prints_as_variable e
  | _ -> false

let hold_leading_effects ((block, arg) : J.block * E.t) =
  (* [e] bound to a temporary, after the statements in [rev] *)
  let bind rev (e : E.t) =
    let tmp = Ext_ident.create_tmp () in
    (S.define_variable ~kind:Strict tmp e :: rev, E.var tmp)
  in
  let rec go rev (arg : E.t) =
    let unchanged = (rev, arg) in
    (* [arg] with [e], the operand it evaluates first, followed. Nothing is
       rebuilt when nothing is lifted. *)
    let first e rebuild =
      let rev', e = go rev e in
      if rev' == rev then unchanged
      else (rev', {arg with expression_desc = rebuild e})
    in
    (* [first] for the callee of a call. A callee that is itself a sequence,
       [(install(), o.m)(1)], is called with [this] undefined, so it is only
       lifted when a plain variable other than [eval] is left, and bound as a
       whole otherwise. Any other callee is followed as usual: in
       [(install(), dst).push(1)] the effect is in the receiver, and
       [install(); dst.push(1)] still calls [push] on [dst]. *)
    let callee_first (callee : E.t) rebuild =
      let rec value (e : E.t) =
        match e.expression_desc with
        | Seq (_, rest) -> value rest
        | _ -> e
      in
      match callee.expression_desc with
      | Seq _ -> (
        match go rev callee with
        | rev', _ when rev' == rev -> unchanged
        | rev', callee'
          when match (value callee).expression_desc with
               | Var (Id id) -> Ident.name id <> "eval"
               | _ -> false ->
          (rev', {arg with expression_desc = rebuild callee'})
        | _ ->
          let rev, callee = bind rev callee in
          (rev, {arg with expression_desc = rebuild callee}))
      | _ -> first callee rebuild
    in
    (* [first] for the elements of a literal: the first one that is not a
       constant, since the constants before it cannot be changed by an
       effect. [ext([undefined, (install(), 2)])] gives
       [install(); ext([undefined, 2])]. *)
    let first_element xs rebuild =
      let rec split before = function
        | x :: rest when is_constant x -> split (x :: before) rest
        | x :: rest ->
          first x (fun x -> rebuild (List.rev_append before (x :: rest)))
        | [] -> unchanged
      in
      split [] xs
    in
    (* The same for the entries of an object literal: properties with a
       constant value are skipped, and the value or spread of the next entry
       is followed *)
    let first_entry entries rebuild =
      let rec split before = function
        | (J.Object_property (Lit _, x) as entry) :: rest when is_constant x ->
          split (entry :: before) rest
        | entry :: rest -> (
          let rebuild_entry entry =
            rebuild (List.rev_append before (entry :: rest))
          in
          match entry with
          | Object_property (Lit name, x) ->
            first x (fun x -> rebuild_entry (Object_property (Lit name, x)))
          | Object_spread x ->
            first x (fun x -> rebuild_entry (Object_spread x))
          | Record_spread x ->
            first x (fun x -> rebuild_entry (Record_spread x))
          (* a computed key, [[Symbol.for("name")]], is evaluated first *)
          | Object_property (Symbol_name, _) -> unchanged)
        | [] -> unchanged
      in
      split [] entries
    in
    (* whether following [e] lifts or binds something *)
    let lifts e =
      match go [] e with
      | [], _ -> false
      | _ :: _, _ -> true
    in
    match arg.expression_desc with
    | Seq (effects, rest) ->
      go
        (if Js_analyzer.no_side_effect_expression effects then rev
         else S.exp effects :: rev)
        rest
    | Cond (test, a, b) ->
      if lifts a || lifts b then bind rev arg
      else first test (fun test -> Cond (test, a, b))
    | Bin (((And | Or) as op), a, b) ->
      if lifts b then bind rev arg else first a (fun a -> Bin (op, a, b))
    (* A constant on the left is evaluated first, but nothing can change it,
       so the right operand is followed. This covers negation, which is
       [0 - x] or [-0. - x] in the JS tree: [ext(-(install(), 2) | 0)] gives
       [install(); ext(-2 | 0)]. *)
    | Bin (op, a, b) when is_constant a -> first b (fun b -> Bin (op, a, b))
    (* An assignment evaluates the object of its left side first, if any *)
    | Bin (op, a, b) -> first a (fun a -> Bin (op, a, b))
    | String_append (a, b) when is_constant a ->
      first b (fun b -> String_append (a, b))
    | String_append (a, b) -> first a (fun a -> String_append (a, b))
    (* [Dict.has(d, "k")] is ["k" in d], whose constant key comes first *)
    | In (a, b) when is_constant a -> first b (fun b -> In (a, b))
    | In (a, b) -> first a (fun a -> In (a, b))
    | Js_not a -> first a (fun a -> Js_not a)
    | Js_bnot a -> first a (fun a -> Js_bnot a)
    (* [typeof x] gives ["undefined"] for a global [x] that does not exist,
       while [typeof (install(), x)] throws, as reading [x] does. So when
       what is left may print as a variable ([prints_as_variable]), the
       operand is bound instead:
       [let tmp = (install(), x); ext(typeof tmp)]. *)
    | Typeof a -> (
      match go rev a with
      | rev', _ when rev' == rev -> unchanged
      | _, a' when prints_as_variable a' ->
        let rev, a = bind rev a in
        (rev, {arg with expression_desc = Typeof a})
      | rev', a' -> (rev', {arg with expression_desc = Typeof a'}))
    | Is_null_or_undefined a -> first a (fun a -> Is_null_or_undefined a)
    | Length a -> first a (fun a -> Length a)
    | Static_index (a, name, pos) ->
      first a (fun a -> Static_index (a, name, pos))
    | Array_index (a, i) -> first a (fun a -> Array_index (a, i))
    | Caml_block_tag (a, tag) -> first a (fun a -> Caml_block_tag (a, tag))
    | Await a -> first a (fun a -> Await a)
    | Spread a -> first a (fun a -> Spread a)
    (* printed as the payload, or as [Primitive_option.some(payload)], whose
       callee is an import that nothing can change *)
    | Optional_block (payload, identity) ->
      first payload (fun payload -> Optional_block (payload, identity))
    (* printed as [(({x: __unused0, ...__rest}) => __rest)(source)] *)
    | Record_rest (fields, source) ->
      first source (fun source -> Record_rest (fields, source))
    | Call (callee, args, info) ->
      callee_first callee (fun callee -> Call (callee, args, info))
    | Tagged_template (tag, strings, values) ->
      callee_first tag (fun tag -> Tagged_template (tag, strings, values))
    | New (callee, args) -> first callee (fun callee -> New (callee, args))
    | Interpolated_template {segments; values = v :: values} ->
      first v (fun v -> Interpolated_template {segments; values = v :: values})
    | Array xs -> first_element xs (fun xs -> Array xs)
    (* the tag that [Js_dump] prints first in some forms is a literal *)
    | Caml_block (xs, mutable_flag, tag_info) ->
      first_element xs (fun xs -> Caml_block (xs, mutable_flag, tag_info))
    | Object entries -> first_entry entries (fun entries -> Object entries)
    | Interpolated_template {segments = _; values = []}
    (* what it evaluates first, its callee (a path) or its tag (a string or
       a component's name), holds no sequence *)
    | Jsx _
    (* a function is created, not run; raw code is not looked into *)
    | Fun _ | Raw_js_code _ | Var _ | Bool _ | Str _ | Template_literal _
    | Json_literal _ | Number _ | Undefined _ | Null ->
      unchanged
  in
  match go [] arg with
  | [], _ -> (block, arg)
  | rev, arg -> (block @ List.rev rev, arg)

(* [hold_arg] for the compiled arguments of a call, which have the
   statements that run before their values are read. The specs pair with the
   arguments as in [assemble_args_no_splice], and no spec translates an
   argument past them. The object of a [@send] call is left as it is, since
   [translate_ffi] calls the method on it whatever its spec, such as
   [@ignore], says.

   [read_at] is the position of the first argument that JavaScript evaluates
   after it reads the external ([Lam_analysis.callee_read]). The arguments
   from there on get [hold_leading_effects]. *)
let hold_args ~read_at (decl : External_ffi_types.external_decl)
    (arg_types : External_arg_spec.params) (args : (J.block * E.t) list) =
  let args =
    match read_at with
    | None -> args
    | Some read_at ->
      List.mapi
        (fun i arg -> if i >= read_at then hold_leading_effects arg else arg)
        args
  in
  let rec aux (arg_types : External_arg_spec.params) args =
    match (arg_types, args) with
    | {arg_type = Arg_cst _; _} :: arg_types, args -> aux arg_types args
    | {arg_type; _} :: arg_types, arg :: args ->
      hold_arg ~arg_type arg :: aux arg_types args
    | [], args -> args
    | _ :: _, [] -> assert false
  in
  match decl.kind with
  | Decl_send _ -> (
    match (arg_types, args) with
    | _self_type :: arg_types, self :: args -> self :: aux arg_types args
    | [], _ | _, [] -> assert false)
  | Decl_val _ | Decl_new _ | Decl_get _ | Decl_set _ | Decl_get_index
  | Decl_set_index ->
    aux arg_types args

type specs = External_arg_spec.params

type exprs = E.t list

let keep_non_undefined_args (arg_types : specs) (args : exprs) =
  let rec has_undefined_trailing_args arg_types args =
    match (arg_types, args) with
    | ( [{External_arg_spec.arg_label = Arg_optional; _}],
        [{J.expression_desc = Undefined {is_unit = false}; _}] ) ->
      true
    | _ :: arg_types_rest, _ :: args_rest ->
      has_undefined_trailing_args arg_types_rest args_rest
    | _ -> false
  in
  let rec aux arg_types args =
    match (arg_types, args) with
    | ( {External_arg_spec.arg_label = Arg_optional; _} :: arg_types_rest,
        {J.expression_desc = Undefined {is_unit = false}; _} :: args_rest ) ->
      aux arg_types_rest args_rest
    | _ -> args
  in
  if has_undefined_trailing_args arg_types args then
    aux (List.rev arg_types) (List.rev args) |> List.rev
  else args

(* TODO: fix splice,
   we need a static guarantee that it is static array construct
   otherwise, we should provide a good error message here,
   no compiler failure here
   Invariant : Array encoding
*)
let assemble_args_no_splice (arg_types : specs) (args : exprs) : exprs =
  let rec aux (labels : specs) (args : exprs) : exprs =
    match (labels, args) with
    | [], _ ->
      assert (args = []);
      []
    | {arg_type = Arg_cst cst; _} :: labels, args ->
      (* can not be Optional *)
      Lam_compile_const.translate_arg_cst cst :: aux labels args
    | {arg_label; arg_type} :: labels, arg :: args ->
      append_list (ocaml_to_js ~arg_label ~arg_type arg) (aux labels args)
    | _ :: _, [] -> assert false
  in
  keep_non_undefined_args arg_types (aux arg_types args)

let assemble_args_has_splice (arg_types : specs) (args : exprs) : exprs * bool =
  let dynamic = ref false in
  let rec aux (labels : specs) (args : exprs) : exprs =
    match (labels, args) with
    | [], _ ->
      assert (args = []);
      []
    | {arg_type = Arg_cst cst; _} :: labels, args ->
      Lam_compile_const.translate_arg_cst cst :: aux labels args
    | {arg_label; arg_type} :: labels, arg :: args -> (
      let accs = aux labels args in
      match (args, (arg : E.t)) with
      | [], {expression_desc = Array ls; _} -> List.append ls accs
      | _ ->
        if args = [] then dynamic := true;
        append_list (ocaml_to_js ~arg_type ~arg_label arg) accs)
    | _ :: _, [] -> assert false
  in
  let args = aux arg_types args in
  (args, !dynamic)

(* Only the global (the first scope, or the external's own name without
   scopes) can be a path. Expose its root to Js_pass_external_shadow and
   the printer's name reservation. Later properties are literal names. *)
let global_path path =
  match String.split_on_char '.' path with
  | root :: fields -> List.fold_left E.dot (E.js_global root) fields
  | [] -> assert false

let translate_scoped_module_val ?file
    (module_name : External_ffi_types.external_module_name option) (fn : string)
    (scopes : string list) =
  match module_name with
  | Some {bundle; module_bind_name; import_attributes} -> (
    match scopes with
    | [] ->
      let default = fn = "default" in
      let id =
        Lam_compile_env.add_js_module ?import_attributes ?file module_bind_name
          bundle default ~dynamic_import:false
      in
      E.external_var_field ?import_attributes ?file ~external_name:bundle
        ~field:fn ~default id
    | x :: rest ->
      (* A leading "default" scope is the module's default export: import
         it as such, like [external x: t = "default"] *)
      let default = x = "default" in
      let id =
        Lam_compile_env.add_js_module ?import_attributes ?file module_bind_name
          bundle default ~dynamic_import:false
      in
      let start =
        E.external_var_field ?import_attributes ?file ~external_name:bundle
          ~field:x ~default id
      in
      List.fold_left E.dot start (List.append rest [fn]))
  | None -> (
    match scopes with
    | [] -> global_path fn
    | x :: rest -> List.fold_left E.dot (global_path x) (rest @ [fn]))

(* The constructor of a class, read like the value of an external: a global
   path, such as "Intl.Locale", is a global with properties, so that a binding
   that shadows the global's name is noticed; an export of a module is
   imported as [@module] imports it. A file of the package being compiled is
   imported by its path from the file being compiled, which an external of
   this file writes the same way. A file of another package has a path for
   each output, known when the output is written. *)
let class_constructor ~loc
    ({module_; path} as class_name : Variant_runtime.Instance.class_name) =
  let export ?file bundle =
    let scopes, name = Ext_list.split_at_last (String.split_on_char '.' path) in
    translate_scoped_module_val ?file
      (Some {bundle; module_bind_name = Phint_nothing; import_attributes = None})
      name scopes
  in
  let cannot_import reason =
    Loc_report.raise_errorf ~loc
      "Cannot import the class %s to recognize its instances: %s"
      (Variant_runtime.Instance.class_name_to_string class_name)
      reason
  in
  match module_ with
  | Global -> global_path path
  | Module bundle -> export bundle
  | File file -> (
    match
      ( Js_packages_info.name (Js_packages_state.get_packages_info ()),
        Js_packages_state.get_source_dir () )
    with
    | Some package, Some source_dir when package = file.package ->
      (* From the source directory with "." and ".." resolved, as they are in
         [file]: "src" for "src/../src" *)
      let dir =
        match Runtime_attributes.file_in_package ~dir:source_dir "" with
        | "" -> Literals.node_current
        | directory ->
          (* without the "/" that ends the path of a directory *)
          String.sub directory 0 (String.length directory - 1)
      in
      export (Ext_path.node_path_from_dir ~dir file.path)
    | Some package, None when package = file.package ->
      cannot_import
        "the compiler was not given the directory of this file in its package. \
         The build system passes it; a tool that runs the compiler with \
         -bs-package-name has to pass -bs-source-dir too."
    | _ when not (Lam_compile_env.can_import_file file) ->
      cannot_import
        "its file is outside its package, so only the modules of that package \
         can import it."
    | _ -> export ~file (Variant_runtime.Instance.file_to_string file))

(* The function a JSX external refers to; [Translcore] only builds [Pjsx]
   for [Decl_val] externals that aren't the module itself *)
let jsx_callee
    ({kind; module_; scopes; variadic = _; effective_arity = _} :
      External_ffi_types.external_decl) =
  match (kind, module_) with
  | Decl_val {name}, None -> translate_scoped_module_val None name scopes
  | Decl_val {name}, Some (Module_named emn) ->
    translate_scoped_module_val (Some emn) name scopes
  | Decl_val _, Some Module_itself
  | ( ( Decl_send _ | Decl_new _ | Decl_get _ | Decl_set _ | Decl_get_index
      | Decl_set_index ),
      _ ) ->
    assert false

let translate_scoped_access scopes obj =
  match scopes with
  | [] -> obj
  | x :: xs -> List.fold_left E.dot (E.dot obj x) xs

let translate_ffi (cxt : Lam_compile_context.t) arg_types ~(prim_name : string)
    (decl : External_ffi_types.external_decl) (args : J.expression list) =
  let {External_ffi_types.kind; module_; scopes; variadic = splice; _} = decl in
  (* a bare [@module] binds the module itself under the primitive name *)
  let module_itself_name () : External_ffi_types.external_module_name =
    {
      bundle = prim_name;
      module_bind_name = Phint_nothing;
      import_attributes = None;
    }
  in
  let named_module : External_ffi_types.external_module_name option =
    match module_ with
    | Some (Module_named emn) -> Some emn
    | Some Module_itself | None -> None
  in
  (* the JS arguments of a call, spread when [@variadic] needs it *)
  let assemble_args arg_types args =
    if splice then
      let args, dynamic = assemble_args_has_splice arg_types args in
      if dynamic then E.variadic_args args else args
    else assemble_args_no_splice arg_types args
  in
  let mark_new_object () =
    (* handle [@@new]: mark the bound identifier (if any) as an object;
       order matters, since the property affects later code generation *)
    match cxt.continuation with
    | Declare (_, id) | Assign id -> Ext_ident.make_js_object id
    | EffectCall _ | NeedValue _ -> ()
  in
  match (kind, module_) with
  | Decl_val _, Some Module_itself when decl.effective_arity = 0 -> (
    (* the module itself, as a value. A call applies it to the arguments of a
       function type that the external does not spell out, as a global value
       is applied below. With [@ignore] arguments only, it stays the module:
       they are not passed, and their effects are statements of their own. *)
    let e = external_var (module_itself_name ()) in
    match (arg_types, args) with
    | [], _ :: _ ->
      (* The external's type does not spell out its parameters, as for a
         type [fn] defined as [unit => int]. The module is called as the
         ReScript function value it is typed as, so [m(())] gives [m()], as
         [let g = m; g(())] does. *)
      E.call ~info:Js_call_info.ml_unknown_arity_call e args
    | _ -> e)
  | Decl_val _, Some Module_itself ->
    (* the module itself, called as a function *)
    let fn = external_var (module_itself_name ()) in
    E.call ~info:Js_call_info.js_call fn (assemble_args arg_types args)
  | Decl_new _, Some Module_itself ->
    (* the module itself, as a class *)
    let fn = external_var (module_itself_name ()) in
    let args = assemble_args_no_splice arg_types args in
    (* TODO: fix in rest calling convention *)
    mark_new_object ();
    E.new_ fn args
  | ( (Decl_send _ | Decl_get _ | Decl_set _ | Decl_get_index | Decl_set_index),
      Some Module_itself ) ->
    assert false (* rejected during resolution *)
  | Decl_val {name}, _ when decl.effective_arity = 0 -> (
    (* a global value. A call applies it to the arguments of a function type
       that the external does not spell out, or to the [@ignore] arguments
       of one that it does, which are not passed. *)
    let e = translate_scoped_module_val named_module name scopes in
    match (arg_types, args) with
    | _, [] -> e
    | [], _ ->
      (* The external's type does not spell out its parameters, as for
         [@val external cb: cb = "cb"] with [type cb = unit => unit]. It is
         called as the ReScript function value it is typed as, so [cb(())]
         gives [cb()], as for the module itself above. *)
      E.call ~info:Js_call_info.ml_unknown_arity_call e args
    | _ :: _, _ ->
      E.call ~info:Js_call_info.js_call e
        (assemble_args_no_splice arg_types args))
  | Decl_val {name = fn}, _ ->
    (* a global (possibly module-scoped) function call *)
    let fn = translate_scoped_module_val named_module fn scopes in
    E.call ~info:Js_call_info.js_call fn (assemble_args arg_types args)
  | Decl_new {name = fn}, _ ->
    let args = assemble_args arg_types args in
    let fn = translate_scoped_module_val named_module fn scopes in
    mark_new_object ();
    E.new_ fn args
  | Decl_send {name}, _ -> (
    match args with
    | self :: args ->
      (* PR2162 [self_type] more checks in syntax:
         - should not be [@as] *)
      let arg_types =
        match arg_types with
        | _self_type :: arg_types -> arg_types
        | [] -> assert false
      in
      let args = assemble_args arg_types args in
      let self = translate_scoped_access scopes self in
      E.call ~info:Js_call_info.js_call (E.dot self name) args
    | _ -> assert false)
  | Decl_get {name}, _ -> (
    match assemble_args_no_splice arg_types args with
    | [obj] ->
      let obj = translate_scoped_access scopes obj in
      E.dot obj name
    | _ ->
      (* This should have been caught in the frontend validation. *)
      invalid_arg
        "Internal compiler error: @get external called with wrong number of \
         arguments. Expected exactly one object argument."
      (* Note these assertion happens in call site *))
  | Decl_set {name}, _ -> (
    match assemble_args_no_splice arg_types args with
    | [obj; v] ->
      let obj = translate_scoped_access scopes obj in
      E.assign (E.dot obj name) v
    | _ -> assert false)
  | Decl_get_index, _ -> (
    match assemble_args_no_splice arg_types args with
    | [obj; v] ->
      Js_of_lam_array.ref_array (translate_scoped_access scopes obj) v
    | _ -> assert false)
  | Decl_set_index, _ -> (
    match assemble_args_no_splice arg_types args with
    | [obj; v; value] ->
      Js_of_lam_array.set_array (translate_scoped_access scopes obj) v value
    | _ -> assert false)
