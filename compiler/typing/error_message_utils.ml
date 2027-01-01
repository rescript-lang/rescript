type extract_concrete_typedecl =
  Env.t -> Types.type_expr -> Path.t * Path.t * Types.type_declaration

(* The JSX module affects type-error suggestions for the active request. *)
let configured_jsx_module_key = Request_local.new_key (fun () -> ref None)
let configured_jsx_module () = Domain.DLS.get configured_jsx_module_key

(* The JSX transform capitalizes the module name it is given, so do the same. *)
let set_configured_jsx_module module_name =
  configured_jsx_module () := Some (String.capitalize_ascii module_name)

let with_configured_jsx_module s =
  match !(configured_jsx_module ()) with
  | None -> s
  | Some module_name -> module_name ^ "." ^ s

module Parser : sig
  type comment

  val extract_text_at_loc : Location.t -> string

  val parse_source : (string -> Parsetree.structure * comment list) ref

  val reprint_source : (Parsetree.structure -> comment list -> string) ref

  val parse_expr_at_loc :
    Warnings.loc -> (Parsetree.expression * comment list) option

  val reprint_expr_at_loc :
    ?mapper:(Parsetree.expression -> Parsetree.expression option) ->
    Warnings.loc ->
    string option

  val print_expr : Parsetree.expression -> string
  (** The source of an expression, without its comments *)
end = struct
  type comment

  let parse_source : (string -> Parsetree.structure * comment list) ref =
    ref (fun _ -> ([], []))

  let reprint_source : (Parsetree.structure -> comment list -> string) ref =
    ref (fun _ _ -> "")

  let extract_location_string ~src (loc : Location.t) =
    let start_pos = loc.loc_start in
    let end_pos = loc.loc_end in
    let start_offset = start_pos.pos_cnum in
    let end_offset = end_pos.pos_cnum in
    String.sub src start_offset (end_offset - start_offset)

  let extract_text_at_loc loc =
    if loc.Location.loc_start.pos_fname = "_none_" then ""
    else
      try
        (* TODO: Maybe cache later on *)
        let src = File_io.load_file loc.Location.loc_start.pos_fname in
        extract_location_string ~src loc
      with _ -> ""

  let parse_expr_at_loc loc =
    let sub_src = extract_text_at_loc loc in
    let parsed, comments = !parse_source sub_src in
    match parsed with
    | [{Parsetree.pstr_desc = Pstr_eval (exp, _)}] -> Some (exp, comments)
    | _ -> None

  let wrap_in_structure exp =
    [{Parsetree.pstr_desc = Pstr_eval (exp, []); pstr_loc = Location.none}]

  let print_expr exp = !reprint_source (wrap_in_structure exp) [] |> String.trim

  let reprint_expr_at_loc ?(mapper = fun _ -> None) loc =
    match parse_expr_at_loc loc with
    | Some (exp, comments) -> (
      match mapper exp with
      | Some exp ->
        Some (!reprint_source (wrap_in_structure exp) comments |> String.trim)
      | None -> None)
    | None -> None
end

let type_expr ppf typ =
  (* print a type and avoid infinite loops *)
  Printtyp.reset_and_mark_loops typ;
  Printtyp.type_expr ppf typ

type jsx_prop_error_info = {
  fields: Types.label_declaration list;
  props_record_path: Path.t;
  jsx_type: [`Fragment | `CustomComponent | `LowercaseComponent];
}

type type_clash_statement = FunctionCall
type type_clash_context =
  | SetRecordField of string (* field name *)
  | RecordField of {
      jsx: jsx_prop_error_info option;
      record_type: Types.type_expr;
      field_name: string;
      optional: bool;
    }
  | ArrayValue
  | TaggedTemplateValue
  | IfCondition
  | AssertCondition
  | IfReturn
  | TernaryReturn
  | SwitchReturn
  | LetUnwrapReturn
  | TryReturn
  | StringConcat
  | ComparisonOperator
  | WhileCondition
  | MathOperator of {
      for_float: bool;
      operator: string;
      is_constant: string option;
    }
  | FunctionArgument of {optional: bool; name: string option}
  | JsxComponent
  | BracedIdent
  | Statement of type_clash_statement
  | ForLoopCondition
  | Await

let fprintf = Format.fprintf

let error_type_text ppf type_clash_context =
  let text =
    match type_clash_context with
    | Some (Statement FunctionCall) -> "This function call returns:"
    | Some (MathOperator {is_constant = Some _}) -> "This value has type:"
    | Some ArrayValue -> "This array item has type:"
    | Some TaggedTemplateValue -> "This interpolated value has type:"
    | Some (SetRecordField _) ->
      "You're assigning something to this field that has type:"
    | Some JsxComponent -> "This JSX tag has type:"
    | _ -> "This has type:"
  in
  fprintf ppf "%s" text

let error_expected_type_text ppf type_clash_context =
  match type_clash_context with
  | Some (FunctionArgument {optional; name}) ->
    fprintf ppf "But this%s function argument"
      (match optional with
      | false -> ""
      | true -> " optional");

    (match name with
    | Some name -> fprintf ppf " @{<info>~%s@}" name
    | None -> ());

    fprintf ppf " is expecting:"
  | Some JsxComponent -> fprintf ppf "But JSX component positions require:"
  | Some ComparisonOperator ->
    fprintf ppf "But it's being compared to something of type:"
  | Some SwitchReturn -> fprintf ppf "But this switch is expected to return:"
  | Some LetUnwrapReturn ->
    fprintf ppf "But this @{<info>let?@} is used where this type is expected:"
  | Some TryReturn -> fprintf ppf "But this try/catch is expected to return:"
  | Some WhileCondition ->
    fprintf ppf "But a @{<info>while@} loop condition must always be of type:"
  | Some ForLoopCondition ->
    fprintf ppf "But a @{<info>for@} loop bounds must always be of type:"
  | Some IfCondition ->
    fprintf ppf "But @{<info>if@} conditions must always be of type:"
  | Some AssertCondition -> fprintf ppf "But assertions must always be of type:"
  | Some IfReturn ->
    fprintf ppf "But this @{<info>if@} statement is expected to return:"
  | Some TernaryReturn -> fprintf ppf "But this ternary is expected to return:"
  | Some ArrayValue ->
    fprintf ppf "But this array is expected to have items of type:"
  | Some TaggedTemplateValue ->
    fprintf ppf "But this tag expects interpolations of type:"
  | Some (SetRecordField _) -> fprintf ppf "But the record field is of type:"
  | Some
      (RecordField {field_name = "children"; jsx = Some {jsx_type = `Fragment}})
    ->
    fprintf ppf "But children of JSX fragments must be of type:"
  | Some
      (RecordField
         {field_name = "children"; jsx = Some {jsx_type = `CustomComponent}}) ->
    fprintf ppf "But children passed to this component must be of type:"
  | Some (RecordField {field_name; jsx = Some _}) ->
    fprintf ppf "But the component prop @{<info>%s@} is expected to have type:"
      field_name
  | Some (RecordField {field_name}) ->
    fprintf ppf "But the record field @{<info>%s@} is expected to have type:"
      field_name
  | Some (Statement FunctionCall) -> fprintf ppf "But it's expected to return:"
  | Some (MathOperator {operator}) ->
    fprintf ppf
      "But it's being used with the @{<info>%s@} operator, which works on:"
      operator
  | Some StringConcat -> fprintf ppf "But string concatenation is expecting:"
  | Some Await ->
    fprintf ppf
      "But you're using @{<info>await@} on this expression, so it is expected \
       to be of type:"
  | Some BracedIdent | None -> fprintf ppf "But it's expected to have type:"

let is_record_type ~(extract_concrete_typedecl : extract_concrete_typedecl) ~env
    ty =
  try
    match extract_concrete_typedecl env ty with
    | _, _, {Types.type_kind = Type_record _; _} -> true
    | _ -> false
  with _ -> false

let is_variant_type ~(extract_concrete_typedecl : extract_concrete_typedecl)
    ~env ty =
  try
    match extract_concrete_typedecl env ty with
    | _, _, {Types.type_kind = Type_variant _; _} -> true
    | _ -> false
  with _ -> false

(* The type [name], such as [element], of the configured JSX module, if that
   module is in scope and declares it. A builtin type, such as [string] in a
   library that renders to strings, is not specific to JSX and is left out:
   only a [Pdot] is a type of some module. *)
let configured_jsx_type ~env name =
  match !(configured_jsx_module ()) with
  | None -> None
  | Some module_name -> (
    try
      let path =
        Env.lookup_type (Ldot (Longident.parse module_name, name)) env
      in
      let {Types.type_params} = Env.find_type path env in
      (* Expanding a type changes the levels of its arguments, so don't use the
         declaration's own parameters. *)
      let args = List.map (fun _ -> Ctype.newvar ()) type_params in
      let ty = Ctype.newconstr path args in
      match Ctype.expand_head env ty with
      | {desc = Tconstr (Pdot _, _, _)} -> Some ty
      | _ -> None
    with _ -> None)

(* Whether [ty] is the type [name] of the configured JSX module, which may
   define it or alias that of another module. *)
let is_jsx_type ~env name ty =
  match Ctype.expand_head env ty with
  | {desc = Tconstr _} as ty -> (
    match configured_jsx_type ~env name with
    | Some jsx_type -> Ctype.moregeneral env true jsx_type ty
    | None -> false)
  | _ -> false

let is_jsx_element_type ~env ty = is_jsx_type ~env "element" ty

(* The path of the value [name] of the configured JSX module, if that module is
   in scope and declares it as a JSX element, such as [null], or, given
   [argument], as a function that makes one from a value of the type
   [argument], such as [string]. *)
let configured_jsx_value ?argument ~env name =
  match !(configured_jsx_module ()) with
  | None -> None
  | Some module_name -> (
    try
      let _, {Types.val_type} =
        Env.lookup_value (Ldot (Longident.parse module_name, name)) env
      in
      let gives_element =
        match (argument, Ctype.expand_head env val_type) with
        | Some argument, {desc = Tarrow ([{lbl = Nolabel; typ}], result)} ->
          Ctype.moregeneral env true typ argument
          && is_jsx_element_type ~env result
        | Some _, _ -> false
        | None, ty -> is_jsx_element_type ~env ty
      in
      if gives_element then Some (module_name ^ "." ^ name) else None
    with _ -> None)

let is_jsx_component_type ~env ty = is_jsx_type ~env "component" ty

(* Whether the clash in [trace] is that of an option of a JSX element, passed as
   it is to an optional prop or argument: that takes the option with [?]. The
   [context] is about the whole value, so an option inside it, such as the
   return type of a render prop, doesn't count. Neither does a [children] prop,
   since children between tags can't be written with [?]. *)
let is_jsx_element_option_for_optional ~env context trace =
  match (context, trace) with
  | Some (RecordField {field_name = "children"}), _ -> false
  | ( Some
        ( RecordField {optional = true; jsx = Some _}
        | FunctionArgument {optional = true} ),
      (_, {Types.desc = Tconstr (path, [ty], _)}) :: _ ) ->
    Path.same path Predef.path_option && is_jsx_element_type ~env ty
  | _ -> false

(* The code that passes the option at [loc] to the optional prop or labelled
   argument [name], or [None] if the source at [loc] is not a whole expression,
   as when parentheses in it are left out of its location *)
let optional_value_code ~kind ~name loc =
  let name =
    Res_printer.print_ident_like name |> Res_doc.to_string ~width:max_int
  in
  match Parser.parse_expr_at_loc loc with
  | Some (expression, _) ->
    let value = Parser.print_expr expression in
    let is_punned = value = name in
    let code =
      match (kind, expression) with
      | `Prop, _ when is_punned -> "?" ^ value
      | ( `Prop,
          {
            pexp_desc = Pexp_ident _ | Pexp_field _ | Pexp_construct _;
            pexp_attributes = [];
          } ) ->
        name ^ "=?" ^ value
      | `Prop, _ -> name ^ "=?{" ^ value ^ "}"
      | `Argument, _ when is_punned -> "~" ^ name ^ "?"
      | `Argument, _ -> "~" ^ name ^ "=?" ^ value
    in
    Some (code, is_punned)
  | None -> None

let print_code_example ppf = function
  | Some (code, _is_punned) -> fprintf ppf ", like: @{<info>%s@}" code
  | None -> ()

(* Whether the hints about converting a value to a JSX element have something
   to say about a value of type [path]. For others, a later hint may fit, such
   as the one for a coercion. *)
let is_convertible_to_jsx_element path =
  List.exists (Path.same path)
    Predef.[path_int; path_string; path_float; path_option; path_array]

(* Whether the constructors or fields of [ty] are known *)
let is_concrete_type ~(extract_concrete_typedecl : extract_concrete_typedecl)
    ~env ty =
  try
    ignore (extract_concrete_typedecl env ty);
    true
  with _ -> false

let get_variant_constructors
    ~(extract_concrete_typedecl : extract_concrete_typedecl) ~env ty =
  match extract_concrete_typedecl env ty with
  | _, _, {Types.type_kind = Type_variant (constructors, layout_ref); _} ->
    Some (constructors, Variant_runtime.get_layout layout_ref)
  | _ -> None

let extract_string_constant text =
  match !Parser.parse_source text with
  | ( [
        {
          Parsetree.pstr_desc =
            Pstr_eval ({pexp_desc = Pexp_constant (Pconst_string payload)}, _);
        };
      ],
      _ ) ->
    Some (String_literal.string_semantic payload)
  | _ -> None

let print_object_vs_record_hint ppf ~loc =
  fprintf ppf
    "@,\
     @,\
     You're passing a @{<error>ReScript object@} where a @{<info>record@} is \
     expected. Objects are written with quoted keys, and records with unquoted \
     keys.";
  let suggested_rewrite =
    Parser.reprint_expr_at_loc loc ~mapper:(fun exp ->
        match exp.Parsetree.pexp_desc with
        | Pexp_object_literal fields ->
          Some
            (Ast_helper.Exp.record ~loc:exp.pexp_loc
               (List.map
                  (fun ((s : String_literal.string_literal Asttypes.loc), e) ->
                    {
                      Parsetree.lid =
                        {
                          s with
                          txt =
                            Longident.Lident
                              (String_literal.string_source s.txt);
                        };
                      x = e;
                      opt = false;
                    })
                  fields)
               None)
        | _ -> None)
  in
  fprintf ppf
    "@,@,Possible solutions: @,- Rewrite the object to a record%s@{<info>%s@}@,"
    (match suggested_rewrite with
    | Some _ -> ", like: "
    | None -> "")
    (match suggested_rewrite with
    | Some rewrite -> rewrite
    | None -> "")

let print_extra_type_clash_help ~extract_concrete_typedecl ~env loc ppf
    (bottom_aliases : (Types.type_expr * Types.type_expr) option) trace
    type_clash_context =
  match (type_clash_context, bottom_aliases) with
  | Some (MathOperator {for_float; operator; is_constant}), _ -> (
    let operator_for_other_type =
      match operator with
      | "+" -> "+."
      | "+." -> "+"
      | "/" -> "/."
      | "/." -> "/"
      | "-" -> "-."
      | "*" -> "*."
      | "*." -> "*"
      | v -> v
    in
    let operator_text =
      match operator.[0] with
      | '+' -> "add"
      | '-' -> "subtract"
      | '/' -> "divide"
      | '*' -> "multiply"
      | _ -> "compute"
    in
    (* TODO check int vs float explicitly before showing this *)
    (match (operator, bottom_aliases) with
    | "+", Some ({Types.desc = Tconstr (p1, _, _)}, {desc = Tconstr (p2, _, _)})
      when Path.same Predef.path_string p1 || Path.same Predef.path_string p2 ->
      fprintf ppf
        "\n\n\
        \  Are you looking to concatenate strings? Use the operator \
         @{<info>++@}, which concatenates strings.\n\n\
        \  Possible solutions:\n\
        \  - Change the @{<info>+@} operator to @{<info>++@} to concatenate \
         strings instead."
    | _ ->
      fprintf ppf
        "\n\n\
        \  Floats and ints have their own mathematical operators. This means \
         you cannot %s a float and an int without converting between the two.\n\n\
        \  Possible solutions:\n\
        \  - Ensure all values in this calculation have the type @{<info>%s@}. \
         You can convert between floats and ints via @{<info>Float.toInt@} and \
         @{<info>Int.fromFloat@}."
        operator_text
        (if for_float then "float" else "int"));
    match (is_constant, bottom_aliases) with
    | Some constant, _ ->
      if for_float then
        fprintf ppf
          "\n\
          \  - Make @{<info>%s@} a @{<info>float@} by adding a trailing dot: \
           @{<info>%s.@}"
          constant constant
      else
        fprintf ppf
          "\n\
          \  - Make @{<info>%s@} an @{<info>int@} by removing the dot or \
           explicitly converting to int"
          constant
    | _, Some ({Types.desc = Tconstr (p1, _, _)}, {desc = Tconstr (p2, _, _)})
      -> (
      match (Path.name p1, Path.name p2) with
      | "float", "int" | "int", "float" ->
        fprintf ppf
          "\n\
          \  - Change the operator to @{<info>%s@}, which works on @{<info>%s@}"
          operator_for_other_type
          (if for_float then "int" else "float")
      | _ -> ())
    | _ -> ())
  | Some SwitchReturn, _ ->
    fprintf ppf
      "\n\n\
      \  All branches in a @{<info>switch@} must return the same type.@,\
       To fix this, change your branch to return the expected type."
  | Some LetUnwrapReturn, bottom_aliases -> (
    let kind =
      match bottom_aliases with
      | Some ({Types.desc = Tconstr (p, _, _)}, _)
        when Path.same p Predef.path_option ->
        `Option
      | Some (_, {Types.desc = Tconstr (p, _, _)})
        when Path.same p Predef.path_option ->
        `Option
      | Some ({Types.desc = Tconstr (p, _, _)}, _)
        when Path.same p Predef.path_result ->
        `Result
      | Some (_, {Types.desc = Tconstr (p, _, _)})
        when Path.same p Predef.path_result ->
        `Result
      | _ -> `Unknown
    in
    match kind with
    | `Option ->
      fprintf ppf
        "\n\n\
        \  This @{<info>let?@} unwraps an @{<info>option@}; use it where the \
         enclosing function or let binding returns an @{<info>option@} so \
         @{<info>None@} can propagate.\n\n\
        \  Possible solutions:\n\
        \  - Change the enclosing function or let binding to return \
         @{<info>option<'t>@} and use @{<info>Some@} for success; \
         @{<info>let?@} will propagate @{<info>None@}.\n\
        \  - Replace @{<info>let?@} with a @{<info>switch@} and handle the \
         @{<info>None@} case explicitly.\n\
        \  - If you want a default value instead of early return, unwrap using \
         @{<info>Option.getOr(default)@}."
    | `Result ->
      fprintf ppf
        "\n\n\
        \  This @{<info>let?@} unwraps a @{<info>result@}; use it where the \
         enclosing function or let binding returns a @{<info>result@} so \
         @{<info>Error@} can propagate.\n\n\
        \  Possible solutions:\n\
        \  - Change the enclosing function or let binding to return \
         @{<info>result<'ok, 'error>@}; use @{<info>Ok@} for success, and \
         @{<info>let?@} will propagate @{<info>Error@}.\n\
        \  - Replace @{<info>let?@} with a @{<info>switch@} and handle the \
         @{<info>Error@} case explicitly.\n\
        \  - If you want a default value instead of early return, unwrap using \
         @{<info>Result.getOr(default)@}."
    | `Unknown ->
      fprintf ppf
        "\n\n\
        \  @{<info>let?@} can only be used in a context that expects \
         @{<info>option@} or @{<info>result@}.\n\n\
        \  Possible solutions:\n\
        \  - Change the enclosing function or let binding to return an \
         @{<info>option<'t>@} or @{<info>result<'ok, 'error>@} and propagate \
         with @{<info>Some/Ok@}.\n\
        \  - Replace @{<info>let?@} with a @{<info>switch@} and handle the \
         @{<info>None/Error@} case explicitly.\n\
        \  - If you want a default value instead of early return, unwrap using \
         @{<info>Option.getOr(default)@} or @{<info>Result.getOr(default)@}.")
  | Some TryReturn, _ ->
    fprintf ppf
      "\n\n\
      \  The @{<info>try@} body and the @{<info>catch@} block must return the \
       same type.@,\
       To fix this, change your try/catch blocks to return the expected type."
  | Some IfCondition, _ ->
    fprintf ppf
      "\n\n\
      \  To fix this, change the highlighted code so it evaluates to a \
       @{<info>bool@}."
  | Some Await, _ ->
    fprintf ppf
      "\n\n\
      \  You're trying to await something that is not a promise.\n\n\
       Possible solutions:\n\
      \  - Remove the @{<info>await@} if this is not expected to be a promise\n\
      \  - Wrap the expression in @{<info>Promise.resolve@} to convert the \
       expression to a promise"
  | Some JsxComponent, _ ->
    fprintf ppf
      "\n\n\
      \  JSX tags must be React components, not plain functions.\n\n\
      \  Possible solutions:\n\
      \  - If this function takes labeled props, annotate it with \
       @{<info>@react.component@}\n\
      \  - If this function takes a single props record, annotate it with \
       @{<info>@react.componentWithProps@}\n\
      \  - If this is already a valid component-like value, wrap it with \
       @{<info>%s(...)@}"
      (with_configured_jsx_module "component")
  | Some IfReturn, _ ->
    fprintf ppf
      "\n\n\
      \  @{<info>if@} expressions must return the same type in all branches \
       (@{<info>if@}, @{<info>else if@}, @{<info>else@})."
  | Some TernaryReturn, _ ->
    fprintf ppf
      "\n\n\
      \  Ternaries (@{<info>?@} and @{<info>:@}) must return the same type in \
       both branches."
  | Some ComparisonOperator, _ ->
    fprintf ppf "\n\n  You can only compare things of the same type."
  | Some ArrayValue, Some ({desc = Tobject _}, ({Types.desc = Tconstr _} as t1))
    when is_record_type ~extract_concrete_typedecl ~env t1 ->
    (* The array-item mismatch is an object-vs-record confusion; give the
       specific hint rather than the generic array advice. *)
    print_object_vs_record_hint ppf ~loc
  | Some ArrayValue, _ ->
    fprintf ppf
      "\n\n\
      \  Arrays can only contain items of the same type.\n\n\
      \  Possible solutions:\n\
      \  - Convert all values in the array to the same type.\n\
      \  - Use a tuple, if your array is of fixed length. Tuples can mix types \
       freely, and compiles to a JavaScript array. Example of a tuple: `let \
       myTuple = (10, \"hello\", 15.5, true)"
  | _, Some ({desc = Tarrow _}, expected)
    when is_jsx_component_type ~env expected ->
    fprintf ppf
      "\n\n\
      \  A React component is expected here, but this expression is a plain \
       function.\n\n\
      \  Possible solutions:\n\
      \  - Extract it to a component annotated with @{<info>@react.component@} \
       or @{<info>@react.componentWithProps@}\n\
      \  - If this is already a valid component-like value, wrap it with \
       @{<info>%s(...)@}"
      (with_configured_jsx_module "component")
  | _, Some (_, {desc = Tconstr (p2, _, _)}) when Path.same Predef.path_dict p2
    ->
    fprintf ppf
      "@,@,Dicts are written like: @{<info>dict{\"a\": 1, \"b\": 2}@}@,"
  | ( _,
      Some
        (({Types.desc = Tconstr (_p1, _, _)} as ty), {desc = Tconstr (p2, _, _)})
    )
    when Path.same Predef.path_unit p2 ->
    fprintf ppf "\n\n";
    if is_jsx_element_type ~env ty then
      fprintf ppf
        "  - Did you forget to wrap this + adjacent JSX in a JSX fragment \
         (@{<info><></>@})?\n\
        \  - Did you mean to assign this to a variable?\n\n"
    else
      fprintf ppf
        "  - Did you mean to assign this to a variable?\n\
        \  - If you don't care about the result of this expression, you can \
         assign it to @{<info>_@} via @{<info>let _ = ...@} or pipe it to \
         @{<info>ignore@} via @{<info>expression->ignore@}\n\n"
  | _, Some ({desc = Tobject _}, ({Types.desc = Tconstr _} as t1))
    when is_record_type ~extract_concrete_typedecl ~env t1 ->
    print_object_vs_record_hint ppf ~loc
  | _, Some ({Types.desc = Tconstr (p1, _, _)}, _)
    when Path.same p1 Predef.path_promise ->
    fprintf ppf "\n\n  - Did you mean to await this promise before using it?\n"
  | _, Some ({Types.desc = Tconstr (p1, _, _)}, {Types.desc = Ttuple _})
    when Path.same p1 Predef.path_array ->
    let suggested_rewrite =
      Parser.reprint_expr_at_loc loc ~mapper:(fun exp ->
          match exp.Parsetree.pexp_desc with
          | Pexp_array items ->
            Some {exp with Parsetree.pexp_desc = Pexp_tuple items}
          | _ -> None)
    in
    fprintf ppf
      "\n\n  - Fix this by passing a tuple instead of an array%s@{<info>%s@}\n"
      (match suggested_rewrite with
      | Some _ -> ", like: "
      | None -> "")
      (match suggested_rewrite with
      | Some rewrite -> rewrite
      | None -> "")
  | _, Some (({desc = Tconstr (p, type_params, _)} as ty), expected)
    when is_convertible_to_jsx_element p
         && is_jsx_element_type ~env expected
         && (not
               (is_jsx_element_option_for_optional ~env type_clash_context trace))
         && not (is_concrete_type ~extract_concrete_typedecl ~env expected) -> (
    (* Looking for a JSX element but got something else. A JSX module may also
       declare [element] as a variant; the hints for variants fit it better. *)
    (* A JSX module needs none of the functions the hints name, so a hint
       without its function is left out. *)
    let print_jsx_msg ?(extra = fun _ -> "") name =
      configured_jsx_value ~argument:ty ~env name
      |> Option.iter (fun target_fn ->
          fprintf ppf
            "@,\
             @,\
             In JSX, all content must be JSX elements. You can convert %s to a \
             JSX element with @{<info>%s@}%s.@,"
            name target_fn (extra target_fn))
    in

    match type_params with
    | _ when Path.same p Predef.path_int -> print_jsx_msg "int"
    | _ when Path.same p Predef.path_string -> print_jsx_msg "string"
    | _ when Path.same p Predef.path_float -> print_jsx_msg "float"
    | [_] when Path.same p Predef.path_option ->
      fprintf ppf
        "@,\
         @,\
         You need to unwrap this option to its underlying value first, then \
         turn that value into a JSX element.@,";
      configured_jsx_value ~env "null"
      |> Option.iter
           (fprintf ppf
              "For @{<info>None@}, you can use @{<info>%s@} to output nothing \
               into JSX.@,")
    | [tp] when Path.same p Predef.path_array && is_jsx_element_type ~env tp ->
      print_jsx_msg "array" ~extra:(fun target_fn ->
          " (for example by using a pipe: ->" ^ target_fn ^ ")")
    | [_] when Path.same p Predef.path_array ->
      configured_jsx_value ~argument:(Predef.type_array expected) ~env "array"
      |> Option.iter
           (fprintf ppf
              "@,\
               @,\
               You need to convert each item in this array to a JSX element \
               first, then use @{<info>%s@} to convert the array of JSX \
               elements into a single JSX element.@,")
    | _ -> ())
  | ( Some (RecordField {optional = true; field_name; jsx = None}),
      Some ({desc = Tconstr (p, _, _)}, _) )
    when Path.same Predef.path_option p ->
    fprintf ppf
      "@,\
       @,\
       @{<info>%s@} is an optional record field, and you're passing an \
       optional value to it.@,\
       Values passed to an optional record field don't need to be wrapped in \
       an option. You might need to adjust the type of the value supplied.\n\
      \       @,\
       Possible solutions: @,\
       - Unwrap the option from the value you're passing in@,\
       - If you really do want to pass the optional value, prepend the value \
       with @{<info>?@} to show you want to pass the option, like: \
       @{<info>{%s: ?%s@}}"
      field_name field_name
      (Parser.extract_text_at_loc loc)
  | ( Some (RecordField {optional = true; field_name; jsx = Some _}),
      Some ({desc = Tconstr (p, _, _)}, _) )
    when Path.same Predef.path_option p ->
    fprintf ppf
      "@,\
       @,\
       @{<info>%s@} is an optional component prop, and you're passing an \
       optional value to it.@,\
       Values passed to an optional component prop don't need to be wrapped in \
       an option. You might need to adjust the type of the value supplied.\n\
      \       @,\
       Possible solutions: @,\
       - Unwrap the option from the value you're passing in@,\
       - If you really do want to pass the optional value, prepend the value \
       with @{<info>?@} to show you want to pass the option%a"
      field_name print_code_example
      (optional_value_code ~kind:`Prop ~name:field_name loc)
  | ( Some (FunctionArgument {optional = true; name}),
      Some ({desc = Tconstr (p, _, _)}, _) )
    when Path.same Predef.path_option p -> (
    fprintf ppf
      "@,\
       @,\
       You're passing an optional value into an optional function argument.@,\
       Values passed to an optional function argument don't need to be wrapped \
       in an option. You might need to adjust the type of the value supplied.\n\
      \       @,\
       Possible solutions: @,\
       - Unwrap the option from the value you're passing in@,\
       - If you really do want to pass the optional value, ";
    let code =
      Option.bind name (fun name ->
          optional_value_code ~kind:`Argument ~name loc)
    in
    match code with
    | Some (_, true) ->
      fprintf ppf
        "add @{<info>?@} after the argument's name to show you want to pass \
         the option%a"
        print_code_example code
    | Some (_, false) | None ->
      fprintf ppf
        "prepend the value with @{<info>?@} to show you want to pass the \
         option%a"
        print_code_example code)
  | Some BracedIdent, Some (_, ({desc = Tconstr (_, _, _)} as t))
    when is_record_type ~extract_concrete_typedecl ~env t ->
    fprintf ppf
      "@,\
       @,\
       You might have meant to pass this as a record, but wrote it as a block.@,\
       Braces with a single identifier counts as a block, not a record with a \
       single (punned) field.@,\
       @,\
       Possible solutions: @,\
       - Write out the full record with field and value, like: @{<info>%s@}@,\
       - Return the expected record from the block"
      (match
         Parser.reprint_expr_at_loc
           ~mapper:(fun e ->
             match e.pexp_desc with
             | Pexp_ident {txt} ->
               Some
                 {
                   e with
                   pexp_desc =
                     Pexp_record
                       ([{lid = Location.mknoloc txt; opt = false; x = e}], None);
                 }
             | _ -> None)
           loc
       with
      | None -> ""
      | Some s -> s)
  | _, Some ({Types.desc = Tconstr (p1, _, _)}, {desc = Tvariant row_desc})
    when Path.same Predef.path_string p1 -> (
    (* Check if we have a string constant that could be a polymorphic variant constructor *)
    let target_expr_text = Parser.extract_text_at_loc loc in
    match extract_string_constant target_expr_text with
    | Some string_value -> (
      let variant_constructors = List.map fst row_desc.row_fields in
      let reprinted =
        Parser.reprint_expr_at_loc loc ~mapper:(fun exp ->
            match exp.Parsetree.pexp_desc with
            | Pexp_constant (Pconst_string payload) ->
              Some
                {
                  exp with
                  Parsetree.pexp_desc =
                    Pexp_variant (payload, {txt = []; loc = exp.pexp_loc});
                }
            | _ -> None)
      in
      match (reprinted, List.mem string_value variant_constructors) with
      | Some reprinted, true ->
        fprintf ppf
          "\n\n\
          \  Possible solutions:\n\
          \  - The constant passed matches one of the expected polymorphic \
           variant constructors. Did you mean to pass this as a polymorphic \
           variant? If so, rewrite @{<info>\"%s\"@} to @{<info>%s@}"
          (String_literal.encode_js_string string_value)
          reprinted
      | _ -> ())
    | None -> ())
  | _, Some ({Types.desc = Tconstr (p1, _, _)}, ({desc = Tconstr _} as t2))
    when Path.same Predef.path_string p1
         && is_variant_type ~extract_concrete_typedecl ~env t2 -> (
    (* Check if we have a string constant that could be a regular variant constructor *)
    let target_expr_text = Parser.extract_text_at_loc loc in
    match extract_string_constant target_expr_text with
    | Some string_value -> (
      let constructors, layout =
        Option.get (get_variant_constructors ~extract_concrete_typedecl ~env t2)
      in
      (* Extract runtime representations from constructor declarations *)
      let constructor_mappings =
        List.mapi
          (fun position (cd : Types.constructor_declaration) ->
            let constructor_name = Ident.name cd.cd_id in
            let runtime_repr =
              match Variant_runtime.constructor_tag layout position with
              | String s -> Some s
              | Int _ | Float _ | BigInt _ | Bool _ | Null | Undefined -> None
            in
            match runtime_repr with
            | Some repr -> Some (repr, constructor_name)
            | None -> None)
          constructors
        |> List.filter_map Fun.id
      in
      let matching_constructor =
        List.find_opt
          (fun (runtime_repr, _) -> runtime_repr = string_value)
          constructor_mappings
      in
      match matching_constructor with
      | Some (_, constructor_name) -> (
        let reprinted =
          Parser.reprint_expr_at_loc loc ~mapper:(fun exp ->
              match exp.Parsetree.pexp_desc with
              | Pexp_constant (Pconst_string _) ->
                Some
                  {
                    exp with
                    Parsetree.pexp_desc =
                      Pexp_construct
                        ( {txt = Lident constructor_name; loc = exp.pexp_loc},
                          {txt = []; loc = exp.pexp_loc} );
                  }
              | _ -> None)
        in
        match reprinted with
        | Some reprinted ->
          fprintf ppf
            "\n\n\
            \  Possible solutions:\n\
            \  - The constant passed matches the runtime representation of one \
             of the expected variant constructors. Did you mean to pass this \
             as a variant constructor? If so, rewrite @{<info>\"%s\"@} to \
             @{<info>%s@}"
            string_value reprinted
        | None -> ())
      | None -> ())
    | _ -> ())
  | _, Some (_supplied_type, target_type) ->
    (* Coercion should always target the top level types. *)
    let top_level_types =
      match trace with
      | (_, t1_top) :: (_, t2_top) :: _ -> Some (t1_top, t2_top)
      | _ -> None
    in
    (* Whether [:>] would convert to the expected type, and when the class rule
       refuses it, why: the coercion error explains that, while the clash
       alone shows two types that may both be the same class *)
    let can_show_coercion_message, class_refusal =
      match top_level_types with
      | Some ({Types.desc = Tvariant _}, {Types.desc = Tvariant _}) ->
        (* Subtyping polymorphic variants give some weird messages sometimes,
        so let's turn it off for now. For an example, turn them on again and try:
        ```
        let a: [#Resize | #KeyDown] = #Resize
        let b: [#Click] = a
        ```
        *)
        (false, None)
      | Some (t1, t2) -> (
        try
          Ctype.subtype env t1 t2 ();
          (true, None)
        with
        (* Only where the source states the target's class: the two types
           can then both read as that class, and the clash alone does not
           show what is missing. Two unrelated classes are plain to see. *)
        | Ctype.Subtype
            ( _,
              _,
              Some
                (Ctype.Class_not_stated
                   {source_class; source_ancestors; target_class} as ctx) )
          when List.mem target_class (source_class :: source_ancestors) ->
          (false, Some ctx)
        | Ctype.Subtype (_, _, Some (Ctype.Class_of_relative_module _ as ctx))
          ->
          (false, Some ctx)
        | _ -> (false, None))
      | None -> (false, None)
    in
    (match class_refusal with
    | Some ctx -> fprintf ppf "@,@[<v>%a@]" Printtyp.report_class_coercion ctx
    | None -> ());
    (* Name the target type as the message shows it, not its expansion. *)
    let target_type =
      match trace with
      | _ :: (t2_top, _) :: _ -> t2_top
      | _ -> target_type
    in
    let target_type_string = Format.asprintf "%a" type_expr target_type in
    let target_expr_text = Parser.extract_text_at_loc loc in
    let suggested_rewrite =
      (* The location of an expression leaves out the parentheses around its
         first or last operand, so the text alone may not be an expression,
         even when the wrapped text happens to parse. *)
      match Parser.parse_expr_at_loc loc with
      | None -> None
      | Some _ -> (
        match
          !Parser.parse_source
            (Printf.sprintf "(%s :> %s)" target_expr_text target_type_string)
        with
        | [], _ -> None
        | structure, comments ->
          Some (!Parser.reprint_source structure comments))
    in

    (* Suggesting coercion only makes sense for non-constant values. *)
    let is_constant =
      match !Parser.parse_source target_expr_text with
      | ( [{Parsetree.pstr_desc = Pstr_eval ({pexp_desc = Pexp_constant _}, _)}],
          _ ) ->
        true
      | _ -> false
    in

    if can_show_coercion_message && not is_constant then (
      fprintf ppf
        "@,\
         @,\
         Possible solutions: @,\
         - These types are compatible at runtime. You can use the coercion \
         operator to convert to the expected type";
      match suggested_rewrite with
      | Some rewrite -> fprintf ppf ": @{<info>%s@}@," rewrite
      | None -> fprintf ppf ": @{<info>:>@}@,")
  | _ -> ()

let type_clash_context_from_function sexp sfunct =
  let is_constant =
    match sexp.Parsetree.pexp_desc with
    | Pexp_constant (Pconst_integer (txt, _) | Pconst_float (txt, _)) ->
      Some txt
    | _ -> None
  in
  match sfunct.Parsetree.pexp_desc with
  | Pexp_ident
      {txt = Lident ("==" | "===" | "!=" | "!==" | ">" | ">=" | "<" | "<=")} ->
    Some ComparisonOperator
  | Pexp_ident {txt = Lident "++"} -> Some StringConcat
  | Pexp_ident {txt = Lident (("/." | "*." | "+." | "-.") as operator)} ->
    Some (MathOperator {for_float = true; operator; is_constant})
  | Pexp_ident {txt = Lident (("/" | "*" | "+" | "-") as operator)} ->
    Some (MathOperator {for_float = false; operator; is_constant})
  | _ -> None

let type_clash_context_for_function_argument ~label type_clash_context sarg0 =
  match type_clash_context with
  | Some (MathOperator {for_float; operator}) ->
    Some
      (MathOperator
         {
           for_float;
           operator;
           is_constant =
             (match sarg0.Parsetree.pexp_desc with
             | Pexp_constant (Pconst_integer (txt, _) | Pconst_float (txt, _))
               ->
               Some txt
             | _ -> None);
         })
  | None ->
    Some
      (FunctionArgument
         {
           optional = false;
           name =
             (match label with
             | Asttypes.Nolabel -> None
             | Optional {txt = l} | Labelled {txt = l} -> Some l);
         })
  | type_clash_context -> type_clash_context

let type_clash_context_in_statement sexp =
  match sexp.Parsetree.pexp_desc with
  | Pexp_apply {transformed_jsx = false} | Pexp_array_get _ | Pexp_array_set _
    ->
    Some (Statement FunctionCall)
  | _ -> None

let print_contextual_unification_error ppf t1 t2 =
  (* TODO: Maybe we should do the same for Null.t and Nullable.t as we do for options
     below, now that they also are more first class for values that might not exist? *)
  match (t1.Types.desc, t2.Types.desc) with
  | Tconstr (p1, _, _), Tconstr (p2, _, _)
    when Path.same p1 Predef.path_option
         && Path.same p2 Predef.path_option <> true ->
    fprintf ppf
      "@,\
       @\n\
       @[<v 0>You're expecting the value you're pattern matching on to be an \
       @{<info>option@}, but the value is actually not an option.@ Change your \
       pattern match to work on the concrete value (remove @{<error>Some(_)@} \
       or @{<error>None@} from the pattern) to make it work.@]"
  | Tconstr (p1, _, _), Tconstr (p2, _, _)
    when Path.same p2 Predef.path_option
         && Path.same p1 Predef.path_option <> true ->
    fprintf ppf
      "@,\
       @\n\
       @[<v 0>The value you're pattern matching on here is wrapped in an \
       @{<info>option@}, but you're trying to match on the actual value.@ Wrap \
       the highlighted pattern in @{<info>Some()@} to make it work.@]"
  | _ -> ()

let attributes_include_jsx_component_props (attrs : Parsetree.attributes) =
  attrs
  |> List.exists (fun ({Location.txt}, _) -> txt = "res.jsxComponentProps")

let path_to_jsx_component_name p =
  match p |> Path.name |> String.split_on_char '.' |> List.rev with
  | "props" :: component_name :: _ -> Some component_name
  | _ -> None

let get_jsx_component_props
    ~(extract_concrete_typedecl : extract_concrete_typedecl) env ty p =
  (* TODO: handle lowercase components using ReactDOM.domProps *)
  match Path.last p with
  (* Compare the types, not the names of the modules: the path of a module in
     a namespace differs from the name it is configured with. This also runs
     for records that aren't JSX and when there is no error, so it must not
     load the JSX module: that would make it a dependency of this file, which
     the build system doesn't know of. A fragment has loaded it already. *)
  | "fragmentProps" when Env.without_cmis (is_jsx_type ~env "fragmentProps") ty
    ->
    Some {props_record_path = p; fields = []; jsx_type = `Fragment}
  | "props" -> (
    try
      match extract_concrete_typedecl env ty with
      | ( _p0,
          _p,
          {Types.type_kind = Type_record (fields, _repr); type_attributes} )
        when attributes_include_jsx_component_props type_attributes ->
        Some {props_record_path = p; fields; jsx_type = `CustomComponent}
      | _ -> None
    with _ -> None)
  | _ -> None

let print_component_name ppf (p : Path.t) =
  match path_to_jsx_component_name p with
  | Some component_name -> fprintf ppf "@{<info><%s />@} " component_name
  | None -> ()

let print_component_wrong_prop_error ppf (p : Path.t)
    (_fields : Types.label_declaration list) name =
  fprintf ppf "@[<v>";
  (match name with
  | "children" ->
    fprintf ppf
      "@[<2>This JSX component does not accept child elements. It has no \
       @{<error>children@} prop "
  | _ ->
    fprintf ppf
      "@[<2>The prop @{<error>%s@} does not belong to the JSX component " name);
  print_component_name ppf p;
  fprintf ppf "@]@,@,"

let print_component_labels_missing_error ppf labels
    (error_info : jsx_prop_error_info) =
  fprintf ppf "@[<hov>The component ";
  print_component_name ppf error_info.props_record_path;
  fprintf ppf "is missing these required props:@\n";
  labels |> List.iter (fun lbl -> fprintf ppf "@ %s" lbl);
  fprintf ppf "@]"

let get_jsx_component_error_info ~extract_concrete_typedecl opath env ty_record
    () =
  match opath with
  | Some (p, _) ->
    get_jsx_component_props ~extract_concrete_typedecl env ty_record p
  | None -> None
