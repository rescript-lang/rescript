(* The JavaScript of [%raw], [%ffi], [%%raw] and regular expression literals,
   parsed once, both to report its syntax errors and to classify it. *)

type source = {
  code: string;
  loc: Location.t;
  offset: int;  (** [code] starts this many bytes after the start of [loc] *)
  written: (string * (int -> int)) option;
      (** How [code] is written in the file if that differs, and the offset
          there of an offset in [code] *)
}

let of_raw_source (source : Parsetree.raw_source) =
  (* The payload starts at its opening quote or backquote. *)
  let loc = Ast_raw.payload_loc source in
  match source with
  | Raw_string {txt} -> {code = txt; loc; offset = 1; written = None}
  | Raw_template {txt} ->
    let code, written_offset =
      String_literal.decode_raw_template_source_with_offsets txt
    in
    {code; loc; offset = 1; written = Some (txt, written_offset)}

(* The payload of a [raw] or [ffi] extension that the parser did not turn into
   a node, such as a braced one *)
let of_payload (payload : Parsetree.payload) =
  let braced =
    match payload with
    | PStr [{pstr_desc = Pstr_eval ({pexp_desc = Pexp_braces _}, _)}] -> true
    | _ -> false
  in
  match Ast_payload.unwrap_payload_expression payload with
  | PStr
      [
        {
          pstr_desc =
            Pstr_eval
              ({pexp_desc = Pexp_constant (Pconst_string s); pexp_loc = loc}, _);
        };
      ] ->
    if braced then
      (* An ordinary string expression, so its escapes are decoded *)
      Some
        {
          code = String_literal.string_semantic s;
          loc;
          offset = 0;
          written = None;
        }
    else
      Some
        (of_raw_source (Raw_string {txt = String_literal.string_source s; loc}))
  | PStr
      [
        {
          pstr_desc =
            Pstr_eval
              ( {
                  pexp_desc =
                    Pexp_template {source_segments = [source]; values = []};
                },
                _ );
        };
      ] ->
    Some (of_raw_source (Raw_template source))
  | _ -> None

let check {code; loc; offset; written} errors =
  Bs_flow_ast_utils.check_flow_errors ~loc ~offset ~source:code
    ?written:(Option.map fst written) ?written_offset:(Option.map snd written)
    errors

let parse source =
  let program, errors, ends_in_line_comment =
    Classify_function.parse_exp source.code
  in
  check source errors;
  let kind = Classify_function.classify_exp program in
  let js : Js_raw_info.t =
    {
      code = source.code;
      code_info = Exp (if errors = [] then kind else Js_exp_unknown);
      ends_in_line_comment;
    }
  in
  (program, kind, js)

let expression source =
  let _, kind, js = parse source in
  match kind with
  | Js_function {arity} -> (js, Some arity)
  | Js_literal _ | Js_exp_unknown -> (js, None)

let regexp ~loc ~pattern ~flags =
  let code = "/" ^ pattern ^ "/" ^ flags in
  let program, _, js = parse {code; loc; offset = 0; written = None} in
  match program with
  | _, RegExpLiteral _ -> js
  | _ ->
    Loc_report.raise_errorf ~loc
      "Syntax error: a valid JS regex literal expected"

let statements source : Js_raw_info.t =
  let program, errors = Parser_flow.parse_program false None source.code in
  check source errors;
  {
    code = source.code;
    code_info = Stmt (Classify_function.classify_program program);
    ends_in_line_comment = false;
  }
