(*
  This CLI isn't used apart for this repo's testing purposes. The syntax
  itself is used by ReScript's compiler programmatically through various other apis.
*)

(* Prints ReScript with line breaks written as [newline] *)
let res_print_engine ~newline : Res_driver.print_engine =
  {
    print_implementation =
      (fun ~width ~filename:_ ~comments structure ->
        Compiler_request_output.write_stdout_binary
          (Res_printer.print_implementation ~width ~newline structure ~comments));
    print_interface =
      (fun ~width ~filename:_ ~comments signature ->
        Compiler_request_output.write_stdout_binary
          (Res_printer.print_interface ~width ~newline signature ~comments));
  }

(* command line flags *)
module Res_clflags : sig
  val recover : bool ref
  val print : string ref
  val width : int ref
  val file : string ref
  val interface : bool ref
  val jsx_version : int ref
  val jsx_module : string ref
  val jsx_elements : string option ref
  val test_ast_conversion : bool ref

  val parse : unit -> unit
end = struct
  let recover = ref false
  let width = ref 100

  let print = ref "res"
  let interface = ref false
  let jsx_version = ref (-1)
  let jsx_module = ref "react"
  let jsx_elements = ref None
  let file = ref ""
  let test_ast_conversion = ref false

  let usage =
    "\n\
     **This command line is for the repo developer's testing purpose only. DO \
     NOT use it in production**!\n\n"
    ^ "Usage:\n  res_parser <options> <file>\n\n" ^ "Examples:\n"
    ^ "  res_parser myFile.res\n" ^ "  res_parser -print ml myFile.res\n"
    ^ "  res_parser -print ast -interface myFile.resi\n\n" ^ "Options are:"

  let spec =
    [
      ("-recover", Arg.Unit (fun () -> recover := true), "Emit partial ast");
      ( "-print",
        Arg.String (fun txt -> print := txt),
        "Print either ml, ast, comments, tokens, doc or res. Default: res" );
      ( "-width",
        Arg.Int (fun w -> width := w),
        "Specify the line length for the printer (formatter)" );
      ( "-interface",
        Arg.Unit (fun () -> interface := true),
        "Parse as interface" );
      ( "-jsx-version",
        Arg.Int (fun i -> jsx_version := i),
        "Apply the built-in JSX transform before printing: 4. Default: none" );
      ( "-jsx-module",
        Arg.String (fun txt -> jsx_module := txt),
        "Specify the jsx module. Default: react" );
      ( "-jsx-elements",
        Arg.String (fun txt -> jsx_elements := Some txt),
        "Specify the module of the jsx host elements. Default: ReactDOM for \
         react, the Elements submodule of the jsx module otherwise" );
      ( "-test-ast-conversion",
        Arg.Unit (fun () -> test_ast_conversion := true),
        "Test the ast conversion" );
    ]

  let parse () = Arg.parse spec (fun f -> file := f) usage
end

module Cli_arg_processor = struct
  let process_file ~is_interface ~width ~recover ~target ~jsx_version
      ~jsx_module ~jsx_elements ~test_ast_conversion filename =
    let process_interface =
      is_interface || String.ends_with ~suffix:Literals.suffix_resi filename
    in
    let source = lazy (File_io.load_file filename) in
    let load_source () = Lazy.force source in
    (* The engine for the newline of the parsed source *)
    let print_engine =
      match target with
      | "ml" -> Fun.const Res_driver_ml_printer.print_engine
      | "ast" -> Fun.const Res_ast_debugger.print_engine
      | "comments" -> Fun.const Res_ast_debugger.comments_print_engine
      | "tokens" -> Fun.const Res_token_debugger.token_print_engine
      | "res" ->
        (* Keep the line endings of a CRLF file, like bsc -format *)
        fun newline -> res_print_engine ~newline
      | "doc" -> Fun.const Res_ast_debugger.doc_print_engine
      | target ->
        print_endline
          ("-print needs to be either ml, ast, comments, tokens, doc or res. \
            You provided " ^ target);
        exit 1
    in

    (* Color the Format tags (e.g. @{<error>...@}) of printed diagnostics *)
    Misc.Color.setup None;

    (* Special case for tokens - bypass parsing entirely *)
    if target = "tokens" then
      (print_engine "\n").print_implementation ~width ~filename ~comments:[] []
    else if process_interface then (
      let parse_result =
        Res_driver.parse_interface_from_source ~display_filename:filename
          ~source:(load_source ())
      in
      Syntax_driver.report_warnings parse_result.warnings;
      if parse_result.invalid then (
        Syntax_driver.print_report parse_result.diagnostics parse_result.source;
        if recover then
          (print_engine parse_result.newline).print_interface ~width ~filename
            ~comments:parse_result.comments parse_result.parsetree
        else exit 1)
      else
        let parsetree =
          if not test_ast_conversion then parse_result.parsetree
          else
            let tree0 =
              Ast_mapper_to0.default_mapper.signature
                Ast_mapper_to0.default_mapper parse_result.parsetree
            in
            Ast_mapper_from0.default_mapper.signature
              Ast_mapper_from0.default_mapper tree0
        in
        let parsetree =
          Jsx_ppx.rewrite_signature ~jsx_version ~jsx_module ~jsx_elements
            parsetree
        in
        (print_engine parse_result.newline).print_interface ~width ~filename
          ~comments:parse_result.comments parsetree)
    else
      let parse_result =
        Res_driver.parse_implementation_from_source ~display_filename:filename
          ~source:(load_source ())
      in
      Syntax_driver.report_warnings parse_result.warnings;
      if parse_result.invalid then (
        Syntax_driver.print_report parse_result.diagnostics parse_result.source;
        if recover then
          (print_engine parse_result.newline).print_implementation ~width
            ~filename ~comments:parse_result.comments parse_result.parsetree
        else exit 1)
      else
        let parsetree =
          if not test_ast_conversion then parse_result.parsetree
          else
            let tree0 =
              Ast_mapper_to0.default_mapper.structure
                Ast_mapper_to0.default_mapper parse_result.parsetree
            in
            Ast_mapper_from0.default_mapper.structure
              Ast_mapper_from0.default_mapper tree0
        in
        let parsetree =
          Jsx_ppx.rewrite_implementation ~jsx_version ~jsx_module ~jsx_elements
            parsetree
        in
        (print_engine parse_result.newline).print_implementation ~width
          ~filename ~comments:parse_result.comments parsetree
  [@@throws exit]
end

let () =
  if not !Sys.interactive then (
    Res_clflags.parse ();
    Cli_arg_processor.process_file ~is_interface:!Res_clflags.interface
      ~width:!Res_clflags.width ~recover:!Res_clflags.recover
      ~target:!Res_clflags.print ~jsx_version:!Res_clflags.jsx_version
      ~jsx_module:!Res_clflags.jsx_module
      ~jsx_elements:!Res_clflags.jsx_elements !Res_clflags.file
      ~test_ast_conversion:!Res_clflags.test_ast_conversion)
[@@throws exit]
