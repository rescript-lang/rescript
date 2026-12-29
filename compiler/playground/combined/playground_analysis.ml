(* Browser completion reuses public CMI signatures and an in-memory typed
   tree for the source buffer. *)
module Js = Js_of_ocaml.Js
module A = Analysis
module S = A.Shared_types

let static = "/static"
let filename = "/playground/Playground.res"
let module_name = "Playground"

(* The browser's compiler already loads public CMI signatures. They are
   sufficient for dependency completions; only the edited source needs a
   typed implementation tree. Cache decoded public signatures for one request. *)
let dependency_files () =
  Sys.readdir static
  |> Array.fold_left
       (fun files file ->
         if Filename.check_suffix file ".cmi" then
           S.File_set.add (Filename.remove_extension file) files
         else files)
       S.File_set.empty

let dependency_file files =
  let cache = Hashtbl.create 30 in
  fun module_name ->
    if not (S.File_set.mem module_name files) then None
    else
      match Hashtbl.find_opt cache module_name with
      | Some file -> file
      | None ->
        let file =
          A.Process_cmt.file_for_cmi
            ~cmi:(Filename.concat static (module_name ^ ".cmi"))
            ~module_name
        in
        Hashtbl.replace cache module_name file;
        file

let package ~open_modules ~dependency_files =
  let opens =
    List.map (String.split_on_char '.') open_modules
    @ [["Stdlib"]; ["Pervasives"; "JsxModules"]]
    |> List.map (fun path -> path @ ["place holder"])
  in
  S.
    {
      generic_jsx_module = None;
      jsx_elements_module = None;
      suffix = ".mjs";
      root_path = "/playground";
      project_files = File_set.singleton module_name;
      dependencies_files = dependency_files;
      paths_for_module = Hashtbl.create 0;
      opens;
      namespace = None;
      autocomplete = Misc.String_map.empty;
    }

let type_source ~open_modules ~experimental_features ~jsx_preserve_mode source =
  Env.reset_cache_toplevel ();
  Warnings.reset_fatal ();
  Experimental_features.reset ();
  Utf16_column.forget_sources ();
  Utf16_column.set_source ~file:filename source;
  Utf16_column.set_source ~file:Res_driver.source_filename source;
  Cmt_format.clear ();
  Delayed_checks.reset_delayed_checks ();
  (Clflags.current ()).open_modules := open_modules;
  (Clflags.current ()).jsx_preserve := jsx_preserve_mode;
  (Js_config.current ()).jsx_version := Some Js_config.Jsx_v4;
  (Js_config.current ()).jsx_module := React;
  (Js_config.current ()).jsx_elements := None;
  Error_message_utils.set_configured_jsx_module "react";
  List.iter Experimental_features.enable_from_string experimental_features;
  Loc_report.set_input_name filename;
  let parser = Res_parser.make source filename in
  let ast = Res_core.parse_implementation parser in
  (* The parser's recovered tree and the typechecker's saved partial tree
     let the same completion engine handle incomplete editor input. *)
  let annots =
    try
      let ast = Ppx_entry.rewrite_implementation ast in
      let env = Res_compmisc.initial_env () in
      let structure, _, _ = Typemod.type_structure env ast in
      Cmt_format.Implementation structure
    with exn -> (
      match Loc_report.error_of_exn exn with
      | Some _ ->
        Bs_cmi_load.discard_cached_cmis ();
        Cmt_format.Partial_implementation
          (Array.of_list (Cmt_format.get_saved_types ()))
      | None -> raise exn)
  in
  let infos : Cmt_format.cmt_infos =
    {
      cmt_modname = module_name;
      cmt_annots = annots;
      cmt_value_dependencies = [];
      cmt_source_digest = None;
      cmt_extra_info = {deprecated_used = []};
    }
  in
  Cmt_format.clear ();
  infos

(* Use the existing lexer to identify a plain identifier edit. The analysis
   engine determines candidates; this only defines the editor replacement.
   In the middle of a token, mask its unread suffix to keep locations stable. *)
let identifier_range ~source ~offset =
  let scanner = Res_scanner.make ~filename source in
  let rec scan () =
    let start_pos, end_pos, token = Res_scanner.scan scanner in
    let start = start_pos.pos_cnum and stop = end_pos.pos_cnum in
    match token with
    | Res_token.Eof -> Some (offset, offset)
    | (Lident _ | Uident _) when start <= offset && offset <= stop ->
      Some (start, stop)
    | (String _ | Comment _) when start < offset && offset < stop -> None
    | _ when start >= offset || stop > offset -> Some (offset, offset)
    | _ -> scan ()
  in
  scan ()

let position_json (line, character) =
  `Assoc [("line", `Int line); ("character", `Int character)]

let complete ~open_modules ~experimental_features ~jsx_preserve_mode ~source
    ~line ~character =
  match A.Pos.line_text source line with
  | None -> `Null
  | Some text
    when character < 0
         || character
            > String_literal.utf16_length_between text 0 (String.length text) ->
    `Null
  | Some _ -> (
    let pos = A.Pos.of_editor ~text:source (line, character) in
    match A.Pos.position_to_offset source pos with
    | None -> `Null
    | Some offset -> (
      match identifier_range ~source ~offset with
      | None -> `Null
      | Some (start, stop) ->
        let line_start = offset - snd pos in
        let edit_range =
          `Assoc
            [
              ( "start",
                position_json
                  (A.Pos.to_editor ~text:source (line, start - line_start)) );
              ( "end",
                position_json
                  (A.Pos.to_editor ~text:source (line, stop - line_start)) );
            ]
        in
        let source =
          if stop = offset then source
          else
            String.sub source 0 offset
            ^ String.make (stop - offset) ' '
            ^ String.sub source stop (String.length source - stop)
        in
        let dependency_files = dependency_files () in
        let state =
          S.create_state ~dependency_file:(dependency_file dependency_files) ()
        in
        let package = package ~open_modules ~dependency_files in
        let infos =
          type_source ~open_modules ~experimental_features ~jsx_preserve_mode
            source
        in
        let uri = A.Uri.from_path filename in
        let file = A.Process_cmt.file_for_cmt_infos ~module_name ~uri infos in
        let extra = A.Process_extra.get_extra ~file ~infos in
        let full = S.{file; extra; package} in
        let items =
          match
            A.Completions.get_completions ~debug:false ~source ~kind_file:Res
              ~pos ~for_hover:false ~full:(Some full) ~state
          with
          | None -> []
          | Some (completions, full, _) ->
            completions
            |> List.map (A.Completion_back_end.completion_to_item ~state ~full)
            |> List.map Lsp.Types.CompletionItem.yojson_of_t
        in
        `Assoc [("range", edit_range); ("items", `List items)]))

(* The combined worker also compiles. Use the same request-local isolation as
   a native compiler request so an incomplete buffer cannot leave mutable
   typing/diagnostic/JSX settings behind for the next compile. *)
let with_fresh_state f =
  Predef.with_fresh (fun () ->
      Env.with_fresh_initial (fun () ->
          Ident.with_fresh (fun () ->
              Request_local.with_fresh (fun () ->
                  Compiler_request_state.with_fresh ~cwd:"/" (fun () ->
                      Config.set_load_path [static];
                      Clflags.reset ();
                      (Clflags.current ()).binary_annotations := false;
                      Fun.protect
                        (fun () -> Warnings.without_warnings f)
                        ~finally:Btype.cleanup_abbrev)))))

let parse_json value =
  Js.Unsafe.(
    meth_call (get global "JSON") "parse"
      [|inject (Js.string (Yojson.Safe.to_string value))|])

let export ~compiler_api_version =
  Js.export "rescript_analysis"
    Js.Unsafe.(
      obj
        [|
          ("api_version", inject (Js.string "1"));
          ("compiler_api_version", inject (Js.string compiler_api_version));
          ("version", inject (Js.string Rescript_version.version));
          ( "complete",
            inject
              (Js.wrap_callback
                 (fun
                   source
                   line
                   character
                   open_modules
                   experimental_features
                   jsx_preserve_mode
                 ->
                   let strings values =
                     Js.to_array values |> Array.to_list
                     |> List.map Js.to_string
                   in
                   with_fresh_state (fun () ->
                       complete ~source:(Js.to_string source) ~line ~character
                         ~open_modules:(strings open_modules)
                         ~experimental_features:(strings experimental_features)
                         ~jsx_preserve_mode:(Js.to_bool jsx_preserve_mode)
                       |> parse_json))) );
        |])
