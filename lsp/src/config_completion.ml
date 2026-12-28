(* Only project-dependent values belong here. The JSON editor continues to
   own schema keys, syntax, validation and formatting. No document is opened
   in the ReScript analysis store for this request. *)
open Lsp
open Lsp.Types

module Config = Build_system.Config
module Project_context = Build_system.Project_context

let ( / ) = Filename.concat
module Y = Yojson.Safe
module Strict_json = Build_system.Strict_json

type segment = Field of string | Index
type target = Dependency | Source_dir

let target_of_path = function
  | [Field ("dependencies" | "dev-dependencies" | "bs-dependencies" | "bs-dev-dependencies"); Index]
  | [Field ("dependencies" | "dev-dependencies" | "bs-dependencies" | "bs-dev-dependencies"); Index; Field "name"] -> Some Dependency
  | [Field "sources"] | [Field "sources"; Index]
  | [Field "sources"; Field "dir"] | [Field "sources"; Index; Field "dir"] -> Some Source_dir
  | _ -> None

(* Yojson's scanner counts bytes in lex_curr_pos even when the optional
   Lexing.position tracking is disabled. *)
let byte_offset lexbuf = lexbuf.Lexing.lex_abs_pos + lexbuf.Lexing.lex_curr_pos

let context source offset =
  let length = String.length source in
  let exception Found of (target * string * int * int) in
  let exception Stop in
  let string_end start =
    let lexbuf = Lexing.from_string (String.sub source start (length - start)) in
    match Y.read_string (Y.init_lexer ()) lexbuf with
    | _ ->
      let stop = start + byte_offset lexbuf in
      (* A following property's quote may be the first quote on the next
         line after an unfinished value. Never consume a different line. *)
      let raw = String.sub source start (stop - start) in
      if String.contains raw '\n' || String.contains raw '\r' then offset
      else
        let rec next i =
          if i >= length then None
          else match source.[i] with
          | ' ' | '\t' | '\r' | '\n' -> next (i + 1)
          | c -> Some c
        in
        (* An apparent quote followed immediately by letters can be a
           subsequent property's opening quote. In this ambiguous case do
           not offer a replacement that would erase unrelated text. *)
        (match next stop with
        | None | Some (',' | ']' | '}' | '"' | '{' | '[') -> stop
        | Some _ -> raise Stop)
    | exception Yojson.Json_error _ -> offset
  in
  let rec value path lexer lexbuf =
    Y.read_space lexer lexbuf;
    let start = byte_offset lexbuf in
    if start >= offset then raise Stop;
    match source.[start] with
    | '{' ->
      Y.read_fields (fun () name lexer lexbuf -> value (path @ [Field name]) lexer lexbuf) () lexer lexbuf
    | '[' ->
      Y.read_sequence (fun () lexer lexbuf -> value (path @ [Index]) lexer lexbuf) () lexer lexbuf
    | '"' ->
      let prefix = Y.read_string lexer lexbuf in
      (* The only token ending after the cursor is the string completed by
         the synthetic closing quote. All preceding values were real. *)
      if byte_offset lexbuf = offset + 1 then (
        let raw_prefix = String.sub source start (offset - start) ^ "\"" in
        match target_of_path path, Strict_json.check raw_prefix with
        | Some target, Ok () -> raise (Found (target, prefix, start, string_end start))
        | _ -> raise Stop)
    | _ -> Y.skip_json lexer lexbuf
  in
  if offset <= 0 || offset > length then None
  else
    let prefix = String.sub source 0 offset ^ "\"" in
    match value [] (Y.init_lexer ()) (Lexing.from_string prefix) with
    | () -> None
    | exception Found result -> Some result
    | exception (Stop | Yojson.Json_error _) -> None

let read_json path =
  match Fs.load path with
  | None -> `Null
  | Some text -> (match Yojson.Safe.from_string text with json -> json | exception Yojson.Json_error _ -> `Null)

let declared_packages root =
  match read_json (root / "package.json") with
  | `Assoc fields ->
    ["dependencies"; "devDependencies"; "optionalDependencies"; "peerDependencies"]
    |> List.concat_map (fun key ->
      match List.assoc_opt key fields with
      | Some (`Assoc dependencies) -> List.map fst dependencies
      | _ -> [])
  | _ -> []

let dependencies ~root ~prefix =
  (* Resolve from the package owning the edited configuration, using the same
     workspace rules as builds, not a scan of every node_modules directory. *)
  match Config.load_root root with
  | config -> (
    match Project_context.dependency_context config with
    | context ->
      declared_packages root
      |> List.filter (String.starts_with ~prefix)
      |> List.filter (fun name ->
        match Project_context.dependency_path_in context root name with
        | Some path when Config.exists_in_root path -> (
          match Config.load_root path with
          | dependency -> dependency.name = name && name <> config.name
          | exception Config.Error _ -> false)
        | _ -> false)
    | exception (Config.Error _ | Project_context.Error _) -> [])
  | exception Config.Error _ -> []

let source_dirs ~root ~prefix =
  (* Only inspect the directory currently being typed. In particular we do
     not recursively scan the project's build artifacts or dependencies. *)
  let parent = Filename.dirname prefix in
  let leaf = Filename.basename prefix in
  let parent, leaf =
    if prefix = "" then (".", "")
    else if String.ends_with ~suffix:"/" prefix then (prefix, "")
    else (parent, leaf)
  in
  let allowed name =
    name <> "node_modules" && not (String.starts_with ~prefix:"." name)
  in
  let components = String.split_on_char '/' parent in
  if not (Filename.is_relative parent) || List.mem ".." components
     || List.mem "node_modules" components || String.contains parent '\\' then []
  else
    match Sys.readdir (root / parent) with
    | names ->
      names |> Array.to_list
      |> List.filter (fun name -> allowed name && String.starts_with ~prefix:leaf name)
      |> List.filter (fun name -> try Sys.is_directory (root / parent / name) with Sys_error _ -> false)
      |> List.map (fun name -> if parent = "." then name else parent / name)
      |> List.map (String.map (fun c -> if c = '\\' then '/' else c))
    | exception Sys_error _ -> []

let complete ~doc ~position =
  let uri = Text_document.documentUri doc in
  let path = Uri.to_path uri in
  if Filename.basename path <> "rescript.json" then []
  else
    let source = Text_document.text doc in
    let offset = Text_document.absolute_position doc position in
    match context source offset with
    | None -> []
    | Some (target, prefix, start_offset, end_offset) ->
      let root = Filename.dirname path in
      let values = match target with Dependency -> dependencies ~root ~prefix | Source_dir -> source_dirs ~root ~prefix in
      let range = Text_document.range_of_utf8_offsets doc ~start_offset ~end_offset in
      values |> List.sort_uniq String.compare
      |> List.map (fun label ->
        let newText = Yojson.Safe.to_string (`String label) in
        CompletionItem.create ~label ~filterText:newText ~textEdit:(`TextEdit (TextEdit.create ~range ~newText)) ())
