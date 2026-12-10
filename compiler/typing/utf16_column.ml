let sources : (string, string option) Hashtbl.t Request_local.key =
  Request_local.new_key (fun () -> Hashtbl.create 1)

let set_source ~file text =
  Hashtbl.replace (Request_local.get sources) file (Some text)

let forget_sources () = Hashtbl.reset (Request_local.get sources)

let source file =
  let sources = Request_local.get sources in
  match Hashtbl.find_opt sources file with
  | Some text -> text
  | None ->
    let text = try Some (File_io.load_file file) with Sys_error _ -> None in
    Hashtbl.add sources file text;
    text

let of_position (pos : Lexing.position) =
  let column = pos.pos_cnum - pos.pos_bol in
  if column <= 0 || pos.pos_bol < 0 then column
  else
    match source pos.pos_fname with
    | Some text when pos.pos_cnum <= String.length text ->
      String_literal.utf16_length_between text pos.pos_bol pos.pos_cnum
    | _ -> column

let length (start : Lexing.position) (stop : Lexing.position) =
  let bytes = stop.pos_cnum - start.pos_cnum in
  if bytes <= 0 || start.pos_cnum < 0 then bytes
  else
    match source start.pos_fname with
    | Some text when stop.pos_cnum <= String.length text ->
      String_literal.utf16_length_between text start.pos_cnum stop.pos_cnum
    | _ -> bytes

let pos_info (pos : Lexing.position) =
  (pos.pos_fname, pos.pos_lnum, of_position pos)
