(* A file's text, and where its lines start. *)
type source = {text: string; line_starts: int array Lazy.t}

(* Where each line of [text] starts, as the scanner counts lines: a line ends
   at LF, or at a CR not followed by LF, and the first one starts after a byte
   order mark. *)
let line_starts text =
  let length = String.length text in
  let starts = ref [] in
  String.iteri
    (fun i c ->
      if c = '\n' || (c = '\r' && (i + 1 >= length || text.[i + 1] <> '\n'))
      then starts := (i + 1) :: !starts)
    text;
  let first = if String.starts_with ~prefix:"\xEF\xBB\xBF" text then 3 else 0 in
  Array.of_list (first :: List.rev !starts)

let make_source text = {text; line_starts = lazy (line_starts text)}

let sources : (string, source option) Hashtbl.t Request_local.key =
  Request_local.new_key (fun () -> Hashtbl.create 1)

let set_source ~file text =
  Hashtbl.replace (Request_local.get sources) file (Some (make_source text))

let forget_sources () = Hashtbl.reset (Request_local.get sources)

let source file =
  let sources = Request_local.get sources in
  match Hashtbl.find_opt sources file with
  | Some source -> source
  | None ->
    let source =
      try Some (make_source (File_io.load_file file)) with Sys_error _ -> None
    in
    Hashtbl.add sources file source;
    source

(* The UTF-16 length of the [column] bytes of line [line] (counted from 1),
   if they are still on that line. The line is found by its number, not by
   [pos_bol]: a position from a [.cmt] file can be older than the file, and
   then the lines it didn't touch still match. *)
let units_on_line {text; line_starts} line column =
  let starts = Lazy.force line_starts in
  if line < 1 || line > Array.length starts then None
  else
    let bol = starts.(line - 1) in
    let stop = bol + column in
    let rec on_line i =
      i >= stop || (text.[i] <> '\n' && text.[i] <> '\r' && on_line (i + 1))
    in
    if stop <= String.length text && on_line bol then
      Some (String_literal.utf16_length_between text bol stop)
    else None

let of_position (pos : Lexing.position) =
  let column = pos.pos_cnum - pos.pos_bol in
  if column <= 0 || pos.pos_bol < 0 then column
  else
    match
      Option.bind (source pos.pos_fname) (fun source ->
          units_on_line source pos.pos_lnum column)
    with
    | Some units -> units
    | None -> column

let length (start : Lexing.position) (stop : Lexing.position) =
  let bytes = stop.pos_cnum - start.pos_cnum in
  if bytes <= 0 || start.pos_cnum < 0 then bytes
  else if start.pos_lnum = stop.pos_lnum then
    of_position stop - of_position start
  else
    match source start.pos_fname with
    | Some {text} when stop.pos_cnum <= String.length text ->
      String_literal.utf16_length_between text start.pos_cnum stop.pos_cnum
    | _ -> bytes

let pos_info (pos : Lexing.position) =
  (pos.pos_fname, pos.pos_lnum, of_position pos)
