type t = int * int

let of_lexing {Lexing.pos_lnum; pos_cnum; pos_bol} =
  (pos_lnum - 1, pos_cnum - pos_bol)

let to_string (loc, col) = Printf.sprintf "%d:%d" loc col

(* The scanner skips a byte order mark, and an editor doesn't count it, so the
   first line starts after it. *)
let first_line_start text =
  if String.starts_with ~prefix:"\xEF\xBB\xBF" text then 3 else 0

let offset_of_line text line =
  let ln = String.length text in
  let rec loop i lno =
    if i >= ln then None
    else
      match text.[i] with
      | '\n' -> if lno = line - 1 then Some (i + 1) else loop (i + 1) (lno + 1)
      | _ -> loop (i + 1) lno
  in
  match line with
  | 0 -> Some (first_line_start text)
  | _ -> loop 0 0

let position_to_offset text (line, character) =
  match offset_of_line text line with
  | None -> None
  | Some bol ->
    let offset = bol + character in
    if offset >= 0 && offset <= String.length text then Some offset else None

(* The text of a line, without its line break. *)
let line_text text line =
  match offset_of_line text line with
  | Some bol when bol <= String.length text ->
    let eol =
      match String.index_from_opt text bol '\n' with
      | Some eol -> eol
      | None -> String.length text
    in
    Some (String.sub text bol (eol - bol))
  | _ -> None

(* An editor counts a line's characters in UTF-16 code units, a position in
   bytes. [of_editor] converts an editor's position in [text]. *)
let of_editor ~text ((line, character) as pos) =
  match line_text text line with
  | Some line_text ->
    let length = String.length line_text in
    let units = String_literal.utf16_length_between line_text 0 length in
    (* A column after the end of the line stays as far after it. *)
    if character > units then (line, length + character - units)
    else (line, String_literal.utf8_offset_of_utf16_index line_text character)
  | None -> pos

(* [to_editor_in text pos] converts [pos], in [text], back to the editor's
   columns. Applied to [text] alone, it finds the lines once for many
   positions. *)
let to_editor_in text =
  let line_starts =
    let starts = ref [first_line_start text] in
    String.iteri (fun i c -> if c = '\n' then starts := (i + 1) :: !starts) text;
    Array.of_list (List.rev !starts)
  in
  fun ((line, character) as pos) ->
    if line < 0 || line >= Array.length line_starts then pos
    else
      let bol = line_starts.(line) in
      (line, String_literal.utf16_length_between text bol (bol + character))

let to_editor ~text pos = to_editor_in text pos

let pos_before_cursor pos = (fst pos, max 0 (snd pos - 1))

let pos_of_dot text ~(pos : int * int) ~offset =
  let rec loop i =
    if i < 0 then None
    else
      match text.[i] with
      | '.' -> Some (i + 1)
      | '\n' -> None
      | _ -> loop (i - 1)
  in
  match loop (offset - 1) with
  | None -> None
  | Some offset_before_dot ->
    let line, col = pos in
    let new_col = max 0 (col - (offset - offset_before_dot)) in
    Some (line, new_col)
