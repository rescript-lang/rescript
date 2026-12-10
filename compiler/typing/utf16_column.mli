(** Columns as editors and JavaScript count them.

    A source position counts bytes: [pos_cnum] is the byte offset of the
    position in its file and [pos_bol] that of its line. Editors, source maps
    and JavaScript count a column in UTF-16 code units instead. Code that
    shows a column outside the compiler converts it here, and code that reads
    one from outside converts it back with
    [String_literal.utf8_offset_of_utf16_index]. *)

val of_position : Lexing.position -> int
(** Return the column of a position in UTF-16 code units. The text of the
    position's file is read once per request, unless {!set_source} gave it.
    The line is found by its number, so a position from a [.cmt] file older
    than its source still converts on the lines that didn't change. When the
    file can't be read, or the position no longer fits its line, the byte
    column is returned. *)

val line_starts : string -> int array
(** Where each line of a text starts, as the scanner counts lines: a line ends
    at LF, or at a CR not followed by LF, and the first line starts after a
    byte order mark. *)

val length : Lexing.position -> Lexing.position -> int
(** Return the number of UTF-16 code units from one position to a later one
    in the same file, read like {!of_position}. *)

val pos_info : Lexing.position -> string * int * int
(** Return the file, the line and the {!of_position} column of a position. *)

val set_source : file:string -> string -> unit
(** Use this text for the file's positions, such as the contents of an editor
    buffer or of a file that only exists in memory. *)

val forget_sources : unit -> unit
(** Forget the texts read so far, for a process that serves many requests
    without a fresh request state while files change. *)
