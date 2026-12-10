(* Copyright (C) 2020 - Hongbo Zhang, Authors of ReScript 
 *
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

(* Flow counts a column in code points of [source], the code it parsed. The
   code is written in the file from [offset] bytes after [loc], and
   [written_offset] turns an offset in [source] into one in [written]. *)
let offset_pos ~source ~written ~written_offset (loc : Lexing.position) offset
    ({line; column} : Loc.position) : Lexing.position =
  let length = String.length source in
  (* Flow ends a line at LF, CR, CRLF, U+2028 and U+2029. *)
  let rec line_start i line =
    if line <= 1 || i >= length then i
    else
      match source.[i] with
      | '\r' when i + 1 < length && source.[i + 1] = '\n' ->
        line_start (i + 2) (line - 1)
      | '\n' | '\r' -> line_start (i + 1) (line - 1)
      | '\xE2'
        when i + 2 < length
             && source.[i + 1] = '\x80'
             && (source.[i + 2] = '\xA8' || source.[i + 2] = '\xA9') ->
        line_start (i + 3) (line - 1)
      | _ -> line_start (i + 1) line
  in
  let rec skip_code_points i n =
    if n <= 0 || i >= length then i
    else
      let rec next i =
        if i < length && Char.code source.[i] land 0xC0 = 0x80 then next (i + 1)
        else i
      in
      skip_code_points (next (i + 1)) (n - 1)
  in
  let target =
    min (String.length written)
      (written_offset (skip_code_points (line_start 0 line) column))
  in
  (* The file's lines end where the scanner ends them. *)
  let rec count i lines bol =
    if i >= target then (lines, bol)
    else if
      written.[i] = '\n'
      || written.[i] = '\r'
         && (i + 1 >= String.length written || written.[i + 1] <> '\n')
    then count (i + 1) (lines + 1) (i + 1)
    else count (i + 1) lines bol
  in
  let lines, bol = count 0 0 0 in
  let start = loc.pos_cnum + offset in
  if lines = 0 then {loc with pos_cnum = start + target}
  else
    {
      loc with
      pos_lnum = loc.pos_lnum + lines;
      pos_bol = start + bol;
      pos_cnum = start + target;
    }

(* [loc] is the payload's location, and the code starts [offset] bytes after
   it. *)
let check_flow_errors ~(loc : Location.t) ~offset ~source ?(written = source)
    ?(written_offset = Fun.id) (errors : (Loc.t * Parse_error.t) list) : unit =
  match errors with
  | [] -> ()
  | ({start; _end}, first_error) :: _ ->
    let pos =
      offset_pos ~source ~written ~written_offset loc.loc_start offset
    in
    Loc_report.prerr_warning
      {loc with loc_start = pos start; loc_end = pos _end}
      (Bs_ffi_warning (Parse_error.PP.error first_error))
