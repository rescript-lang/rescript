(* Copyright (C) 2020 Hongbo Zhang, Authors of ReScript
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

type exp =
  | Js_function of {arity: int; arrow: bool}
  | Js_literal of {comment: string option; reads_undefined: bool}
      (** [reads_undefined]: whether the literal contains [undefined], which is
          a variable that other code can shadow:
          [%%raw("const undefined = 42")] *)
  (* A special handling of
     [%raw "/*lint*/ 0"]
  *)
  (* Flow ast module
     {[
       and value =
           | String of string
         | Boolean of bool
         | Null
         | Number of float
         | BigInt of float
         | RegExp of RegExp.t
     ]}
  *)
  | Js_exp_unknown

type raw_kind = Raw_re | Raw_exp | Raw_program

(* [declared] lists the names a raw program declares at its toplevel (see
   {!Classify_function.classify_stmt}). *)
type stmt = Js_stmt_comment | Js_stmt_unknown of {declared: string list}

type code_info = Exp of exp | Stmt of stmt

type t = {
  code: string;
  code_info: code_info;
  ends_in_line_comment: bool;
      (** Whether a line comment runs to the end of [code], so that what is
          printed after it on the same line is commented out. Only the code
          of an expression has more printed after it on its line. *)
}

(* Whether the code may read variables by name. It can read any variable in
   scope where it is written, such as [x] in [x => %raw("x + 1")], and the
   compiler doesn't look for the names in it. Only a literal and a comment read
   none. *)
let may_read_variables {code_info} =
  match code_info with
  | Exp (Js_literal {reads_undefined}) -> reads_undefined
  | Stmt Js_stmt_comment -> false
  | Exp (Js_function _ | Js_exp_unknown) | Stmt (Js_stmt_unknown _) -> true
