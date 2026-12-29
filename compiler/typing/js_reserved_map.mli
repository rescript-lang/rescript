(* Copyright (C) 2019-Present Authors of ReScript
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

val is_js_keyword : string -> bool

val is_js_value_keyword : string -> bool
(** Whether a word of {!is_js_keyword} is itself an expression, such as [this]
    or [null], so that JavaScript reads it where a global is expected *)

val is_js_keyword_operator : string -> bool
(** Whether a word of {!is_js_keyword} can be followed by an argument in
    parentheses, like a function that is called: [typeof(x)], [import("x")] *)

val is_js_identifier : string -> bool
(** A JavaScript identifier of ASCII characters, such as [THREE] or [$x1], which
    may be named like a keyword *)

val is_js_global : string -> bool
