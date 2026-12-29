(* Copyright (C) 2015-2016 Bloomberg Finance L.P.
 * Copyright (C) 2016 - Hongbo Zhang, Authors of ReScript 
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

(** Type for collecting call site information, used in JS IR *)

(* What a call calls. The printer reads it to decide whether a single unit
   argument may be left out, see [omits_unit_arg], and whether a function
   that only returns the call may be printed as the callee itself. *)
type call_info =
  | Call_ml
  (* A ReScript function whose arity is known and which the call saturates.
     A wrapper that only returns such a call may be eta reduced:
     [function(x,y){ return u(x,y) }] prints as [u]. *)
  | Call_ml_unknown_arity
  (* A ReScript function whose arity is not known, or which the call does
     not saturate, such as a function parameter [g] in [g(())] or a [%raw]
     function value. An external whose type does not spell out its
     parameters, as in [@val external cb: cb = "cb"] with
     [type cb = unit => unit], is called as such a value too. It is never
     eta reduced, since the wrapper may adapt the arity. *)
  | Call_builtin_runtime
  (* A function of the ReScript runtime, such as [Primitive_option.some].
     The compiler calls it with all its arguments, so a wrapper that only
     returns such a call may be eta reduced, as for [Call_ml]. *)
  | Call_js
(* A JavaScript function: the function, method or module of an external
   whose type spells out its parameters, [import(...)] and its [then],
   [Array.isArray] or the function a JSX element calls. A
   JavaScript function sees how many arguments it gets, so it gets every
   argument it is given. It is never eta reduced, since the wrapper drops the
   extra arguments a JavaScript caller passes. *)

type t = {call_info: call_info}

val builtin_runtime_call : t

val ml_full_call : t

val ml_unknown_arity_call : t

val js_call : t

val omits_unit_arg : call_info -> bool
(** Whether the printer leaves out the argument of a call whose only argument
    is the unit value. A ReScript function ignores that argument, so [f(())]
    prints as [f()]. A JavaScript function sees it: [dst->Array.push(())] must
    print [dst.push(undefined)] to push an element, and [Console.log(())] must
    print [console.log(undefined)] to log [undefined]. *)
