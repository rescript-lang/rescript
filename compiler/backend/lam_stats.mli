(* Copyright (C) 2015 - 2016 Bloomberg Finance L.P.
 * Copyright (C) 2017 - Hongbo Zhang, Authors of ReScript 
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

(** Types defined for lambda analysis *)

(** Keep track of which identifiers are aliased
*)

type ident_tbl = Lam_id_kind.t Hash_ident.t

type t = {
  export_idents: Set_ident.t;
  exports: Ident.t list;
  ident_tbl: ident_tbl;
      (** we don't need count arities for all identifiers, for identifiers
      for sure it's not a function, there is no need to count them
  *)
  awaited_units: Set_ident.t;
      (** Locals bound to an awaited compilation unit,
          [let d = await import(Unit)]: reads of nested [make] values through
          them use the flat exports too. *)
  assignable: Set_ident.t;
      (** The variables some [Lassign] assigns. [Lam_compile] never delays
          reading one of them past other code, and neither do
          [Js_pass_tailcall_inline] and [Js_pass_flatten_and_mark_dead]. *)
  raw_declared: Set_string.t;
      (** The names that the [%%raw] programs of the module declare *)
}

val print : Format.formatter -> t -> unit

val make : export_idents:Ident.t list -> export_ident_sets:Set_ident.t -> t
