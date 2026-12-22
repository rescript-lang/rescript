(**************************************************************************)
(*                                                                        *)
(*                                 OCaml                                  *)
(*                                                                        *)
(*             Xavier Leroy, projet Cristal, INRIA Rocquencourt           *)
(*                                                                        *)
(*   Copyright 1996 Institut National de Recherche en Informatique et     *)
(*     en Automatique.                                                    *)
(*                                                                        *)
(*   All rights reserved.  This file is distributed under the terms of    *)
(*   the GNU Lesser General Public License version 2.1, with the          *)
(*   special exception on linking described in the file LICENSE.          *)
(*                                                                        *)
(**************************************************************************)

(* Description of primitive functions *)

type prim_kind =
  | Kind_intrinsic
  | Kind_external of External_ffi_types.t
  | Kind_inline_const of External_ffi_types.inline_const

type description = {
  prim_name: string;
      (* Name of the intrinsic or the external's JS name; "" for inline
         constants and object creation *)
  prim_arity: int; (* Number of arguments *)
  prim_kind: prim_kind;
  prim_from_constructor: bool;
      (* Is it from a type constructor instead of a concrete function type? *)
}

let with_arity d ~arity ~from_constructor =
  {d with prim_arity = arity; prim_from_constructor = from_constructor}

(* Can an implementation's primitive satisfy an interface's during signature
   inclusion? The specs must be equal, up to the widening rule in
   [External_ffi_types.inclusion_compatible]. *)
let coercible (impl : description) (intf : description) =
  impl.prim_name = intf.prim_name
  && impl.prim_arity = intf.prim_arity
  && impl.prim_kind = intf.prim_kind
  ||
  match (impl.prim_kind, intf.prim_kind) with
  | Kind_external impl_ffi, Kind_external intf_ffi ->
    External_ffi_types.inclusion_compatible impl_ffi intf_ffi
  | _ -> false

type resolved_external = {
  resolved_type: Parsetree.core_type;
  resolved_attributes: Parsetree.attributes;
  resolved_name: string;
  resolved_kind: prim_kind;
}

let make ~name ~kind ~arity ~from_constructor =
  {
    prim_name = name;
    prim_arity = arity;
    prim_kind = kind;
    prim_from_constructor = from_constructor;
  }

let no_cross_module_inline (d : description) =
  match d.prim_kind with
  | Kind_external (Ffi_bs (_, _, decl)) ->
    External_ffi_types.is_relative decl ~prim_name:d.prim_name
  | Kind_external (Ffi_obj_create _) | Kind_intrinsic | Kind_inline_const _ ->
    false

let relative_external_attr : Parsetree.attribute =
  (Location.mknoloc "res.relativeExternal", PStr [])

let has_relative_external_attr attrs =
  List.exists
    (function
      | ({txt = "res.relativeExternal"} : string Location.loc), _ -> true
      | _ -> false)
    attrs
