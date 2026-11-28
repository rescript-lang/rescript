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

(** Creator utilities for the [J] module *)

type t = J.expression
(** check if a javascript ast is constant 

    The better signature might be 
    {[
      J.expression -> Js_output.t
    ]}
    for exmaple
    {[
      e ?print_int(3) :  0
                         --->
                         if(e){print_int(3)}
    ]}
*)

val remove_pure_sub_exp : t -> t option

val var : J.ident -> t

val js_global : string -> t

val ml_var_dot : Ident.t -> string -> t
(** [ml_var_dot ocaml_module name]
*)

val external_var_field :
  ?import_attributes:External_ffi_types.import_attributes ->
  external_name:string ->
  Ident.t ->
  field:string ->
  default:bool ->
  t
(** [external_var_field ~external_name ~dot id]
    Used in FFI
*)

val external_var :
  ?import_attributes:External_ffi_types.import_attributes ->
  external_name:string ->
  Ident.t ->
  t

val ml_module_as_var : Ident.t -> t

val runtime_call :
  string ->
  (* module_name *)
  string ->
  (* fn_name *)
  t list ->
  (* args *)
  t

val str : string -> t

val template_literal : Asttypes.template_segment -> t

val json_literal : string -> t

val record_rest : J.record_rest_field list -> t -> t

val ocaml_fun :
  ?immutable_mask:bool array ->
  ?directive:string ->
  return_unit:bool ->
  async:bool ->
  one_unit_arg:bool ->
  J.ident list ->
  J.block ->
  t

val method_ :
  ?directive:string ->
  async:bool ->
  return_unit:bool ->
  J.ident list ->
  J.block ->
  t

val econd : ?comment:string -> t -> t -> t -> t

val int : ?comment:string -> ?c:int -> int32 -> t

val small_int : int -> t

val bigint : bool -> string -> t

val float : string -> t

(* TODO: we can do hash consing for small integers *)
val zero_int_literal : t

val zero_bigint_literal : t

val dot : t -> string -> t

val module_access : t -> string -> int32 -> t

val array_length : t -> t

val string_length : t -> t

val string_append : ?comment:string -> t -> t -> t
(**
   When in ES6 mode, we can use Symbol to guarantee its uniquess,
   we can not tag [js] object, since it can be frozen 
*)

val array_index : t -> t -> t

val array_index_by_int : t -> Int32.t -> t

val record_access : t -> string -> Int32.t -> t

val inline_record_access : t -> string -> Int32.t -> t

val variant_access : t -> int32 -> t

val cons_access : t -> int32 -> t

val extension_access : t -> string option -> Int32.t -> t

val record_assign : t -> int32 -> string -> t -> t

val poly_var_tag_access : t -> t

val poly_var_value_access : t -> t

val extension_assign : t -> int32 -> string -> t -> t

val assign : t -> t -> t

val literal_tag : Variant_runtime.literal_tag -> t
val tag_type : Variant_runtime.tag_type -> t

val instanceof : t -> t -> t
(** [e0 instanceof e1] *)

val triple_equal : ?comment:string -> t -> t -> t
(* TODO: reduce [triple_equal] use *)

val int_equal : t -> t -> t

val int_bnot : t -> t

val string_equal : t -> t -> t

val eq_null_undefined_boolean : t -> t -> t

val neq_null_undefined_boolean : t -> t -> t

val is_int_tag : literal_tags:Variant_runtime.literal_tag list -> t -> t

val is_type_object : t -> t

val typeof : t -> t
val is_array : t -> t

val to_int32 : t -> t

val int32_add : t -> t -> t

val int32_minus : t -> t -> t

val int32_mul : t -> t -> t

val int32_div : checked:bool -> t -> t -> t

val int32_mod : checked:bool -> t -> t -> t

val int32_pow : t -> t -> t

val int32_lsl : t -> t -> t

val int32_lsr : ?comment:string -> t -> t -> t

val int32_asr : t -> t -> t

val int32_bxor : t -> t -> t

val int32_band : t -> t -> t

val int32_bor : t -> t -> t

val float_add : t -> t -> t

val float_minus : t -> t -> t

val float_neg : t -> t

val float_mul : t -> t -> t

val float_div : t -> t -> t

val float_mod : t -> t -> t

val float_pow : t -> t -> t

val int_comp : Lambda.comparison -> t -> t -> t

val bool_comp : Lambda.comparison -> t -> t -> t

val string_comp : Lambda.comparison -> t -> t -> t

val bigint_op : Js_op.binop -> t -> t -> t

val bigint_comp : Lambda.comparison -> t -> t -> t

val bigint_div : checked:bool -> t -> t -> t

val bigint_mod : checked:bool -> t -> t -> t

val float_comp : Lambda.comparison -> t -> t -> t

val js_comp : Lambda.comparison -> t -> t -> t

val not : t -> t

val call : ?comment:string -> info:Js_call_info.t -> t -> t list -> t

val tagged_template : t -> string list -> t list -> t

val jsx :
  callee:t ->
  tag:t ->
  spread:t option ->
  props:(string * t) list ->
  children:t list option ->
  key:t option ->
  multi:bool ->
  fragment:bool ->
  t

val interpolated_template : Asttypes.template_segment list -> t list -> t

val new_ : J.expression -> J.expression list -> t

val array : J.expression list -> t

val optional_block : J.expression -> J.expression

val optional_not_nest_block : J.expression -> J.expression

val make_block :
  J.tag_info ->
  (* tag_info *)
  J.expression list ->
  J.mutable_flag ->
  t

val seq : ?comment:string -> t -> t -> t

val object_entries : ?dup:J.expression -> J.property_map -> J.object_entry list

val obj : ?dup:J.expression -> J.property_map -> t

val obj_entries : J.object_entry list -> t

val define_own_property : t -> string -> t -> t
(** [Object.defineProperty(e, name, {value, ...})]: defines [name] as an own
    data property of [e], as a property of an object literal does, where an
    assignment would run a setter that [e] inherits *)

val define_own_properties : t -> t -> t
(** [Object.defineProperties(e, Object.getOwnPropertyDescriptors(source))]:
    copies the own properties of [source] to [e] as own data properties, where
    [Object.assign] would run a setter that [e] inherits *)

val true_ : t

val false_ : t

val bool : bool -> t

val unit : t
(** [unit] in ocaml will be compiled into [0]  in js *)

val undefined : t

val tag : ?name:string -> J.expression -> t

(** Note that this is coupled with how we encode block, if we use the 
    `Object.defineProperty(..)` since the array already hold the length,
    this should be a nop 
*)

val obj_length : J.expression -> t

val and_ : t -> t -> t

val or_ : t -> t -> t

val in_ : t -> t -> t

(** we don't expose a general interface, since a general interface is generally not safe *)

val dummy_obj : Lambda.tag_info -> t

val raw_js_code : Js_raw_info.t -> t

val nil : t

val is_null : t -> t

val is_null_undefined_constant : J.expression -> bool

val is_null_undefined : t -> t

val make_exception : string -> t

val variadic_args : t list -> t list
