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

type tag_info =
  | Blk_constructor of {
      name: string;
      num_nonconst: int;
      runtime: Variant_runtime.tagged_block;
    }
  | Blk_record_inlined of {
      name: string;
      num_nonconst: int;
      fields: (string * bool (* optional *)) array;
      mutable_flag: Asttypes.mutable_flag;
      runtime: Variant_runtime.block;
    }
  | Blk_tuple
  | Blk_poly_var
  | Blk_record of {
      fields: (string * bool (* optional *)) array;
      mutable_flag: Asttypes.mutable_flag;
      array: bool;
          (* [Record_array]: the fields are the elements of a JavaScript
             array *)
    }
  | Blk_module of string list
  | Blk_module_export of Ident.t list
  | Blk_extension
  | Blk_record_ext of {
      fields: string array;
      mutable_flag: Asttypes.mutable_flag;
    }

(* Label used by the lambda printer for a block; blocks carry no
   numeric tag anymore *)
let tag_label_of_tag_info (tag : tag_info) =
  match tag with
  | Blk_constructor {name} | Blk_record_inlined {name} -> name
  | Blk_tuple | Blk_poly_var | Blk_record _ | Blk_module _ | Blk_module_export _
  | Blk_extension | Blk_record_ext _ ->
    "0"

let mutable_flag_of_tag_info (tag : tag_info) =
  match tag with
  | Blk_record_inlined {mutable_flag}
  | Blk_record {mutable_flag}
  | Blk_record_ext {mutable_flag} ->
    mutable_flag
  | Blk_tuple | Blk_constructor _ | Blk_poly_var | Blk_module _
  | Blk_module_export _ | Blk_extension ->
    Immutable

let blk_record fields mutable_flag ~array =
  Blk_record {fields; mutable_flag; array}
let blk_record_ext fields mutable_flag = Blk_record_ext {fields; mutable_flag}

let blk_record_inlined fields name num_nonconst ~runtime mutable_flag =
  Blk_record_inlined {fields; name; num_nonconst; mutable_flag; runtime}

let ref_tag_info : tag_info =
  Blk_record
    {fields = [|("contents", false)|]; mutable_flag = Mutable; array = false}

type field_dbg_info =
  | Fld_record of {name: string}
  | Fld_module of {name: string}
  | Fld_record_inline of {name: string}
  | Fld_record_extension of {name: string}
  | Fld_tuple
  | Fld_poly_var_tag
  | Fld_poly_var_content
  | Fld_extension
  | Fld_variant
  | Fld_cons

let fld_record name = Fld_record {name}

let fld_record_extension name = Fld_record_extension {name}

type set_field_dbg_info =
  | Fld_record_set of string
  | Fld_record_inline_set of string
  | Fld_record_extension_set of string

let ref_field_set_info : set_field_dbg_info = Fld_record_set "contents"
let fld_record_set name = Fld_record_set name

let fld_record_inline name = Fld_record_inline {name}

let fld_record_inline_set name = Fld_record_inline_set name

let fld_record_extension_set name = Fld_record_extension_set name

type immediate_or_pointer = Immediate | Pointer

(* The target of a dynamic [import], resolved at translation: the argument
   of the import primitive is a module reference, never an expression. *)
type import_source =
  | Import_module of {module_: Ident.t; path: string list}
    (* a ReScript module, or a value/submodule reached from one
         ([path = []]: the module itself). The module is resolved here, at
         translation; the JS export name for a nested [path] is resolved
         where the cmj tables live, at emission. *)
  | Import_external of {
      module_: External_ffi_types.external_module_name;
      path: string list;
          (* access path inside the module: @scope segments then the
             name; [] means the external is the module itself *)
    }

(* `%identity` / `%ignore` / unary `+`: builtins that erase at translation
   rather than primitives. See [builtin]. *)
type eliminated = Identity | Ignore

(* A JSX element, built by [Translcore] from a call the JSX PPX produced. The arguments of [Pjsx] are, in evaluation order: the tag,
   the spread props (if [jsx_spread]), one value per [jsx_props] entry, the
   children ([jsx_children] of them) and the key (if [jsx_key]). *)
type jsx_element = {
  jsx_name: string; (* name of the external, only printed by [Printlambda] *)
  jsx_ffi: External_ffi_types.external_decl;
  jsx_multi: bool; (* [jsxs]: each child is a separate argument *)
  jsx_fragment: bool; (* the tag is the JSX module's [jsxFragment] *)
  jsx_spread: bool;
  jsx_props: (string * bool) list; (* runtime name, optional *)
  jsx_children: int option; (* [None]: no children prop *)
  jsx_key: bool;
}

type primitive =
  | Pdebugger
  | Ptypeof
  | Psome
  | Psome_not_nest
      (** [Some x] where [x] cannot itself be [undefined], so no wrapping is
          needed. *)
  | Pnot_nested_option
      (** The identity on an option whose payload cannot be [undefined], so
          it is never the block that represents [Some] of undefined. The
          translation of a call marks such arguments, so that the body of an
          inlined function unwraps them without
          [Primitive_option.valFromOption]. *)
  (* Operations on heap blocks *)
  | Pmakeblock of tag_info
  | Pfield of int * field_dbg_info
  | Psetfield of int * set_field_dbg_info
  | Pduprecord
  | Precord_rest of string list (* excluded runtime field names *)
  (* JS FFI calls, expanded from the external's spec at translation *)
  | Pjs_call of {
      prim_name: string;
      arg_types: External_arg_spec.params;
      ffi: External_ffi_types.external_decl;
    }
  | Pjsx of jsx_element
  | Pjs_object_create of External_arg_spec.obj_params
  | Pjs_object_get of string
  | Pjs_object_set of string
  (* Exceptions *)
  | Praise
  (* object operations *)
  | Pobjcomp of comparison
  | Pobjorder
  | Pobjmin
  | Pobjmax
  | Pobjtag
  | Pobjsize
  (* Boolean operations *)
  | Psequand
  | Psequor
  | Pnot
  | Pboolcomp of comparison
  | Pboolorder
  | Pboolmin
  | Pboolmax
  (* Integer operations *)
  | Pnegint
  | Paddint
  | Psubint
  | Pmulint
  | Pdivint
  | Pmodint
  | Ppowint
  | Pandint
  | Porint
  | Pxorint
  | Pnotint
  | Plslint
  | Plsrint
  | Pasrint
  | Pintcomp of comparison
  | Pintorder
  | Pintmin
  | Pintmax
  (* Float operations *)
  | Pintoffloat
  | Pfloatofint
  | Pnegfloat
  | Pmodfloat
  | Paddfloat
  | Psubfloat
  | Pmulfloat
  | Pdivfloat
  | Ppowfloat
  | Pfloatcomp of comparison
  | Pfloatorder
  | Pfloatmin
  | Pfloatmax
  (* BigInt operations *)
  | Pnegbigint
  | Paddbigint
  | Psubbigint
  | Ppowbigint
  | Pmulbigint
  | Pdivbigint
  | Pmodbigint
  | Pandbigint
  | Porbigint
  | Pxorbigint
  | Pnotbigint
  | Plslbigint
  | Pasrbigint
  | Pbigintcomp of comparison
  | Pbigintorder
  | Pbigintmin
  | Pbigintmax
  (* String operations *)
  | Pstringlength
  | Pstringcomp of comparison
  | Pstringorder
  | Pstringmin
  | Pstringmax
  | Pstringadd
  (* Array operations *)
  | Pmakearray
  | Parraylength
  | Parrayrefu
  | Parraysetu
  | Parrayrefs
  (* List primitives *)
  | Pmakelist
  (* dict primitives *)
  | Pmakedict
  | Pdict_has
  (* promise *)
  | Pawait
  (* module *)
  | Pimport of import_source
  | Pinit_mod
  | Pupdate_mod
  (* hash *)
  | Phash_mixint
  | Phash_mixstring
  | Phash_finalmix
  (* Test if the argument is null or undefined *)
  | Pis_null_undefined
  (* exn *)
  | Pcreate_extension of string
  | Pcaught_to_exn
      (** The exception for a value caught by JavaScript, which may be anything *)
  (* js *)
  | Pjscomp of comparison
  | Pnull_to_opt
  | Pnull_undefined_to_opt
  (* Produced by Lam_pass_remove_alias, not by translation *)
  | Pis_null
  | Pis_not_none
  | Pval_from_option
  | Pval_from_option_not_nest
  | Pis_poly_var_block
  (* Validated JavaScript source from [raw], [ffi], or [re], together with its
     expression/program kind. For example, [%raw("x + 1")] carries ["x + 1"]
     as code, not as a decoded runtime string. *)
  | Praw_js_code of Js_raw_info.t
  | Pjs_fn_method
  (* A JavaScript tagged template operation. For [sql`id = ${id}`], the payload
     is ["id = "; ""] and the primitive arguments are [sql; id]. Segment text
     remains raw and may contain invalid escapes. *)
  | Ptagged_template of string list
  (* An ordinary backquoted-template operation. For [`a ${value}\n`], the
     payload contains the source and semantic forms of ["a "] and ["\\n"],
     and the primitive arguments contain [value]. The source forms are retained
     for JavaScript output; semantic forms are used by optimizations. *)
  | Ptemplate of Asttypes.template_segment list
  (* {...target, ...sources} *)
  | Pdict_spread
  (* [Primitive_array.spread(parts)] and [Primitive_list.spread(parts)], the
     concatenation of an array of arrays or lists *)
  | Parray_spread
  | Plist_spread

and comparison = Ceq | Cneq | Clt | Cgt | Cle | Cge

type structured_constant =
  | Const_int of int32
  | Const_char of int
    (* The decoded Unicode code point; literal source spelling is no longer
       present at this layer. *)
  | Const_string of string
    (* A decoded runtime string value; literal source spelling is no longer
       present at this layer. *)
  | Const_float of string
  | Const_bigint of bool * string
  | Const_block of tag_info * structured_constant list
  | Const_constructor of Variant_runtime.tag
      (** Constant constructor of a nominal variant, from its canonical
          runtime descriptor. Integer-represented ones are [Const_int]. *)
  | Const_polyvar of string
      (** Tagless polymorphic variant; numeric-looking names are [Const_int]. *)
  | Const_assertfalse
  | Const_module_alias
  | Const_js_false
  | Const_js_true
  | Const_js_null
  | Const_some of structured_constant
  | Const_js_undefined of {is_unit: bool}
      (** [is_unit] tells the unit value apart from JS [undefined]; both emit
          [undefined]. *)

(* What a `%builtin` name in the primitive table means. Only [Primitive]
   reaches the IR: [mk_builtin] erases the other cases at translation, so
   they need no [primitive] constructor to stand in for them. *)
type builtin =
  | Primitive of primitive
  | Eliminated of eliminated
  | Constant of structured_constant

type inline_attribute =
  | Always_inline (* [@inline] or [@inline always] *)
  | Never_inline (* [@inline never] *)
  | Default_inline (* no [@inline] attribute *)

type let_kind = Strict | Alias | StrictOpt | Variable

type function_attribute = {
  inline: inline_attribute;
  is_a_functor: bool;
  return_unit: bool;
  async: bool;
  directive: string option;
  one_unit_arg: bool;
}

type t =
  | Lvar of Ident.t
  | Lglobal_module of Ident.t
      (** A reference to another compilation unit: a name the module system
          resolves, not a value this one computes. *)
  | Lconst of structured_constant
  | Lapply of lambda_apply
  | Lfunction of lfunction
  | Llet of let_kind * Ident.t * t * t
  | Lletrec of (Ident.t * t) list * t
  | Lprim of prim_info
  | Lswitch of t * lambda_switch
  | Lstringswitch of
      t * (string * t * branch_loc) list * (t * branch_loc) option * Location.t
  | Lstaticraise of int * t list
  | Lstaticcatch of t * (int * Ident.t list) * t * branch_loc
  | Ltrywith of t * Ident.t * t
  | Ltryfinally of t * t
  | Lifthenelse of t * t * t * if_locs
  | Lsequence of t * t
  | Lbreak
  | Lcontinue
  | Lwhile of t * t
  | Lfor of Ident.t * t * t * Asttypes.direction_flag * t
  | Lfor_of of Ident.t * t * t
  | Lfor_await_of of Ident.t * t * t
  | Lassign of Ident.t * t

and lfunction = {
  params: Ident.t list;
  body: t;
  attr: function_attribute; (* specified with [@inline] attribute *)
  loc: Location.t;
}

and prim_info = {primitive: primitive; args: t list; loc: Location.t}

and lambda_apply = {
  ap_func: t;
  ap_args: t list;
  ap_loc: Location.t;
  ap_result_not_nested: bool;
      (* The call's own type is [option<t>], where [t] cannot be [undefined]:
         a body inlined here returns a [Some(v)] as [v], without
         [Primitive_option.some] (see
         [Lam_beta_reduce.propagate_beta_reduce]) *)
}

and branch_loc =
  | No_branch_loc
  | Branch_loc of {pat_loc: Location.t; body_loc: Location.t}

and if_locs =
  | No_if_locs
  | If_locs of {if_loc: Location.t; then_loc: branch_loc; else_loc: branch_loc}

and switch_key =
  | Switch_int of int
  | Switch_constructor of Variant_runtime.constructor_case

and switch_dispatch =
  | Switch_direct
  | Switch_variant of Variant_runtime.matching_facts

and 'a switch = {
  sw_consts_full: bool;
  sw_consts: (switch_key * 'a * branch_loc) list;
  sw_blocks_full: bool;
  sw_blocks: (switch_key * 'a * branch_loc) list;
  sw_failaction: ('a * branch_loc) option;
  sw_dispatch: switch_dispatch;
  sw_loc: Location.t;
}

and lambda_switch = t switch

let has_loc (loc : Location.t) =
  (not loc.loc_ghost) && loc.loc_start.pos_cnum >= 0

let no_branch_loc = No_branch_loc

let branch_loc ?(pat_loc = Location.none) body_loc =
  if pat_loc == Location.none && body_loc == Location.none then No_branch_loc
  else Branch_loc {pat_loc; body_loc}

let has_branch_loc = function
  | No_branch_loc -> false
  | Branch_loc {pat_loc; body_loc} -> has_loc pat_loc || has_loc body_loc

(* This is actually a dummy value
    not necessary "()", it can be used as a place holder for module
    alias etc.
*)
let const_int (i : int) = Const_int (Int32.of_int i)

let const_string s = Const_string (String_literal.normalize_semantic s)

let const_of_typed (c : Asttypes.constant) : structured_constant =
  match c with
  | Asttypes.Const_int i -> Const_int (Int32.of_int i)
  | Asttypes.Const_char i -> Const_char i
  | Asttypes.Const_string s -> Const_string s
  | Asttypes.Const_float f -> Const_float f
  | Asttypes.Const_bigint (sign, i) -> Const_bigint (sign, i)

let const_unit = Const_js_undefined {is_unit = true}

(* The JS value of a constant constructor: unit has its own constant, and a
   constructor represented as a number is a genuine number at runtime, so
   folding sees it as an ordinary integer. *)
let const_constructor (tag : Variant_runtime.tag) =
  if tag.name = "()" then const_unit
  else
    match tag.literal with
    | Variant_runtime.Int v when tag.name <> "[]" -> Const_int (Int32.of_int v)
    | _ -> Const_constructor tag

(* A constructor with an optional shape carries no payload when constant. *)
let const_shape_none = Const_js_undefined {is_unit = false}

(* The JS value of a polymorphic variant's name: a numeric-looking name is a
   number at runtime, anything else is a string. Used both for a tagless
   variant and for the name field of one carrying a payload. *)
let const_polyvar name =
  if Ext_string.is_valid_hash_number name then Const_int (Int32.of_string name)
  else Const_polyvar name

let const_polyvar_name name =
  match const_polyvar name with
  | Const_polyvar s -> Const_string s
  | c -> c

let const_module_alias = Const_module_alias

let lambda_assert_false = Lconst Const_assertfalse

let lambda_module_alias = Lconst const_module_alias

let lambda_unit = Lconst const_unit
let lambda_true = Lconst Const_js_true
let lambda_false = Lconst Const_js_false

(* [r := r.contents + delta]. The reference is mentioned twice, so bind it
   unless it is already a variable. *)
let eq_comparison (p : comparison) (p1 : comparison) = p = p1

let eq_field_dbg_info (x : field_dbg_info) (y : field_dbg_info) = x = y
let eq_set_field_dbg_info (x : set_field_dbg_info) (y : set_field_dbg_info) =
  x = y

let eq_tag_info (x : tag_info) y = x = y

let eq_primitive_approx (lhs : primitive) (rhs : primitive) =
  match lhs with
  | Praise
  (* generic comparison *)
  | Pobjorder | Pobjmin | Pobjmax | Pobjtag | Pobjsize
  (* bool primitives *)
  | Psequand | Psequor | Pnot | Pboolcomp _ | Pboolorder | Pboolmin | Pboolmax
  (* int primitives *)
  | Pnegint | Paddint | Psubint | Pmulint | Pdivint | Pmodint | Ppowint
  | Pnotint | Pandint | Porint | Pxorint | Plslint | Plsrint | Pasrint
  | Pintorder | Pintmin | Pintmax
  (* float primitives *)
  | Pintoffloat | Pfloatofint | Pnegfloat | Paddfloat | Psubfloat | Pmulfloat
  | Pdivfloat | Pmodfloat | Ppowfloat | Pfloatorder | Pfloatmin | Pfloatmax
  (* bigint primitives *)
  | Pnegbigint | Paddbigint | Psubbigint | Pmulbigint | Pdivbigint | Pmodbigint
  | Ppowbigint | Pnotbigint | Pandbigint | Porbigint | Pxorbigint | Plslbigint
  | Pasrbigint | Pbigintorder | Pbigintmin | Pbigintmax
  (* string primitives *)
  | Pstringlength | Pstringadd | Pstringcomp _ | Pstringorder | Pstringmin
  | Pstringmax
  (* List primitives *)
  | Pmakelist
  (* dict primitives *)
  | Pmakedict | Pdict_spread | Pdict_has
  (* spread primitives *)
  | Parray_spread | Plist_spread
  (* promise *)
  | Pawait
  (* etc *)
  | Pval_from_option | Pval_from_option_not_nest | Pnull_to_opt
  | Pnull_undefined_to_opt | Pis_null | Pis_not_none | Psome | Psome_not_nest
  | Pnot_nested_option | Pis_null_undefined | Ptypeof | Pis_poly_var_block
  | Pdebugger | Pcaught_to_exn | Pinit_mod | Pupdate_mod | Pduprecord
  | Pmakearray | Parraylength | Parrayrefu | Parraysetu | Parrayrefs
  | Pjs_fn_method | Phash_mixstring | Phash_mixint | Phash_finalmix
  | Precord_rest _ ->
    rhs = lhs
  (* Reachable only via the optimizer's term-equality comparison, which the
     test suite doesn't exercise for template primitives. *)
  | Ptagged_template _ | Ptemplate _ -> ( ((rhs = lhs) [@coverage off]))
  | Pcreate_extension a -> (
    match rhs with
    | Pcreate_extension b -> a = (b : string)
    | _ -> false)
  (* | Pcaml_obj_set_length -> rhs = Pcaml_obj_set_length *)
  | Pfield (n0, info0) -> (
    match rhs with
    | Pfield (n1, info1) -> n0 = n1 && eq_field_dbg_info info0 info1
    | _ -> false)
  | Psetfield (i0, info0) -> (
    match rhs with
    | Psetfield (i1, info1) -> i0 = i1 && eq_set_field_dbg_info info0 info1
    | _ -> false)
  | Pmakeblock info0 -> (
    match rhs with
    | Pmakeblock info1 -> eq_tag_info info0 info1
    | _ -> false)
  | Pjs_call {prim_name; arg_types; ffi; _} -> (
    match rhs with
    | Pjs_call rhs ->
      prim_name = rhs.prim_name && arg_types = rhs.arg_types && ffi = rhs.ffi
    | _ -> false)
  | Pjsx jsx -> (
    match rhs with
    | Pjsx rhs -> jsx = rhs
    | _ -> false)
  | Pimport src -> (
    match rhs with
    | Pimport src2 -> src = src2
    | _ -> false)
  | Pjs_object_create obj_create -> (
    match rhs with
    | Pjs_object_create obj_create1 -> obj_create = obj_create1
    | _ -> false)
  | Pobjcomp comparison -> (
    match rhs with
    | Pobjcomp comparison1 -> eq_comparison comparison comparison1
    | _ -> false)
  | Pintcomp comparison -> (
    match rhs with
    | Pintcomp comparison1 -> eq_comparison comparison comparison1
    | _ -> false)
  | Pfloatcomp comparison -> (
    match rhs with
    | Pfloatcomp comparison1 -> eq_comparison comparison comparison1
    | _ -> false)
  | Pbigintcomp comparison -> (
    match rhs with
    | Pbigintcomp comparison1 -> eq_comparison comparison comparison1
    | _ -> false)
  | Pjscomp comparison -> (
    match rhs with
    | Pjscomp comparison1 -> eq_comparison comparison comparison1
    | _ -> false)
  | Pjs_object_get name -> (
    match rhs with
    | Pjs_object_get rhs_name -> name = rhs_name
    | _ -> false)
  | Pjs_object_set name -> (
    match rhs with
    | Pjs_object_set rhs_name -> name = rhs_name
    | _ -> false)
  | Praw_js_code _ -> false
(* TOO lazy, here comparison is only approximation*)

let is_immutable_block (info : tag_info) =
  mutable_flag_of_tag_info info = Immutable

(* The number of [Some] around a none, as in [Some (Some None)], or [-1] if
   [c] is not a nested none. *)
let rec const_some_none_depth (c : structured_constant) : int =
  match c with
  | Const_some v ->
    let depth = const_some_none_depth v in
    if depth < 0 then depth else depth + 1
  | Const_module_alias | Const_js_undefined _
  (* A constructor represented by [undefined], [@as(undefined)] *)
  | Const_constructor {literal = Undefined} ->
    0
  | _ -> -1

(* A constant that has to be built at run time rather than shared. A [Some]
   around a (nested) none is emitted as a new optional block, see
   [Lam_compile_const.translate_some]. *)
let rec const_is_allocating (c : structured_constant) : bool =
  match c with
  | Const_some t ->
    (* [Some (Some x)] allocates exactly when [Some x] does: when [x] is a
       none, or allocates itself. So the chain is walked once, down to [x],
       which keeps a deep [Some] linear. *)
    let rec inner (c : structured_constant) =
      match c with
      | Const_some v -> inner v
      | _ -> c
    in
    let x = inner t in
    const_some_none_depth x >= 0 || const_is_allocating x
  | Const_block _ -> true
  | Const_js_null | Const_js_undefined _ | Const_js_true | Const_js_false
  | Const_int _ | Const_assertfalse | Const_constructor _ | Const_char _
  | Const_string _ | Const_float _ | Const_bigint _ | Const_polyvar _
  | Const_module_alias ->
    false

(* Whether a constant compiles to an object literal, whose identity the program
   can observe, such as a record or a [Some] around one. Excludes a nested none
   such as [Some(None)]: [Primitive_option.some] returns one frozen marker
   object for each nesting depth, so every copy is the same object and [===]
   still holds. *)
let rec const_has_identity (c : structured_constant) : bool =
  match c with
  | Const_block _ -> true
  | Const_some t -> const_has_identity t
  | Const_js_null | Const_js_undefined _ | Const_js_true | Const_js_false
  | Const_int _ | Const_assertfalse | Const_constructor _ | Const_char _
  | Const_string _ | Const_float _ | Const_bigint _ | Const_polyvar _
  | Const_module_alias ->
    false

let rec const_eq_approx (x : structured_constant) (y : structured_constant) =
  match x with
  | Const_module_alias -> y = Const_module_alias
  | Const_js_null -> y = Const_js_null
  | Const_js_undefined b -> y = Const_js_undefined b
  | Const_js_true -> y = Const_js_true
  | Const_js_false -> y = Const_js_false
  | Const_int ix -> (
    match y with
    | Const_int iy -> ix = iy
    | _ -> false)
  | Const_assertfalse -> y = Const_assertfalse
  | Const_constructor ix -> (
    match y with
    | Const_constructor iy -> ix = iy
    | _ -> false)
  | Const_char ix -> (
    match y with
    | Const_char iy -> ix = iy
    | _ -> false)
  | Const_string sx -> (
    match y with
    | Const_string sy -> sx = sy
    | _ -> false)
  | Const_float ix -> (
    match y with
    | Const_float iy -> ix = iy
    | _ -> false)
  | Const_bigint (sx, ix) -> (
    match y with
    | Const_bigint (sy, iy) -> sx = sy && ix = iy
    | _ -> false)
  | Const_polyvar ix -> (
    match y with
    | Const_polyvar iy -> ix = iy
    | _ -> false)
  | Const_block (ix, ixs) -> (
    match y with
    | Const_block (iy, iys) ->
      ix = iy && Ext_list.for_all2_no_exn ixs iys const_eq_approx
    | _ -> false)
  | Const_some ix -> (
    match y with
    | Const_some iy -> const_eq_approx ix iy
    | _ -> false)

let cmp_int32 (cmp : comparison) (a : int32) b : bool =
  match cmp with
  | Ceq -> a = b
  | Cneq -> a <> b
  | Cgt -> a > b
  | Cle -> a <= b
  | Clt -> a < b
  | Cge -> a >= b

let cmp_float (cmp : comparison) (a : float) b : bool =
  match cmp with
  | Ceq -> a = b
  | Cneq -> a <> b
  | Cgt -> a > b
  | Cle -> a <= b
  | Clt -> a < b
  | Cge -> a >= b

(* Constructors. The type is private outside this module, so every term is
   built through one of these. They are plain for now; the normalizations that
   Lambda.prim / Lambda.if_ / Lambda.switch perform will move here when the two layers
   become one type. *)

let var id : t = Lvar id
let global_module id : t = Lglobal_module id
let const ct : t = Lconst ct

let function_ ~loc ~attr ~params ~body : t = Lfunction {params; body; attr; loc}

let let_ kind id e body : t = Llet (kind, id, e, body)
let letrec bindings body : t = Lletrec (bindings, body)

let staticraise i args : t = Lstaticraise (i, args)

let staticcatch ?(loc = no_branch_loc) body catch handler : t =
  Lstaticcatch (body, catch, handler, loc)
let try_ body id handler : t = Ltrywith (body, id, handler)
let try_finally body finally : t = Ltryfinally (body, finally)
let break : t = Lbreak
let continue : t = Lcontinue
let while_ cond body : t = Lwhile (cond, body)
let for_ id from_ to_ dir body : t = Lfor (id, from_, to_, dir, body)
let for_of id iterable body : t = Lfor_of (id, iterable, body)

let for_await_of id iterable body : t = Lfor_await_of (id, iterable, body)

let assign id body : t = Lassign (id, body)

exception Not_simple_form

(**

   [is_eta_conversion_exn params inner_args outer_args]
   case 1:
   {{
    (fun params -> wrap (primitive (inner_args)) args
   }}
   when [inner_args] are the same as [params], it can be simplified as
   [wrap (primitive args)]

    where [wrap] used to be simple instructions
    Note that [external] functions are forced to do eta-conversion
    when combined with [|>] operator, we need to make sure beta-reduction
    is applied though since `[@variadic]` needs such guarantee.
    Since `[@variadic] is the tail position
*)
let rec is_eta_conversion_exn params inner_args outer_args : t list =
  match (params, inner_args, outer_args) with
  | x :: xs, Lvar y :: ys, r :: rest when Ident.same x y ->
    r :: is_eta_conversion_exn xs ys rest
  | [], [], [] -> []
  | _, _, _ -> raise_notrace Not_simple_form

let may_skip_operands (primitive : primitive) =
  match primitive with
  | Psequand | Psequor -> true
  | Pdebugger | Ptypeof | Psome | Psome_not_nest | Pnot_nested_option
  | Pmakeblock _ | Pfield _ | Psetfield _ | Pduprecord | Precord_rest _
  | Pjs_call _ | Pjsx _ | Pjs_object_create _ | Pjs_object_get _
  | Pjs_object_set _ | Praise | Pobjcomp _ | Pobjorder | Pobjmin | Pobjmax
  | Pobjtag | Pobjsize | Pnot | Pboolcomp _ | Pboolorder | Pboolmin | Pboolmax
  | Pnegint | Paddint | Psubint | Pmulint | Pdivint | Pmodint | Ppowint
  | Pandint | Porint | Pxorint | Pnotint | Plslint | Plsrint | Pasrint
  | Pintcomp _ | Pintorder | Pintmin | Pintmax | Pintoffloat | Pfloatofint
  | Pnegfloat | Pmodfloat | Paddfloat | Psubfloat | Pmulfloat | Pdivfloat
  | Ppowfloat | Pfloatcomp _ | Pfloatorder | Pfloatmin | Pfloatmax | Pnegbigint
  | Paddbigint | Psubbigint | Ppowbigint | Pmulbigint | Pdivbigint | Pmodbigint
  | Pandbigint | Porbigint | Pxorbigint | Pnotbigint | Plslbigint | Pasrbigint
  | Pbigintcomp _ | Pbigintorder | Pbigintmin | Pbigintmax | Pstringlength
  | Pstringcomp _ | Pstringorder | Pstringmin | Pstringmax | Pstringadd
  | Pmakearray | Parraylength | Parrayrefu | Parraysetu | Parrayrefs | Pmakelist
  | Pmakedict | Pdict_has | Pawait | Pimport _ | Pinit_mod | Pupdate_mod
  | Phash_mixint | Phash_mixstring | Phash_finalmix | Pis_null_undefined
  | Pcreate_extension _ | Pcaught_to_exn | Pjscomp _ | Pnull_to_opt
  | Pnull_undefined_to_opt | Pis_null | Pis_not_none | Pval_from_option
  | Pval_from_option_not_nest | Pis_poly_var_block | Praw_js_code _
  | Pjs_fn_method | Ptagged_template _ | Ptemplate _ | Pdict_spread
  | Parray_spread | Plist_spread ->
    false

(* Whether [primitive] on [args], the arguments of a call, evaluates them as
   the call does. [&&] and [||] may skip their right operand, so the argument
   for it must be one whose evaluation does nothing. *)
let evaluates_args_as_call (primitive : primitive) (args : t list) =
  (not (may_skip_operands primitive))
  ||
  match args with
  | [] -> true
  | _ :: rest ->
    List.for_all
      (fun (arg : t) ->
        match arg with
        | Lconst _ | Lvar _ -> true
        | _ -> false)
      rest

let rec eq_approx (l1 : t) (l2 : t) =
  match l1 with
  | Lglobal_module i1 -> (
    match l2 with
    | Lglobal_module i2 -> Ident.same i1 i2
    | _ -> false)
  | Lvar i1 -> (
    match l2 with
    | Lvar i2 -> Ident.same i1 i2
    | _ -> false)
  | Lconst c1 -> (
    match l2 with
    | Lconst c2 -> const_eq_approx c1 c2
    | _ -> false)
  | Lapply app1 -> (
    match l2 with
    | Lapply app2 ->
      app1.ap_result_not_nested = app2.ap_result_not_nested
      && eq_approx app1.ap_func app2.ap_func
      && eq_approx_list app1.ap_args app2.ap_args
    | _ -> false)
  | Lifthenelse (a, b, c, _) -> (
    match l2 with
    | Lifthenelse (a0, b0, c0, _) ->
      eq_approx a a0 && eq_approx b b0 && eq_approx c c0
    | _ -> false)
  | Lsequence (a, b) -> (
    match l2 with
    | Lsequence (a0, b0) -> eq_approx a a0 && eq_approx b b0
    | _ -> false)
  | Lbreak -> l2 = Lbreak
  | Lcontinue -> l2 = Lcontinue
  | Lwhile (p, b) -> (
    match l2 with
    | Lwhile (p0, b0) -> eq_approx p p0 && eq_approx b b0
    | _ -> false)
  | Lassign (v0, l0) -> (
    match l2 with
    | Lassign (v1, l1) -> Ident.same v0 v1 && eq_approx l0 l1
    | _ -> false)
  | Lstaticraise (id, ls) -> (
    match l2 with
    | Lstaticraise (id1, ls1) -> id = id1 && eq_approx_list ls ls1
    | _ -> false)
  | Lprim info1 -> (
    match l2 with
    | Lprim info2 ->
      eq_primitive_approx info1.primitive info2.primitive
      && eq_approx_list info1.args info2.args
    | _ -> false)
  | Lstringswitch (arg, patterns, default, _) -> (
    match l2 with
    | Lstringswitch (arg2, patterns2, default2, _) ->
      eq_approx arg arg2
      && (match (default, default2) with
        | None, None -> true
        | Some (a, _), Some (b, _) -> eq_approx a b
        | _ -> false)
      && Ext_list.for_all2_no_exn patterns patterns2
           (fun ((k : string), v, _) (k2, v2, _) -> k = k2 && eq_approx v v2)
    | _ -> false)
  | Lfunction _
  | Llet (_, _, _, _)
  | Lletrec _ | Lswitch _ | Lstaticcatch _ | Ltrywith _ | Ltryfinally _
  | Lfor (_, _, _, _, _)
  | Lfor_of (_, _, _)
  | Lfor_await_of (_, _, _) ->
    false

and eq_approx_list ls ls1 = Ext_list.for_all2_no_exn ls ls1 eq_approx

(* The JavaScript value a constant is emitted as by [Lam_compile_const] and
   [Js_dump], not its source constructor. A constant of another
   representation keeps the dispatch at run time. *)
let untagged_value (c : structured_constant) : Untagged_dispatch.value option =
  match c with
  | Const_string s -> Some (Literal (String s))
  | Const_int i -> Some (Literal (Int (Int32.to_int i)))
  | Const_float f -> Some (Literal (Float f))
  | Const_js_true -> Some (Literal (Bool true))
  | Const_js_false -> Some (Literal (Bool false))
  | Const_js_null -> Some (Literal Null)
  | Const_js_undefined _ -> Some (Literal Undefined)
  | Const_polyvar name -> Some (Literal (String name))
  | Const_constructor {literal} -> Some (Literal literal)
  | Const_bigint (sign, digits) ->
    Some (Literal (BigInt (Bigint_utils.to_string sign digits)))
  | Const_block (Blk_tuple, _) -> Some Array
  | Const_block (Blk_record {array}, _) ->
    if array then Some Array else Some Object
  | Const_block
      ( ( Blk_constructor _ | Blk_record_inlined _ | Blk_poly_var
        | Blk_record_ext _ | Blk_module _ | Blk_module_export _ | Blk_extension
          ),
        _ ) ->
    Some Object
  | Const_char _ | Const_some _ | Const_module_alias | Const_assertfalse -> None

(* Runtime equality, rather than equality of tags: [@as(1)] and a payload
   [1.0] are the same JavaScript number, and [1_0n] and [10n] the same bigint.
   Integer tags are emitted through [Int32.of_int], just like [Const_int]. *)
let literal_denotes_same = Variant_runtime.same_literal_value

(* The dispatch of a switch on an untagged variant, which the code generator
   prints and constant folding evaluates. A switch with literal arms and no
   payload arm left is a plain switch on the literals. *)
let untagged_plan (sw : lambda_switch) =
  match sw.sw_dispatch with
  | Switch_variant ({block_types = _ :: _} as facts)
    when (sw.sw_consts_full && sw.sw_consts = [])
         || not (sw.sw_blocks_full && sw.sw_blocks = []) -> (
    let exception Not_untagged in
    match
      ( List.map
          (fun (key, action, arm_loc) ->
            match key with
            | Switch_constructor (Constant {literal}) ->
              (literal, (action, arm_loc))
            | Switch_constructor (Block _) | Switch_int _ -> raise Not_untagged)
          sw.sw_consts,
        List.map
          (fun (key, action, arm_loc) ->
            match key with
            | Switch_constructor (Block (Untagged {block_type})) ->
              (block_type, (action, arm_loc))
            | Switch_constructor (Constant _ | Block (Tagged _)) | Switch_int _
              ->
              raise Not_untagged)
          sw.sw_blocks )
    with
    | literal_arms, payload_arms ->
      Some
        (Untagged_dispatch.plan
           ~same:(fun (a, _) (b, _) -> eq_approx a b)
           {
             facts;
             literal_arms;
             payload_arms;
             literals_complete = sw.sw_consts_full;
             payloads_complete = sw.sw_blocks_full;
             fallback = sw.sw_failaction;
           })
    | exception Not_untagged -> None)
  | Switch_variant _ | Switch_direct -> None

let switch lam (lam_switch : lambda_switch) : t =
  let action_or_switch = function
    | Some action -> action
    | None -> (
      match lam_switch.sw_failaction with
      | Some (action, _) -> action
      | None -> Lswitch (lam, lam_switch))
  in
  let switch_on_int i =
    (* Because of inlining and dead code, we might be looking at a value of unexpected type
       e.g. an integer, so the const case might not be found *)
    let action =
      lam_switch.sw_consts
      |> List.find_map (fun (key, action, _) ->
          match key with
          | Switch_int ordinal when ordinal = i -> Some action
          | Switch_constructor (Constant {literal})
            when literal_denotes_same (Int i) literal ->
            (* A constant represented as a number, compared by value *)
            Some action
          | Switch_int _ | Switch_constructor _ -> None)
    in
    action_or_switch action
  in
  match (lam, lam_switch.sw_dispatch) with
  | Lconst cst, Switch_variant {block_types = _ :: _} -> (
    (* An untagged variant is dispatched on the value, so a constant
       scrutinee takes the arm the generated code takes for its JavaScript
       value, not the arm of the constructor it was written with *)
    match (untagged_plan lam_switch, untagged_value cst) with
    | Some plan, Some value -> (
      match Untagged_dispatch.select plan value with
      | Arm (action, _) -> action
      | Default -> action_or_switch None
      | Nothing -> Lswitch (lam, lam_switch))
    | (Some _ | None), _ -> Lswitch (lam, lam_switch))
  | Lconst (Const_constructor constant), _ ->
    (* By runtime value: a coercion accepts [@as(1.)] for [@as(1.0)] *)
    let action =
      lam_switch.sw_consts
      |> List.find_map (fun (key, action, _) ->
          match key with
          | Switch_constructor (Constant tag)
            when literal_denotes_same constant.literal tag.literal ->
            Some action
          | Switch_int _ | Switch_constructor _ -> None)
    in
    action_or_switch action
  | Lconst (Const_int i), _ -> switch_on_int (Int32.to_int i)
  | Lconst (Const_char i), _ -> switch_on_int i
  | Lconst (Const_block (tag_info, _)), _ ->
    let runtime =
      match tag_info with
      | Blk_constructor {runtime} -> Some (Variant_runtime.Tagged runtime)
      | Blk_record_inlined {runtime} -> Some runtime
      | Blk_tuple | Blk_poly_var | Blk_record _ | Blk_record_ext _
      | Blk_module _ | Blk_module_export _ | Blk_extension ->
        None
    in
    let same_runtime (block : Variant_runtime.block)
        (case : Variant_runtime.block) =
      match (block, case) with
      | Tagged block, Tagged case ->
        block.tag_name = case.tag_name
        && literal_denotes_same block.tag.literal case.tag.literal
      | _ -> block = case
    in
    let action =
      lam_switch.sw_blocks
      |> List.find_map (fun (key, action, _) ->
          match (key, runtime) with
          | Switch_constructor (Block case_runtime), Some runtime
            when same_runtime runtime case_runtime ->
            Some action
          | (Switch_int _ | Switch_constructor _), _ -> None)
    in
    action_or_switch action
  | _ -> Lswitch (lam, lam_switch)

let stringswitch ?(loc = Location.none) (lam : t) cases default : t =
  match lam with
  | Lconst (Const_string s) -> (
    match
      List.find_map
        (fun (k, action, _) -> if k = s then Some action else None)
        cases
    with
    | Some action -> action
    | None -> (
      match default with
      | Some (action, _) -> action
      | None -> assert false))
  | _ -> Lstringswitch (lam, cases, default, loc)

let rec seq (a : t) b : t =
  match a with
  | Lprim {primitive = Pmakeblock _; args = x :: xs} ->
    seq (List.fold_left seq x xs) b
  | Lprim {primitive = Pnull_to_opt | Pnull_undefined_to_opt; args = [a]} ->
    seq a b
  | _ -> Lsequence (a, b)

module Lift = struct
  let int i : t = Lconst (Const_int i)

  let bool b = if b then lambda_true else lambda_false

  let string s : t = Lconst (Const_string s)
end

let prim ~primitive:(prim : primitive) ~args loc : t =
  let default () : t = Lprim {primitive = prim; args; loc} in
  match args with
  | [Lconst a] -> (
    match (prim, a) with
    | Pnegint, Const_int i -> Lift.int (Int32.neg i)
    (* | Pfloatofint, ( (Const_int a)) *)
    (*   -> Lift.float (float_of_int a) *)
    | Pintoffloat, Const_float a ->
      Lift.int (Int32.of_float (float_of_string a))
    (* | Pnegfloat -> Lift.float (-. a) *)
    | Pstringlength, Const_string s ->
      Lift.int (Int32.of_int (String_literal.utf16_length s))
    (* | Pnegbint Pnativeint, ( (Const_nativeint i)) *)
    (*   ->   *)
    (*   Lift.nativeint (Nativeint.neg i) *)
    | Pnot, Const_js_true -> lambda_false
    | Pnot, Const_js_false -> lambda_true
    | _ -> default ())
  | [Lconst a; Lconst b] -> (
    match (prim, a, b) with
    | Pintcomp cmp, Const_int a, Const_int b -> Lift.bool (cmp_int32 cmp a b)
    | Pfloatcomp cmp, Const_float a, Const_float b ->
      (* FIXME: could raise? *)
      Lift.bool (cmp_float cmp (float_of_string a) (float_of_string b))
    | Pbigintcomp _, Const_bigint _, Const_bigint _ -> default ()
    | Pintcomp ((Ceq | Cneq) as op), Const_polyvar a, Const_polyvar b ->
      Lift.bool
        (match op with
        | Ceq -> a = (b : string)
        | Cneq -> a <> b
        | _ -> assert false)
    | ( Pintcomp ((Ceq | Cneq) as op),
        Const_constructor {literal = a},
        Const_constructor {literal = b} ) ->
      (* Constants are compared by their runtime values *)
      let same = Variant_runtime.same_literal_value a b in
      Lift.bool
        (match op with
        | Ceq -> same
        | Cneq -> not same
        | _ -> assert false)
    | ( ( Paddint | Psubint | Pmulint | Pdivint | Pmodint | Pandint | Porint
        | Pxorint | Plslint | Plsrint | Pasrint ),
        Const_int aa,
        Const_int bb ) -> (
      (* WE SHOULD keep it as [int], to preserve types *)
      let int_ = Lift.int in
      match prim with
      | Paddint -> int_ (Int32.add aa bb)
      | Psubint -> int_ (Int32.sub aa bb)
      | Pmulint -> int_ (Int32.mul aa bb)
      | Pdivint -> if bb = 0l then default () else int_ (Int32.div aa bb)
      | Pmodint -> if bb = 0l then default () else int_ (Int32.rem aa bb)
      | Pandint -> int_ (Int32.logand aa bb)
      | Porint -> int_ (Int32.logor aa bb)
      | Pxorint -> int_ (Int32.logxor aa bb)
      (* JS shifts use only the low 5 bits of the count *)
      | Plslint -> int_ (Int32.shift_left aa (Int32.to_int bb land 31))
      | Plsrint -> int_ (Int32.shift_right_logical aa (Int32.to_int bb land 31))
      | Pasrint -> int_ (Int32.shift_right aa (Int32.to_int bb land 31))
      | _ -> default ())
    | Psequand, Const_js_false, (Const_js_true | Const_js_false) -> lambda_false
    | Psequand, Const_js_true, Const_js_true -> lambda_true
    | Psequand, Const_js_true, Const_js_false -> lambda_false
    | Psequor, Const_js_true, (Const_js_true | Const_js_false) -> lambda_true
    | Psequor, Const_js_false, Const_js_true -> lambda_true
    | Psequor, Const_js_false, Const_js_false -> lambda_false
    | Pstringadd, Const_string a, Const_string b -> Lift.string (a ^ b)
    | _ -> default ())
  | _ -> (
    match prim with
    | Pmakeblock (Blk_module fields) -> (
      let rec aux fields args (var : Ident.t) i =
        match (fields, args) with
        | [], [] -> true
        | ( f :: fields,
            Lprim
              {
                primitive = Pfield (pos, Fld_module {name = f1});
                args = [(Lglobal_module v1 | Lvar v1)];
              }
            :: args ) ->
          pos = i && f = f1 && Ident.same var v1 && aux fields args var (i + 1)
        | _, _ -> false
      in
      match (fields, args) with
      | ( field1 :: rest,
          Lprim
            {
              primitive = Pfield (pos, Fld_module {name = f1});
              args = [((Lglobal_module v1 | Lvar v1) as lam)];
            }
          :: args1 ) ->
        if pos = 0 && field1 = f1 && aux rest args1 v1 1 then lam
        else default ()
      | _ -> default ())
    (* In this level, include is already expanded, so that
       {[
         { x0 : y0 ; x1 : y1 }
       ]}
       such module x can indeed be replaced by module y
    *)
    | _ -> default ())

let lfunction_can_be_inlined (lfunction : lfunction) =
  (not lfunction.attr.async) && lfunction.attr.directive = None

let rec apply ?(result_not_nested = false) fn args (ap_loc : Location.t) : t =
  let ap_result_not_nested = result_not_nested in
  match fn with
  | Lfunction lfunction when not (lfunction_can_be_inlined lfunction) ->
    Lapply {ap_func = fn; ap_args = args; ap_loc; ap_result_not_nested}
  | Lfunction
      {
        params;
        body =
          Lprim
            {
              primitive =
                ( Pnull_to_opt | Pnull_undefined_to_opt | Pis_null
                | Pis_null_undefined | Ptypeof ) as wrap;
              args = [Lprim ({primitive; args = inner_args} as primitive_call)];
            };
      }
    when evaluates_args_as_call primitive args -> (
    match is_eta_conversion_exn params inner_args args with
    | args ->
      prim ~primitive:wrap
        ~args:[prim ~primitive:primitive_call.primitive ~args ap_loc]
        ap_loc
    | exception Not_simple_form ->
      Lapply {ap_func = fn; ap_args = args; ap_loc; ap_result_not_nested})
  | Lfunction
      {params; body = Lprim ({primitive; args = inner_args} as primitive_call)}
    when evaluates_args_as_call primitive args -> (
    match is_eta_conversion_exn params inner_args args with
    | args -> prim ~primitive:primitive_call.primitive ~args ap_loc
    | exception _ ->
      Lapply {ap_func = fn; ap_args = args; ap_loc; ap_result_not_nested})
  | Lfunction
      {
        params;
        body =
          Lsequence
            ( Lprim ({primitive; args = inner_args} as primitive_call),
              (Lconst _ as const) );
      }
    when evaluates_args_as_call primitive args -> (
    match is_eta_conversion_exn params inner_args args with
    | args -> seq (prim ~primitive:primitive_call.primitive ~args ap_loc) const
    | exception _ ->
      Lapply {ap_func = fn; ap_args = args; ap_loc; ap_result_not_nested}
      (* | Lfunction {params;body} when Ext_list.same_length params args ->
          Ext_list.fold_right2 (fun p arg acc ->
            Llet(Strict,p,arg,acc)
          ) params args body *)
      (* TODO: more rigirous analysis on [let_kind] *))
  | Llet (kind, id, e, (Lfunction _ as fn)) ->
    let_ kind id e (apply ~result_not_nested fn args ap_loc)
  (* | Llet (kind0, id0, e0, Llet (kind,id, e, (Lfunction _ as fn))) ->
     Llet(kind0,id0,e0,Llet (kind, id, e, apply fn args loc status)) *)
  | _ -> Lapply {ap_func = fn; ap_args = args; ap_loc; ap_result_not_nested}

let not_ loc x : t =
  match x with
  | Lprim ({primitive = Pintcomp Cneq} as prim) ->
    Lprim {prim with primitive = Pintcomp Ceq}
  | _ -> prim ~primitive:Pnot ~args:[x] loc

let has_boolean_type (x : t) =
  match x with
  | Lprim
      {
        primitive =
          ( Pnot | Psequand | Psequor | Pis_not_none | Pobjcomp _ | Pboolcomp _
          | Pintcomp _ | Pfloatcomp _ | Pbigintcomp _ | Pstringcomp _ );
        loc;
      } ->
    Some loc
  | _ -> None

let rec eval_const_as_bool (v : structured_constant) : bool option =
  match v with
  | Const_int x -> Some (x <> 0l)
  | Const_assertfalse -> Some false
  | Const_char x -> Some (x <> 0)
  | Const_js_false | Const_js_null | Const_module_alias | Const_js_undefined _
    ->
    Some false
  | Const_js_true | Const_string _ | Const_polyvar _ | Const_float _
  | Const_bigint _ | Const_block _ ->
    Some true
  | Const_some b -> eval_const_as_bool b
  | Const_constructor {literal} -> (
    (* Truthiness of the canonical runtime representation *)
    match literal with
    | String s -> Some (s <> "")
    | Int i -> Some (i <> 0)
    | Bool b -> Some b
    | Null | Undefined -> Some false
    | Float _ | BigInt _ -> None)

let make_if ~loc ~then_loc ~else_loc (a : t) (b : t) (c : t) : t =
  let locs =
    if
      loc == Location.none && then_loc == No_branch_loc
      && else_loc == No_branch_loc
    then No_if_locs
    else If_locs {if_loc = loc; then_loc; else_loc}
  in
  Lifthenelse (a, b, c, locs)

let if_ ?(loc = Location.none) ?(then_loc = no_branch_loc)
    ?(else_loc = no_branch_loc) (a : t) (b : t) (c : t) : t =
  match a with
  | Lconst v -> (
    (* [Translcore.transl_branch] and [Matching.compile_match] rely on this
       choice of branch *)
    match eval_const_as_bool v with
    | Some v -> if v then b else c
    | None -> make_if ~loc ~then_loc ~else_loc a b c)
  | _ -> (
    match (b, c) with
    | _, Lconst Const_assertfalse ->
      seq a b (* TODO: we could customize more cases *)
    | Lconst Const_assertfalse, _ -> seq a c
    | Lconst Const_js_true, Lconst Const_js_false ->
      if has_boolean_type a != None then a
      else make_if ~loc ~then_loc ~else_loc a b c
    | Lconst Const_js_false, Lconst Const_js_true -> (
      match has_boolean_type a with
      | Some loc -> not_ loc a
      | None -> make_if ~loc ~then_loc ~else_loc a b c)
    (* [if a then raise e else c] becomes [(if a then raise e else ()); c]
       during JS lowering ({!Lam_compile}), not here: it is code motion rather
       than normalization, and doing it during construction would change the
       shape matching inspects after assembling the term and lose [else_loc]. *)
    | _ -> make_if ~loc ~then_loc ~else_loc a b c)

let loc_start_only (loc : Location.t) =
  if has_loc loc then {loc with loc_end = loc.loc_start} else loc

let loc_end_only (loc : Location.t) =
  if has_loc loc then {loc with loc_start = loc.loc_end} else loc

let sequor ~loc l r =
  (* Keep synthesized short-circuit branches zero-width so multiline `||`
     never sweeps across an executed operand on another line. *)
  if_ ~loc
    ~then_loc:(branch_loc (loc_start_only loc))
    ~else_loc:(branch_loc (loc_end_only loc))
    l lambda_true r

(** [l && r] *)
let sequand ~loc l r =
  if_ ~loc
    ~then_loc:(branch_loc (loc_end_only loc))
    ~else_loc:(branch_loc (loc_start_only loc))
    l r lambda_false

(** [l && r ] *)

let mk_builtin b args loc =
  match b with
  | Primitive p -> prim ~primitive:p ~args loc
  | Constant c -> (
    match args with
    | [] -> Lconst c
    | _ -> assert false)
  | Eliminated Identity -> (
    match args with
    | [arg] -> arg
    | _ -> assert false)
  | Eliminated Ignore -> (
    match args with
    | [arg] -> Lsequence (arg, lambda_unit)
    | _ -> assert false)

let default_function_attribute =
  {
    inline = Default_inline;
    is_a_functor = false;
    return_unit = false;
    async = false;
    one_unit_arg = false;
    directive = None;
  }

(* Build sharing keys *)
(***************)

let name_lambda strict arg fn =
  match arg with
  | Lvar id -> fn id
  | _ ->
    let id = Ident.create "let" in
    Llet (strict, id, arg, fn id)

(* To let-bind expressions to variables *)

let bind str var exp body =
  match exp with
  | Lvar var' when Ident.same var var' -> body
  | _ -> Llet (str, var, exp, body)
