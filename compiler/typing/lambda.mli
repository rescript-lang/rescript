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

(* The "lambda" intermediate code *)

open Asttypes

type tag_info =
  | Blk_constructor of {
      name: string;
      num_nonconst: int;
      runtime: Variant_runtime.tagged_block;
          (** Untagged scalar constructors are erased during typedtree
              translation; they cannot form Lambda or JavaScript blocks. *)
    }
  | Blk_record_inlined of {
      name: string;
      num_nonconst: int;
      fields: (string * bool (* optional *)) array;
      mutable_flag: mutable_flag;
      runtime: Variant_runtime.block;
    }
  | Blk_tuple
  | Blk_poly_var
  | Blk_record of {
      fields: (string * bool (* optional *)) array;
      mutable_flag: mutable_flag;
      array: bool;
          (* [Record_array]: the fields are the elements of a JavaScript
             array *)
    }
  | Blk_module of string list
  | Blk_module_export of Ident.t list
  | Blk_extension
    (* underlying is the same as tuple, immutable block
       {[
          exception A of int * int
       ]}
       is translated into
       {[
         [A, x, y]
       ]}
    *)
  | Blk_record_ext of {fields: string array; mutable_flag: mutable_flag}

val tag_label_of_tag_info : tag_info -> string
val mutable_flag_of_tag_info : tag_info -> mutable_flag
val blk_record : (string * bool) array -> mutable_flag -> array:bool -> tag_info

val blk_record_ext : string array -> mutable_flag -> tag_info

val blk_record_inlined :
  (string * bool) array ->
  string ->
  int ->
  runtime:Variant_runtime.block ->
  mutable_flag ->
  tag_info

val ref_tag_info : tag_info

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

val fld_record : string -> field_dbg_info

val fld_record_inline : string -> field_dbg_info

val fld_record_extension : string -> field_dbg_info

type set_field_dbg_info =
  | Fld_record_set of string
  | Fld_record_inline_set of string
  | Fld_record_extension_set of string

val ref_field_set_info : set_field_dbg_info

val fld_record_set : string -> set_field_dbg_info

val fld_record_inline_set : string -> set_field_dbg_info

val fld_record_extension_set : string -> set_field_dbg_info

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

(* A JSX element in JSX preserve mode, built by [Translcore] from a call the
   JSX PPX produced. The arguments of [Pjsx] are, in evaluation order: the tag,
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
  (* object primitives *)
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
  (* modules *)
  | Pimport of import_source
  | Pinit_mod
  | Pupdate_mod
  (* hash *)
  | Phash_mixint
  | Phash_mixstring
  | Phash_finalmix
  (* Test if the (integer) argument is outside an interval *)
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
  | Ptemplate of template_segment list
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
(* Meaning of kinds for let x = e in e':
    Strict: e may have side-effects; always evaluate e first
      (If e is a simple expression, e.g. a variable or constant,
       we may still substitute e'[x/e].)
    Alias: e is pure, we can substitute e'[x/e] if x has 0 or 1 occurrences
      in e'
    StrictOpt: e does not have side-effects, but depend on the store;
      we can discard e if x does not appear in e'
    Variable: the variable x is assigned later in e'
*)

(* [true] means yes, [false] may mean unknown *)
type function_attribute = {
  inline: inline_attribute;
  is_a_functor: bool;
  return_unit: bool;
  async: bool;
  directive: string option;
  one_unit_arg: bool;
}

type t = private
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
  (* switch on strings, clauses are sorted by string order,
     strings are pairwise distinct *)
  | Lstringswitch of
      t * (string * t * branch_loc) list * (t * branch_loc) option * Location.t
  | Lstaticraise of int * t list
  | Lstaticcatch of t * (int * Ident.t list) * t * branch_loc
  | Ltrywith of t * Ident.t * t
  | Ltryfinally of t * t
      (** [Ltryfinally (body, finally)] evaluates [body], then [finally] however
          [body] is left (normally, by an exception, or by break/continue/return),
          and has the value of [body]. A try with both catch and finally is an
          [Ltryfinally] around an [Ltrywith]. *)
  | Lifthenelse of t * t * t * if_locs
  | Lsequence of t * t
  | Lbreak
  | Lcontinue
  | Lwhile of t * t
  | Lfor of Ident.t * t * t * direction_flag * t
  | Lfor_of of Ident.t * t * t
  | Lfor_await_of of Ident.t * t * t
  | Lassign of Ident.t * t

and lfunction = {
  params: Ident.t list;
  body: t;
  attr: function_attribute; (* specified with [@inline] attribute *)
  loc: Location.t;
}

and prim_info = private {primitive: primitive; args: t list; loc: Location.t}

and lambda_apply = private {
  ap_func: t;
  ap_args: t list;
  ap_loc: Location.t;
  ap_tailcall: Tailcall_check.t option;
  ap_result_not_nested: bool;
      (** The call's own type is [option<t>], where [t] cannot be [undefined]:
          a body inlined here returns a [Some(v)] as [v], without
          [Primitive_option.some]. Set by the translation of a call and by
          [Lam_beta_reduce.propagate_beta_reduce]. *)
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
  sw_failaction: ('a * branch_loc) option; (* Action to take if failure *)
  sw_dispatch: switch_dispatch;
  sw_loc: Location.t;
}

and lambda_switch = t switch

val has_loc : Location.t -> bool
val no_branch_loc : branch_loc
val branch_loc : ?pat_loc:Location.t -> Location.t -> branch_loc
val has_branch_loc : branch_loc -> bool

(* Sharing key *)

val const_int : int -> structured_constant

val const_string : string -> structured_constant
(** Construct a compiler-generated semantic string constant, normalizing any
    malformed filesystem or legacy bytes to their historical JavaScript value. *)

val const_of_typed : constant -> structured_constant
val const_unit : structured_constant
val const_constructor : Variant_runtime.tag -> structured_constant
val const_shape_none : structured_constant
val const_polyvar : string -> structured_constant
val const_polyvar_name : string -> structured_constant
val const_module_alias : structured_constant
val lambda_assert_false : t
val lambda_unit : t

val is_immutable_block : tag_info -> bool

val const_some_none_depth : structured_constant -> int

val const_is_allocating : structured_constant -> bool

val const_has_identity : structured_constant -> bool

val lfunction_can_be_inlined : lfunction -> bool
(** Whether the function may give way to the code it runs: its body replacing
    a call to it, or the call it forwards to replacing the function itself. An
    async function may not, since a call to it returns a promise, and neither
    may a function with a directive, which applies only to its own body. *)

(* Constructors. [t] is private, so every term outside this module is
   built through one of these.

   Most are plain wrappers. Seven normalize as they build, and are the only
   place that normalization happens - a pass cannot bypass it by writing a
   constructor directly:

   - [prim] folds an operation whose arguments are already constants, and
     collapses a module record rebuilt field-by-field from another module
     back to that module.
   - [if_] resolves a constant condition, collapses a branch that asserts
     false, turns boolean branches into the condition or its negation.
   - [switch] and [stringswitch] pick the matching case when the scrutinee
     is constant.
   - [not_] rewrites a negated inequality into an equality.
   - [seq] drops a first operand that only allocates.
   - [apply] eta-reduces a function whose body is a single primitive call on
     its own parameters, if [lfunction_can_be_inlined] allows it.

   These fire when a term is rebuilt with new children, which in practice
   means during the optimizer's passes rather than at production: the
   frontend has no constants in operand position yet. *)

val var : Ident.t -> t

val global_module : Ident.t -> t

val const : structured_constant -> t

val may_skip_operands : primitive -> bool
(** Whether the primitive evaluates its operands after the first one only
    depending on its value, as [&&] and [||] do. Others evaluate all of them,
    left to right. *)

val apply :
  ?tailcall:Tailcall_check.t ->
  ?result_not_nested:bool ->
  t ->
  t list ->
  Location.t ->
  t

val reapply : ?result_not_nested:bool -> lambda_apply -> t -> t list -> t
(** Rebuild a call with its original location, annotation and result mark.
    [~result_not_nested:true] adds the mark. *)

val function_ :
  loc:Location.t ->
  attr:function_attribute ->
  params:Ident.t list ->
  body:t ->
  t

val let_ : let_kind -> Ident.t -> t -> t -> t

val letrec : (Ident.t * t) list -> t -> t

val prim : primitive:primitive -> args:t list -> Location.t -> t

val untagged_plan :
  lambda_switch -> (t * branch_loc) Untagged_dispatch.tree option
(** The dispatch of a switch on an untagged variant, which the code generator
    prints and constant folding evaluates *)

val switch : t -> lambda_switch -> t

val stringswitch :
  ?loc:Location.t ->
  t ->
  (string * t * branch_loc) list ->
  (t * branch_loc) option ->
  t

val staticraise : int -> t list -> t

val staticcatch : ?loc:branch_loc -> t -> int * Ident.t list -> t -> t

val try_ : t -> Ident.t -> t -> t

val try_finally : t -> t -> t

val if_ :
  ?loc:Location.t ->
  ?then_loc:branch_loc ->
  ?else_loc:branch_loc ->
  t ->
  t ->
  t ->
  t

val seq : t -> t -> t

val break : t

val continue : t

val while_ : t -> t -> t

val for_ : Ident.t -> t -> t -> direction_flag -> t -> t

val for_of : Ident.t -> t -> t -> t

val for_await_of : Ident.t -> t -> t -> t

val assign : Ident.t -> t -> t

val not_ : Location.t -> t -> t

val sequor : loc:Location.t -> t -> t -> t

val sequand : loc:Location.t -> t -> t -> t

val eq_approx : t -> t -> bool

val mk_builtin : builtin -> t list -> Location.t -> t
(** Expands the non-[Primitive] builtins, which have no IR form. *)

val lambda_module_alias : t
val name_lambda : let_kind -> t -> (Ident.t -> t) -> t

val bind : let_kind -> Ident.t -> t -> t -> t

val default_function_attribute : function_attribute
