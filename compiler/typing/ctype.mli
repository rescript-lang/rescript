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

(* Operations on core types *)

open Asttypes
open Types

type subtype_context =
  | Generic of {error_code: string}
      (** A generic subtype error, intended to be extended to be handled later. *)
  | Coercion_target_variant_not_unboxed of {
      variant_name: Path.t;
      primitive: Path.t;
    }
      (** Coercing a primitive to a variant that has a catch-all case for it,
          but is not unboxed. *)
  | Coercion_target_variant_does_not_cover_type of {
      variant_name: Path.t;
      primitive: Path.t;
      unboxed: bool;
    }
      (** Coercing a primitive to a variant that does not have a catch-all case. *)
  | Coercion_with_bool_or_unit of {typename: Path.t}
      (** Coercing [bool] or [unit] to or from another type. *)
  | Coercion_from_unknown  (** Coercing [unknown] to another type. *)
  | Coercion_to_unknown  (** Coercing another type to [unknown]. *)
  | Variant_constructor_runtime_representation_mismatch of {
      variant_name: Path.t;
      issues: Variant_coercion.variant_runtime_representation_issue list;
    }
      (** A variant constructor's runtime representation does not match the target variant. *)
  | Variant_constructor_tag_mismatch of {
      left_variant_name: Path.t;
      right_variant_name: Path.t;
      constructor_name: string;
      left_tag: Variant_runtime.literal_tag;
      right_tag: Variant_runtime.literal_tag;
    }  (** A constructor has different runtime tags in the two variants. *)
  | Variant_constructor_payload_mismatch of {
      left_variant_name: Path.t;
      right_variant_name: Path.t;
      constructor_name: string;
      payloads: (type_expr list * type_expr list) option;
    }
      (** A constructor's payload does not coerce to its payload in the other
          variant. [payloads] are both payloads when they are tuples. *)
  | Variant_configurations_mismatch of {
      left_variant_name: Path.t;
      right_variant_name: Path.t;
      issue: Variant_coercion.variant_configuration_issue;
    }  (** Variants are configured differently. *)
  | Different_type_kinds of {
      left_typename: Path.t;
      right_typename: Path.t;
      left_type_kind: type_kind;
      right_type_kind: type_kind;
    }  (** The types are of different kinds. *)
  | Record_fields_mismatch of {
      left_record_name: Path.t;
      right_record_name: Path.t;
      issues: Record_coercion.record_field_subtype_violation list;
    }  (** Records have fields that are not compatible. *)
  | Coercion_into_private_type of {typename: Path.t}
      (** The target is a private record or variant, whose values only its own
          module can build. *)
  | Class_not_stated of {
      source: Path.t;
      source_class: Variant_runtime.Instance.class_name;
      source_ancestors: Variant_runtime.Instance.class_name list;
      target: Path.t;
      target_class: Variant_runtime.Instance.class_name;
      target_ancestors: Variant_runtime.Instance.class_name list;
      missing: Variant_runtime.Instance.class_name list;
    }
      (** Both types are class types ([@instanceOf]), and [missing], nonempty,
          lists the classes [target] states (its class and its declared
          superclasses, nearest first) that [source] does not. *)
  | Class_of_relative_module of {
      target: Path.t;
      class_name: Variant_runtime.Instance.class_name;
    }
      (** Both types are class types, and [target] states [class_name], a class
          of a module path relative to the file that declares it. Another
          declaration is not known to state that class, also with the same
          path. *)
  | Record_array_mismatch of {
      array_record_name: Path.t;
      object_record_name: Path.t;
    }
      (** One record is represented as a JavaScript array, the other as an
          object. *)

type type_pairs = (type_expr * type_expr) list
exception Unify of type_pairs
exception Subtype of type_pairs * type_pairs * subtype_context option
exception Cannot_expand
exception Cannot_apply

val init_def : int -> unit
(* Set the initial variable level *)

val begin_def : unit -> unit
(* Raise the variable level by one at the beginning of a definition. *)

val end_def : unit -> unit
(* Lower the variable level by one at the end of a definition *)

val reset_global_level : unit -> unit
(* Reset the global level before typing an expression *)

val increase_global_level : unit -> int
val restore_global_level : int -> unit
(* This pair of functions is only used in Typetexp *)

type levels = {
  current_level: int;
  nongen_level: int;
  global_level: int;
  saved_level: (int * int) list;
}
val save_levels : unit -> levels
val set_levels : levels -> unit

val newty : type_desc -> type_expr
val newvar : ?name:string -> unit -> type_expr
val newvar2 : ?name:string -> int -> type_expr
(* Return a fresh variable *)

val new_global_var : ?name:string -> unit -> type_expr
(* Return a fresh variable, bound at toplevel
   (as type variables ['a] in type constraints). *)

val newobj : type_expr -> type_expr
val newconstr : Path.t -> type_expr list -> type_expr
val none : type_expr
(* A dummy type expression *)

val repr : type_expr -> type_expr
(* Return the canonical representative of a type. *)

val object_fields : type_expr -> type_expr

type field_info = {
  f_name: string;
  f_mut: field_mutability ref;
      (* the field's cell as stored; read the class value with
         [Btype.mutability_repr] *)
  f_typ: type_expr;
}

type fields = field_info list

val flatten_fields : type_expr -> fields * type_expr

(* Transform a field type into a sorted list of field infos *)
val associate_fields :
  fields -> fields -> (field_info * field_info) list * fields * fields

val object_row_is_structurally_open : type_expr -> bool
(** Whether an object row is structurally open: its terminator is a [Tvar],
    [Tunivar], or [Tconstr], rather than [Tnil]. This does not imply that the
    row can be strengthened. Row-strengthening operations that add a field or
    promote field mutability require a [Tvar] terminator. *)

val lid_of_path : Path.t -> Longident.t

val merge_row_fields :
  (label * row_field) list ->
  (label * row_field) list ->
  (label * row_field) list
  * (label * row_field) list
  * (label * row_field * row_field) list
val filter_row_fields :
  bool -> (label * row_field) list -> (label * row_field) list

val generalize : type_expr -> unit
(* Generalize in-place the given type *)

val generalize_expansive : Env.t -> type_expr -> unit
(* Generalize the covariant part of a type, making
   contravariant branches non-generalizable *)

val generalize_structure : type_expr -> unit
(** Generalize eligible structural nodes, but lower their variables to
    [current_level] instead of generalizing the variables. *)

val correct_levels : type_expr -> type_expr
(* Returns a copy with decreasing levels *)

val instance : ?partial:bool -> Env.t -> type_expr -> type_expr
(** Instantiate a type scheme in a fresh copy session.

    Without [partial], generic nodes are copied and non-generic nodes are
    shared. With [partial], non-generic subterms without free universal
    variables are replaced by fresh variables: at [current_level] when false,
    or at the original subterm's level when true. Structured subterms with free
    universal variables are copied. Copies belonging to local GADT constraints
    are recorded in [env], but that recording does not select additional nodes
    for copying. *)

val instance_def : type_expr -> type_expr
(* use defaults *)

val instance_list : Env.t -> type_expr list -> type_expr list
(* Take an instance of a list of type schemes *)

val instance_constructor :
  ?in_pattern:Env.t ref * int ->
  constructor_description ->
  type_expr list * type_expr
(* Same, for a constructor *)

val existential_constructor : Ident.t -> string option
(* The constructor that binds this existential type, created by
   [instance_constructor] in the current request *)

val instance_parameterized_type :
  ?keep_names:bool -> type_expr list -> type_expr -> type_expr list * type_expr
val instance_declaration : type_declaration -> type_declaration

val instance_poly :
  ?keep_names:bool ->
  fixed:bool ->
  type_expr list ->
  type_expr ->
  type_expr list * type_expr
(** [instance_poly ~fixed univars body] replaces the universal variables of a
    [Tpoly(body, univars)] scheme with fresh variables and returns those
    variables with the copied body.

    [fixed] controls how fixed polymorphic-variant rows are copied; when true,
    the copied rows remain closed to extension. It does not by itself select
    scheme introduction or elimination. A type-checking caller introducing a
    value at the scheme must separately verify generality. Callers in Typecore
    do this with the local [check_univars] operation. *)

val instance_label :
  bool -> label_description -> type_expr list * type_expr * type_expr
(** Instantiate a record label's argument and result types. The Boolean is the
    [fixed] argument passed to [instance_poly] when the argument is a
    polymorphic scheme. *)

val expand_head_once : Env.t -> type_expr -> type_expr
val expand_head : Env.t -> type_expr -> type_expr
val try_expand_once_opt : Env.t -> type_expr -> type_expr

val expand_head_opt : Env.t -> type_expr -> type_expr
(** The compiler's own version of [expand_head] necessary for type-based
    optimisations. *)

val extract_concrete_typedecl :
  Env.t -> type_expr -> Path.t * Path.t * type_declaration
(* Return the original path of the types, and the first concrete
   type declaration found expanding it.
   Raise [Not_found] if none appears or not a type constructor. *)

val enforce_constraints : Env.t -> type_expr -> unit

val unify : Env.t -> type_expr -> type_expr -> unit
(* Unify the two types given. Raise [Unify] if not possible. *)

val unify_gadt :
  newtype_level:int -> Env.t ref -> type_expr -> type_expr -> unit
(* Unify the two types given and update the environment with the
   local constraints. Raise [Unify] if not possible. *)

val unify_var : Env.t -> type_expr -> type_expr -> unit
(* Same as [unify], but allow free univars when first type
   is a variable. *)

val with_passive_variants : ('a -> 'b) -> 'a -> 'b
(* Call [f] in passive_variants mode, for exhaustiveness check. *)

val filter_arrow_n :
  env:Env.t -> type_expr -> arg_label list -> type_expr list * type_expr
(* A special case of unification: unify with an n-ary arrow taking
   parameters with the given labels; return parameter and result types. *)

val filter_method : Env.t -> string -> type_expr -> type_expr
(** Constrain a type to have the named readable object field and return the
    field's stored type. If lookup reaches a [Tvar] row terminator, a missing
    field extends that inferred row as [Immutable]. A row ending in [Tunivar],
    [Tconstr], or [Tnil] cannot acquire a missing field. A non-object type which
    cannot be constrained to an object also raises [Unify]. *)

type object_field_write_error = Owrite_missing | Owrite_not_mutable

val filter_object_field_for_write :
  Env.t -> string -> type_expr -> (type_expr, object_field_write_error) Result.t
(** Constrain a type for assignment to the named object field.

    A mutable field returns its stored type. When the object row ends in a
    [Tvar], an immutable field is promoted without changing its type, and a
    missing field is added as mutable. [Tunivar] and private-row [Tconstr]
    terminators are structurally open but cannot be strengthened. With either
    of those terminators, or with [Tnil], an immutable field returns
    [Owrite_not_mutable] and a missing field returns [Owrite_missing]. *)

val occur_in : Env.t -> type_expr -> type_expr -> bool
val deep_occur : type_expr -> type_expr -> bool
val moregeneral : Env.t -> bool -> type_expr -> type_expr -> bool
(* Check if the first type scheme is more general than the second. *)

(* "Rigidify" a type and return its type variable *)

(* Check those types are all distinct type variables *)

val matches : Env.t -> type_expr -> type_expr -> bool
(* Same as [moregeneral false], implemented using the two above
   functions and backtracking. Ignore levels *)

val equal : Env.t -> bool -> type_expr list -> type_expr list -> bool
(* [equal env [x1...xn] tau [y1...yn] sigma]
   checks whether the parameterized types
   [/\x1.../\xn.tau] and [/\y1.../\yn.sigma] are equivalent. *)

val enlarge_type : Env.t -> type_expr -> type_expr * bool
(** Build a supertype approximation used by the first coercion-checking path.
    The result may share unchanged nodes with its input. Changed object fields
    have independent mutability cells so trial unification cannot change the
    input. The flag reports that a more complex coercion may do better. *)

val subtype : Env.t -> type_expr -> type_expr -> unit -> unit
(** [subtype env t1 t2] checks that [t1] is a subtype of [t2] and returns a
    function which enforces the type-variable equality constraints accumulated
    during traversal. Callers can bind variables to their actual types before
    invoking the returned function. Specialized cases may perform speculative
    unification while constructing the constraints. *)

val equal_up_to_class_declarations : Env.t -> type_expr -> type_expr -> bool
(** Whether two types are equal up to class types ([@instanceOf]) that state
    the same classes, so that one is accepted for the other in any position.
    When the answer is no, the types are left as they were. *)

val coerces_between_class_declarations : Env.t -> type_expr -> type_expr -> bool
(** Whether an expression of the first type is accepted where the second is
    expected, as if [:>] were written, at a site that declares the type it
    expects: both are class types ([@instanceOf]) and the first coerces to the
    second, or [equal_up_to_class_declarations] holds. When the answer is no,
    the types are left as they were. *)

val nondep_type : Env.t -> Ident.t -> type_expr -> type_expr
(* Return a type equivalent to the given type but without
   references to the given module identifier. Raise [Not_found]
   if no such type exists. *)

val nondep_type_decl :
  Env.t -> Ident.t -> Ident.t -> bool -> type_declaration -> type_declaration
(* Same for type declarations. *)

val nondep_extension_constructor :
  Env.t -> Ident.t -> extension_constructor -> extension_constructor

(* Same for extension constructor *)
val cyclic_abbrev : Env.t -> Ident.t -> type_expr -> bool
val normalize_type : Env.t -> type_expr -> unit

val closed_schema : Env.t -> type_expr -> bool
(* Check whether the given type scheme contains no non-generic
   type variables *)

val free_variables : type_expr -> type_expr list

val closed_type_decl : type_declaration -> type_expr option
val closed_extension_constructor : extension_constructor -> type_expr option
val unalias : type_expr -> type_expr
(* Return the arity (as for curried functions) of the given type. *)

val get_current_level : unit -> int
val wrap_trace_gadt_instances : Env.t -> ('a -> 'b) -> 'a -> 'b
val reset_reified_var_counter : unit -> unit

val maybe_pointer_type : Env.t -> type_expr -> bool
(* True if type is possibly pointer, false if definitely not a pointer *)

(* Stubs *)
val package_subtype :
  (Env.t ->
  Path.t ->
  Longident.t list ->
  type_expr list ->
  Path.t ->
  Longident.t list ->
  type_expr list ->
  bool)
  ref

val get_arity : Env.t -> type_expr -> int option

module For_test : sig
  val previous_env_is_empty : unit -> bool
  (** The environment of the last expansion on this domain is still the
      initial empty one. *)
end

val get_unboxed_type_representation : Env.t -> type_expr -> type_expr option
(** The type an [@unboxed] wrapper is represented by, through any number of
    wrappers *)
