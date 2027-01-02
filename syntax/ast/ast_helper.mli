(**************************************************************************)
(*                                                                        *)
(*                                 OCaml                                  *)
(*                                                                        *)
(*                         Alain Frisch, LexiFi                           *)
(*                                                                        *)
(*   Copyright 2012 Institut National de Recherche en Informatique et     *)
(*     en Automatique.                                                    *)
(*                                                                        *)
(*   All rights reserved.  This file is distributed under the terms of    *)
(*   the GNU Lesser General Public License version 2.1, with the          *)
(*   special exception on linking described in the file LICENSE.          *)
(*                                                                        *)
(**************************************************************************)

(** Helpers to produce Parsetree fragments *)

open Asttypes
open Parsetree

type lid = Longident.t loc
type str = string loc
type loc = Location.t
type attrs = attribute list

(** {1 Default locations} *)

(** {1 Attribute payloads} *)

(** Readers for attribute payloads. They never raise: a payload they cannot
    read, such as a template string with an invalid escape, gives [None]. *)
module Payload : sig
  val unwrap_braces : expression -> expression
  (** Ignore explicit brace wrappers around an expression. *)

  val unwrap_expression : payload -> payload
  (** Unwrap the single expression in a payload while retaining its metadata. *)

  val string_literal_of_expression :
    expression -> String_literal.string_literal option
  (** The string a string or plain template literal denotes, ignoring braces.
      [None] for other expressions and for a template with an invalid escape;
      unlike [Ast_payload], it does not raise. *)

  val constructor_tag : payload -> constructor_tag option
  (** The literal a variant-constructor [@as] payload denotes. *)
end

(** {1 Constants} *)

module Const : sig
  val string : string -> constant
  val integer : string -> constant
  val int : int -> constant
end

(** {1 Core language} *)

(** Type expressions *)
module Typ : sig
  val mk : ?loc:loc -> ?attrs:attrs -> core_type_desc -> core_type

  val any : ?loc:loc -> ?attrs:attrs -> unit -> core_type
  val var : ?loc:loc -> ?attrs:attrs -> string -> core_type

  (* n-ary arrow type; the params list must be non-empty *)
  val arrow : ?loc:loc -> ?attrs:attrs -> arg list -> core_type -> core_type
  val tuple : ?loc:loc -> ?attrs:attrs -> core_type list -> core_type
  val constr : ?loc:loc -> ?attrs:attrs -> lid -> core_type list -> core_type
  val object_ :
    ?loc:loc -> ?attrs:attrs -> object_field list -> closed_flag -> core_type
  val alias : ?loc:loc -> ?attrs:attrs -> core_type -> string -> core_type
  val variant :
    ?loc:loc ->
    ?attrs:attrs ->
    row_field list ->
    closed_flag ->
    String_literal.string_literal list option ->
    core_type
  val poly : loc:loc -> ?attrs:attrs -> str list -> core_type -> core_type
  val package :
    ?loc:loc -> ?attrs:attrs -> lid -> (lid * core_type) list -> core_type
  val extension : ?loc:loc -> ?attrs:attrs -> extension -> core_type

  val force_poly : core_type -> core_type
end

(** Patterns *)
module Pat : sig
  val mk : ?loc:loc -> ?attrs:attrs -> pattern_desc -> pattern

  val any : ?loc:loc -> ?attrs:attrs -> unit -> pattern
  val var : ?loc:loc -> ?attrs:attrs -> str -> pattern
  val alias : ?loc:loc -> ?attrs:attrs -> pattern -> str -> pattern
  val constant : ?loc:loc -> ?attrs:attrs -> constant -> pattern
  val interval : ?loc:loc -> ?attrs:attrs -> constant -> constant -> pattern
  val tuple : ?loc:loc -> ?attrs:attrs -> pattern list -> pattern

  (* Argument lists carry their own locations. Generated nodes must supply
     an explicit fallback location; see the parsetree location contract. *)
  val construct :
    ?loc:loc -> ?attrs:attrs -> lid -> pattern list Location.loc -> pattern
  val variant :
    ?loc:loc ->
    ?attrs:attrs ->
    String_literal.string_literal ->
    pattern list Location.loc ->
    pattern
  val record :
    ?loc:loc ->
    ?attrs:attrs ->
    ?rest:record_pat_rest ->
    pattern record_element list ->
    closed_flag ->
    pattern
  val dict : ?loc:loc -> ?attrs:attrs -> dict_pattern_entry list -> pattern
  val array : ?loc:loc -> ?attrs:attrs -> pattern list -> pattern
  val or_ : ?loc:loc -> ?attrs:attrs -> pattern -> pattern -> pattern
  val constraint_ : ?loc:loc -> ?attrs:attrs -> pattern -> core_type -> pattern
  val type_ : ?loc:loc -> ?attrs:attrs -> lid -> pattern
  val variant_spread : ?loc:loc -> ?attrs:attrs -> lid -> pattern
  val unpack : ?loc:loc -> ?attrs:attrs -> str -> pattern
  val exception_ : ?loc:loc -> ?attrs:attrs -> pattern -> pattern
  val extension : ?loc:loc -> ?attrs:attrs -> extension -> pattern
end

(** Expressions *)
module Exp : sig
  val mk : ?loc:loc -> ?attrs:attrs -> expression_desc -> expression

  val braces : ?attrs:attrs -> braces_loc:loc -> expression -> expression
  val ident : ?loc:loc -> ?attrs:attrs -> lid -> expression
  val constant : ?loc:loc -> ?attrs:attrs -> constant -> expression
  val let_ :
    ?loc:loc ->
    ?attrs:attrs ->
    rec_flag ->
    value_binding list ->
    expression ->
    expression
  val fun_ :
    ?loc:loc ->
    ?attrs:attrs ->
    ?async:bool ->
    ?newtypes:(str * attrs) list ->
    fun_param list ->
    expression ->
    expression

  val fun_param : ?attrs:attrs -> arg_label -> pattern -> fun_param
  val apply :
    ?loc:loc ->
    ?attrs:attrs ->
    ?partial:bool ->
    ?transformed_jsx:bool ->
    expression ->
    (arg_label * expression) list ->
    expression
  val match_ : ?loc:loc -> ?attrs:attrs -> expression -> case list -> expression
  val try_ :
    ?loc:loc ->
    ?attrs:attrs ->
    ?finally:expression ->
    expression ->
    case list ->
    expression
  val tuple : ?loc:loc -> ?attrs:attrs -> expression list -> expression
  val construct :
    ?loc:loc ->
    ?attrs:attrs ->
    lid ->
    expression list Location.loc ->
    expression
  val variant :
    ?loc:loc ->
    ?attrs:attrs ->
    String_literal.string_literal ->
    expression list Location.loc ->
    expression
  val record :
    ?loc:loc ->
    ?attrs:attrs ->
    expression record_element list ->
    expression option ->
    expression
  val field : ?loc:loc -> ?attrs:attrs -> expression -> lid -> expression
  val setfield :
    ?loc:loc -> ?attrs:attrs -> expression -> lid -> expression -> expression
  val array : ?loc:loc -> ?attrs:attrs -> expression list -> expression
  val dict : ?loc:loc -> ?attrs:attrs -> dict_entry list -> expression
  val spread :
    ?loc:loc -> ?attrs:attrs -> spread_kind -> spread_element list -> expression
  val ifthenelse :
    ?loc:loc ->
    ?attrs:attrs ->
    expression ->
    expression ->
    expression option ->
    expression
  val ternary :
    ?loc:loc ->
    ?attrs:attrs ->
    expression ->
    expression ->
    expression ->
    expression
  val sequence :
    ?loc:loc -> ?attrs:attrs -> expression -> expression -> expression
  val break : ?loc:loc -> ?attrs:attrs -> unit -> expression
  val continue : ?loc:loc -> ?attrs:attrs -> unit -> expression
  val while_ :
    ?loc:loc -> ?attrs:attrs -> expression -> expression -> expression
  val for_ :
    ?loc:loc ->
    ?attrs:attrs ->
    pattern ->
    expression ->
    expression ->
    direction_flag ->
    expression ->
    expression
  val for_of :
    ?loc:loc ->
    ?attrs:attrs ->
    pattern ->
    expression ->
    expression ->
    expression
  val for_await_of :
    ?loc:loc ->
    ?attrs:attrs ->
    pattern ->
    expression ->
    expression ->
    expression
  val coerce : ?loc:loc -> ?attrs:attrs -> expression -> core_type -> expression
  val constraint_ :
    ?loc:loc -> ?attrs:attrs -> expression -> core_type -> expression
  val placeholder_apply :
    ?loc:loc ->
    ?attrs:attrs ->
    ?partial:bool ->
    expression ->
    (arg_label * placeholder_arg) list ->
    expression

  val array_get :
    ?loc:loc ->
    ?attrs:attrs ->
    brackets_loc:loc ->
    expression ->
    expression ->
    expression

  val array_set :
    ?loc:loc ->
    ?attrs:attrs ->
    brackets_loc:loc ->
    expression ->
    expression ->
    expression ->
    expression

  val object_get :
    ?loc:loc ->
    ?attrs:attrs ->
    expression ->
    String_literal.string_literal Location.loc ->
    expression

  val object_set :
    ?loc:loc ->
    ?attrs:attrs ->
    expression ->
    String_literal.string_literal Location.loc ->
    expression ->
    expression

  val object_literal :
    ?loc:loc ->
    ?attrs:attrs ->
    (String_literal.string_literal Location.loc * expression) list ->
    expression

  val regexp : ?loc:loc -> ?attrs:attrs -> string -> string -> expression

  val template :
    ?loc:loc -> ?attrs:attrs -> str list -> expression list -> expression
  val letmodule :
    ?loc:loc -> ?attrs:attrs -> str -> module_expr -> expression -> expression
  val letexception :
    ?loc:loc ->
    ?attrs:attrs ->
    extension_constructor ->
    expression ->
    expression
  val assert_ : ?loc:loc -> ?attrs:attrs -> expression -> expression
  val pack : ?loc:loc -> ?attrs:attrs -> module_expr -> expression
  val open_ :
    ?loc:loc -> ?attrs:attrs -> override_flag -> lid -> expression -> expression
  val extension : ?loc:loc -> ?attrs:attrs -> extension -> expression
  val raw :
    ?loc:loc ->
    ?attrs:attrs ->
    name_loc:loc ->
    raw_kind ->
    raw_source ->
    expression
  val todo :
    ?loc:loc -> ?attrs:attrs -> name_loc:loc -> expression option -> expression
  val tagged_template :
    ?loc:loc ->
    ?attrs:attrs ->
    expression ->
    str list ->
    expression list ->
    expression
  val jsx_fragment :
    ?loc:loc ->
    ?attrs:attrs ->
    Lexing.position ->
    Parsetree.jsx_children ->
    Lexing.position ->
    expression
  val jsx_unary_element :
    ?loc:loc ->
    ?attrs:attrs ->
    Parsetree.jsx_tag_name Location.loc ->
    Parsetree.jsx_props ->
    expression
  val jsx_container_element :
    ?loc:loc ->
    ?attrs:attrs ->
    Parsetree.jsx_tag_name Location.loc ->
    Parsetree.jsx_props ->
    Lexing.position ->
    Parsetree.jsx_children ->
    Parsetree.jsx_closing_container_tag option ->
    expression

  val case :
    ?bar:Lexing.position -> pattern -> ?guard:expression -> expression -> case
  val await : ?loc:loc -> ?attrs:attrs -> expression -> expression

  val make_list_expression :
    Location.t -> expression list -> expression option -> expression
end

(** JSX component annotations *)
module Jsx_component : sig
  val of_attribute : attribute -> jsx_component option
  (** The component an attribute such as [@react.component] denotes, if its
      payload is one the JSX transform understands. *)
end

(** Value declarations *)
module Val : sig
  val mk :
    ?loc:loc ->
    ?attrs:attrs ->
    ?prim:string ->
    str ->
    core_type ->
    value_description
  (** A [@react.component] annotation in [attrs] is taken out and becomes
      [pval_jsx_component]. *)

  val description_attributes : value_description -> attrs
  (** The attributes as written, with the [@react.component] annotation put
      back. For printers, which must reproduce the source. *)
end

(** Type declarations *)
module Type : sig
  val mk :
    ?loc:loc ->
    ?attrs:attrs ->
    ?params:(core_type * variance) list ->
    ?cstrs:(core_type * core_type * loc) list ->
    ?kind:type_kind ->
    ?priv:private_flag ->
    ?manifest:core_type ->
    ?origin:type_declaration_origin ->
    str ->
    type_declaration

  val declaration_attributes : type_declaration -> attributes
  (** Restore the inline-record marker for the frozen v0 PPX tree. *)

  val constructor :
    ?loc:loc ->
    ?attrs:attrs ->
    ?args:constructor_arguments ->
    ?res:core_type ->
    str ->
    constructor_declaration
  (** A valid first [@as] in [attrs] is taken out and becomes the runtime tag. *)

  val constructor_attributes : constructor_declaration -> attrs
  (** The attributes as written, with the constructor [@as] put back. *)

  val field :
    ?loc:loc ->
    ?attrs:attrs ->
    ?mut:mutable_flag ->
    ?optional:bool ->
    str ->
    core_type ->
    label_declaration
  (** [@as("x")] in [attrs] is taken out and becomes the runtime name. *)

  val field_attributes : label_declaration -> attrs
  (** The attributes as written, with the [@as] taken out by [field] put back.
      For printers, which must reproduce the source. *)
end

(** Type extensions *)
module Te : sig
  val mk :
    ?attrs:attrs ->
    ?params:(core_type * variance) list ->
    ?priv:private_flag ->
    lid ->
    extension_constructor list ->
    type_extension

  val constructor :
    ?loc:loc ->
    ?attrs:attrs ->
    str ->
    extension_constructor_kind ->
    extension_constructor
end

module Jsx : sig
  val string_of_jsx_tag_name : Parsetree.jsx_tag_name -> string
  val longident_of_jsx_tag_name : Parsetree.jsx_tag_name -> Longident.t
end

(** {1 Module language} *)

(** Module type expressions *)
module Mty : sig
  val mk : ?loc:loc -> ?attrs:attrs -> module_type_desc -> module_type

  val ident : ?loc:loc -> ?attrs:attrs -> lid -> module_type
  val alias : ?loc:loc -> ?attrs:attrs -> lid -> module_type
  val signature : ?loc:loc -> ?attrs:attrs -> signature -> module_type
  val functor_ :
    ?loc:loc ->
    ?attrs:attrs ->
    str ->
    module_type option ->
    module_type ->
    module_type
  val with_ :
    ?loc:loc ->
    ?attrs:attrs ->
    module_type ->
    with_constraint list ->
    module_type
  val typeof_ : ?loc:loc -> ?attrs:attrs -> module_expr -> module_type
  val extension : ?loc:loc -> ?attrs:attrs -> extension -> module_type
end

(** Module expressions *)
module Mod : sig
  val mk : ?loc:loc -> ?attrs:attrs -> module_expr_desc -> module_expr
  [@@live]
  (** The builder the others specialize, as in every module of this file. *)

  val ident : ?loc:loc -> ?attrs:attrs -> lid -> module_expr
  val structure : ?loc:loc -> ?attrs:attrs -> structure -> module_expr
  val functor_ :
    ?loc:loc ->
    ?attrs:attrs ->
    str ->
    module_type option ->
    module_expr ->
    module_expr
  val apply :
    ?loc:loc -> ?attrs:attrs -> module_expr -> module_expr -> module_expr
  val constraint_ :
    ?loc:loc -> ?attrs:attrs -> module_expr -> module_type -> module_expr
  val unpack : ?loc:loc -> ?attrs:attrs -> expression -> module_expr
  val extension : ?loc:loc -> ?attrs:attrs -> extension -> module_expr
  val await : ?loc:loc -> ?attrs:attrs -> module_expr -> module_expr
end

(** Signature items *)
module Sig : sig
  val mk : ?loc:loc -> signature_item_desc -> signature_item

  val value : ?loc:loc -> value_description -> signature_item
  val type_ : ?loc:loc -> rec_flag -> type_declaration list -> signature_item
  val type_extension : ?loc:loc -> type_extension -> signature_item
  val exception_ : ?loc:loc -> extension_constructor -> signature_item
  val module_ : ?loc:loc -> module_declaration -> signature_item
  val rec_module : ?loc:loc -> module_declaration list -> signature_item
  val modtype : ?loc:loc -> module_type_declaration -> signature_item
  val open_ : ?loc:loc -> open_description -> signature_item
  val include_ : ?loc:loc -> include_description -> signature_item
  val extension : ?loc:loc -> ?attrs:attrs -> extension -> signature_item
  val attribute : ?loc:loc -> attribute -> signature_item
end

(** Structure items *)
module Str : sig
  val mk : ?loc:loc -> structure_item_desc -> structure_item

  val eval : ?loc:loc -> ?attrs:attributes -> expression -> structure_item
  val value : ?loc:loc -> rec_flag -> value_binding list -> structure_item
  val primitive : ?loc:loc -> value_description -> structure_item
  val type_ : ?loc:loc -> rec_flag -> type_declaration list -> structure_item
  val type_extension : ?loc:loc -> type_extension -> structure_item
  val exception_ : ?loc:loc -> extension_constructor -> structure_item
  val module_ : ?loc:loc -> module_binding -> structure_item
  val rec_module : ?loc:loc -> module_binding list -> structure_item
  val modtype : ?loc:loc -> module_type_declaration -> structure_item
  val open_ : ?loc:loc -> open_description -> structure_item
  val include_ : ?loc:loc -> include_declaration -> structure_item
  val extension : ?loc:loc -> ?attrs:attrs -> extension -> structure_item
  val raw :
    ?loc:loc -> ?attrs:attrs -> name_loc:loc -> raw_source -> structure_item
  val attribute : ?loc:loc -> attribute -> structure_item
end

(** Module declarations *)
module Md : sig
  val mk : ?loc:loc -> ?attrs:attrs -> str -> module_type -> module_declaration
end

(** Module type declarations *)
module Mtd : sig
  val mk :
    ?loc:loc ->
    ?attrs:attrs ->
    ?typ:module_type ->
    str ->
    module_type_declaration
end

(** Module bindings *)
module Mb : sig
  val mk : ?loc:loc -> ?attrs:attrs -> str -> module_expr -> module_binding
end

(** Opens *)
module Opn : sig
  val mk :
    ?loc:loc ->
    ?attrs:attrs ->
    ?override:override_flag ->
    lid ->
    open_description
end

(** Includes *)
module Incl : sig
  val mk : ?loc:loc -> ?attrs:attrs -> 'a -> 'a include_infos
end

(** Value bindings *)
module Vb : sig
  val mk :
    ?loc:loc ->
    ?attrs:attrs ->
    ?constraint_:value_constraint ->
    pattern ->
    expression ->
    value_binding
  (** A [@react.component] annotation in [attrs] is taken out and becomes
      [pvb_jsx_component]. *)

  val binding_attributes : value_binding -> attrs
  (** The attributes as written, with the [@react.component] annotation put
      back. For printers, which must reproduce the source. *)
end
