module Instance : sig
  type file = {package: string; path: string}
  (** A JavaScript file beside the sources of a package, by its path from
      the package root, such as ["src/shapes/shapes.js"]. A path that ends
      with ["/"] or is empty names a directory. *)

  (** Where the module of a class is found *)
  type module_ =
    | Global  (** no module: the class is a global *)
    | Module of string
        (** the module at this path, written as a [@module] external imports
            it: a package such as ["three"], or a relative path in a file
            that is compiled without a package *)
    | File of file
        (** the file a relative path such as ["./shapes.js"] leads to from
            the file that declares the type, in a package *)

  type class_name = {module_: module_; path: string}
  (** Where a class's constructor is found: at [path], such as ["Date"] or
      ["Intl.Locale"], among the globals or among the exports of [module_].
      Two classes are the same class when both are equal, so a file is one
      class whichever module names it and however the path to it is
      written. *)

  (** A JavaScript class whose instances a value is recognized by, with
      [ancestors] the superclasses that are declared too, nearest first.
      Arrays are recognized by [Array.isArray] instead. *)
  type t = Array | Class of {name: class_name; ancestors: class_name list}

  val global : string -> class_name
  (** The global class at a path *)

  val file_to_string : file -> string
  (** A file with its package, such as ["shapes/src/shapes/shapes.js"] *)

  val class_name_to_string : class_name -> string
  (** The path of a global class, ["Mesh from \"three\""] for an export of a
      module, or ["Circle from \"shapes/src/shapes/shapes.js\""] for an
      export of a file of the package [shapes] *)

  val to_string : t -> string

  val of_unresolved_module : class_name -> bool
  (** Whether the class is of a relative module, as in
      [@module("./shapes.js")], in a file compiled without a package. In a
      package the class names the file the path leads to ([File]). Without one
      it keeps the path as written, which does not say which file that is, so
      two declarations with the same path may name two classes. *)

  val extends : t list -> t -> of_:t -> bool
  (** Whether the class of the first instance is a subclass of the class of
      [of_] by the chains of all these instances together. Two declarations
      of a class can state different superclasses: with the chain Alpha,
      Middle, Base of one instance and the chain Beta, Middle of another,
      Beta is a subclass of Base too. A class [of_unresolved_module] is only
      the same class in two chains that state the same superclasses after
      it. Apply it to the list once and use the result for all pairs. *)
end

type block_type =
  | NumberType  (** [int] and [float] alike *)
  | StringType
  | BigintType
  | BooleanType
  | InstanceType of Instance.t
  | SymbolType
  | FunctionType
  | ObjectType
  | UnknownType

val typeof_name : block_type -> string option
(** What [typeof] returns for values of a kind it recognizes; [None] for
    instances, which are recognized by their class, and unknown payloads. *)

val block_type_of_typeof : string -> block_type option

(** What a type declaration states about its values at run time, through
    [@notUndefined], [@instanceOf] or [@typeOf]. Each level implies the one
    before: a value recognized as a class instance or [typeof] kind is never
    [undefined]. *)
type value_shape =
  | Unstated
      (** Nothing: an abbreviation has the shape of the type it abbreviates *)
  | Never_undefined  (** [@notUndefined] *)
  | Recognized_as of block_type
      (** [@instanceOf] or [@typeOf]: a payload of this kind, with the class's
          declared superclasses *)

(** The literal value a constructor is represented by: what [@as] states, or
    the constructor's own name when it states nothing. Unlike [tag_type], this
    can never describe an inferred untagged payload shape. *)
type literal_tag =
  | String of string
  | Int of int
  | Float of string
  | BigInt of string
  | Bool of bool
  | Null
  | Undefined

val literal_value_key : literal_tag -> string
(** A key that two literals share exactly when they are the same JavaScript
    value, as [===] compares them: ints are emitted as 32-bit numbers, so
    [1], [1.0] and [4294967297] share one, while [1n] is a bigint. *)

val same_literal_value : literal_tag -> literal_tag -> bool

val literal_to_string : literal_tag -> string
(** The literal as ReScript source writes it, like ["x"], [1] or [1n]. *)

(** Information used to recognize a constructor during matching. A literal
    identifies a constant or an object's tag; a payload shape identifies a
    value represented directly by its payload. *)
type tag_type = Literal of literal_tag | Payload_shape of block_type

type tag = {name: string; literal: literal_tag}
(** A constructor's name and its runtime literal: what [@as] states, or the
    name itself *)

type tagged_block = {tag: tag; tag_name: string option}

(** An untagged payload always carries the runtime shape used for dispatch.
    Only tagged blocks have an emitted tag field. *)
type block =
  | Tagged of tagged_block
  | Untagged of {tag: tag; block_type: block_type}

type constructor_case = Constant of tag | Block of block

type configuration = {
  unboxed: bool;
      (** Whether the declaration carries [@unboxed]. This is retained even
          when the declaration has no payload constructor, where it cannot be
          recovered by inspecting constructor layouts. *)
  tag_name: string option;
      (** Custom object field containing constructor tags. This is retained
          even when the variant currently has no object constructor. *)
}

type matching_facts = {
  tag_name: string option;
  block_types: block_type list;
  literal_tags: literal_tag list;
}

type layout
type layout_ref

type constructor_reference = {variant: layout_ref; position: int}

val make_layout :
  configuration:configuration -> constructor_case array -> layout
val pending_layout : unit -> layout_ref
val complete_layout : layout_ref -> layout -> unit
val get_layout : layout_ref -> layout
val matching_facts : layout -> matching_facts
val configuration : layout -> configuration
val constructor_at : layout -> int -> constructor_case

val constructor_tag : layout -> int -> literal_tag
(** The literal of a constant constructor, or of the tag of a tagged one *)

val representation : constructor_reference -> constructor_case
val length : layout -> int
val num_constants : layout -> int
val num_blocks : layout -> int
val plain_layout : unboxed:bool -> (string * bool) list -> layout_ref
