(* The runtime representation of variants: plain data describing how each
   constructor is laid out in JavaScript and how a whole variant is
   dispatched on. This module sits below [Types] so the canonical layout can
   be stored on type declarations; [Variant_layout] derives the layout of
   each declaration. *)

module Instance = struct
  type file = {package: string; path: string}

  type module_ = Global | Module of string | File of file

  type class_name = {module_: module_; path: string}

  type t = Array | Class of {name: class_name; ancestors: class_name list}

  let global path = {module_ = Global; path}

  let file_to_string {package; path} = package ^ "/" ^ path

  let class_name_to_string {module_; path} =
    let from_module module_ =
      Printf.sprintf "%s from \"%s\"" path
        (String_literal.encode_js_string module_)
    in
    match module_ with
    | Global -> path
    | Module module_ -> from_module module_
    | File file -> from_module (file_to_string file)

  let to_string = function
    | Array -> "Array"
    | Class {name} -> class_name_to_string name

  let of_unresolved_module {module_} =
    match module_ with
    | Module module_ -> External_ffi_types.is_package_relative_path module_
    | Global | File _ -> false

  (* A class of a chain as a node of the graph [extends] builds: the class
     itself, or for a class [of_unresolved_module] the class with the
     superclasses the chain states after it. The same path can name two
     classes there, so it is the declaration that identifies the class, and
     every chain through a declaration states the declaration's
     superclasses after its class. Two declarations that state the same
     superclasses become one node, which links to what each of them links
     to, so it closes no cycle. *)
  let node name rest =
    if of_unresolved_module name then (name, rest) else (name, [])

  (* Each class of the chain with the next one, its superclass: for Input with
     ancestors Element and Node, (Input, Element) and (Element, Node) *)
  let links = function
    | Array -> []
    | Class {name; ancestors} ->
      let rec link sub = function
        | [] -> []
        | super :: rest ->
          let super = node super rest in
          (sub, super) :: link super rest
      in
      link (node name ancestors) ancestors

  let extends instances =
    let direct = Hashtbl.create 16 and reached = Hashtbl.create 16 in
    List.iter
      (fun (sub, super) -> Hashtbl.add direct sub super)
      (List.sort_uniq compare (List.concat_map links instances));
    (* The superclasses of a class are looked up for many pairs, so they are
       computed once *)
    let superclasses name =
      match Hashtbl.find_opt reached name with
      | Some found -> found
      | None ->
        let found = Hashtbl.create 8 in
        let rec visit name =
          List.iter
            (fun super ->
              if not (Hashtbl.mem found super) then (
                Hashtbl.replace found super ();
                visit super))
            (Hashtbl.find_all direct name)
        in
        visit name;
        Hashtbl.replace reached name found;
        found
    in
    let node_of = function
      | Array -> None
      | Class {name; ancestors} -> Some (node name ancestors)
    in
    fun sub ~of_ ->
      match (node_of sub, node_of of_) with
      | Some sub, Some super -> Hashtbl.mem (superclasses sub) super
      | (Some _ | None), _ -> false
end

(* Type of the runtime representation of an untagged block (case with payload) *)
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

(* The payload kinds recognized by [typeof], with the name it returns *)
let typeof_kinds =
  [
    (StringType, "string");
    (NumberType, "number");
    (BigintType, "bigint");
    (BooleanType, "boolean");
    (SymbolType, "symbol");
    (FunctionType, "function");
    (ObjectType, "object");
  ]

let typeof_name block_type = List.assoc_opt block_type typeof_kinds

let block_type_of_typeof name =
  List.find_map
    (fun (block_type, kind) -> if kind = name then Some block_type else None)
    typeof_kinds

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

(* The literal value a constructor is represented by: what [@as] states, or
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

(* [-0.] and [0.] are equal for [===]; [%h] is exact for every other number *)
let number_key x = "number:" ^ if x = 0. then "0" else Printf.sprintf "%h" x

let literal_value_key = function
  | Int i -> number_key (Int32.to_float (Int32.of_int i))
  | Float f -> (
    match float_of_string_opt f with
    | Some x -> number_key x
    | None -> "number:" ^ f)
  | BigInt i ->
    let positive, digits = Bigint_utils.parse_bigint i in
    "bigint:" ^ Bigint_utils.to_string (positive || digits = "0") digits
  | Bool b -> if b then "true" else "false"
  | Null -> "null"
  | Undefined -> "undefined"
  | String s -> "string:" ^ s

let same_literal_value a b = literal_value_key a = literal_value_key b

let literal_to_string = function
  | String s -> "\"" ^ s ^ "\""
  | Int i -> string_of_int i
  | Float f -> f
  | BigInt b -> b ^ "n"
  | Bool b -> string_of_bool b
  | Null -> "null"
  | Undefined -> "undefined"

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

type configuration = {unboxed: bool; tag_name: string option}

type matching_facts = {
  tag_name: string option;
      (** Custom object field containing constructor tags. [None] means the
          standard [TAG] field. *)
  block_types: block_type list;
      (** Runtime shapes of constructors represented directly by their
          payload, in declaration order. Tagged object constructors do not
          appear here. *)
  literal_tags: literal_tag list;
      (** Runtime values of all nullary constructors. In an untagged variant
          these may overlap the values of a payload constructor, as in
          [@as("a") A | S(string)]. Literals are always tested first, so the
          payload constructor only receives values that are not literals, and
          [S("a")] matches as [A]: constructor identity is not observable at
          runtime for such values. *)
}
(** Declaration-level facts needed when lowering a constructor match. This is
    not an occurrence-specific matching plan: it contains no arms, actions,
    default, guard, or exhaustiveness information. *)

type layout = {
  unboxed: bool;
  constructors: constructor_case array;
  matching_facts: matching_facts;
}
(** Completed, immutable runtime representation of a variant declaration.
    Constructor cases are kept in source order and [matching_facts] is computed
    once from those cases. *)

type layout_state = Pending | Complete of layout

type layout_ref = layout_state ref
(** Stable forward reference used while translating a recursive declaration.
    It is completed exactly once, after the whole recursive group is available
    in the environment. *)

type constructor_reference = {variant: layout_ref; position: int}
(** Stable, constant-time reference from a constructor description to its
    entry in the declaring variant. *)

let get_layout layout_ref =
  match !layout_ref with
  | Complete layout -> layout
  | Pending ->
    failwith
      "Variant_runtime.get_layout: layout accessed before type declaration was \
       complete"

let constructor_at (layout : layout) position = layout.constructors.(position)

let constructor_tag layout position =
  match constructor_at layout position with
  | Constant tag -> tag.literal
  | Block (Tagged {tag} | Untagged {tag}) -> tag.literal

let representation ({variant; position} : constructor_reference) =
  constructor_at (get_layout variant) position

let length (layout : layout) = Array.length layout.constructors

let num_constants (layout : layout) =
  Array.fold_left
    (fun n case ->
      match case with
      | Constant _ -> n + 1
      | Block _ -> n)
    0 layout.constructors

let num_blocks (layout : layout) =
  Array.fold_left
    (fun n case ->
      match case with
      | Block _ -> n + 1
      | Constant _ -> n)
    0 layout.constructors

let compute_matching_facts ~tag_name (constructors : constructor_case array) :
    matching_facts =
  let block_types = ref [] in
  let literal_tags = ref [] in
  Array.iter
    (function
      | Constant {literal} -> literal_tags := literal :: !literal_tags
      | Block (Untagged {block_type}) ->
        block_types := block_type :: !block_types
      | Block (Tagged _) -> ())
    constructors;
  {
    tag_name;
    block_types = List.rev !block_types;
    literal_tags = List.rev !literal_tags;
  }

let make_layout ~(configuration : configuration) constructors =
  {
    unboxed = configuration.unboxed;
    constructors;
    matching_facts =
      compute_matching_facts ~tag_name:configuration.tag_name constructors;
  }

let matching_facts layout = layout.matching_facts

let configuration layout =
  {unboxed = layout.unboxed; tag_name = layout.matching_facts.tag_name}

let pending_layout () = ref Pending

let complete_layout layout_ref layout =
  match !layout_ref with
  | Pending -> layout_ref := Complete layout
  | Complete _ ->
    failwith
      "Variant_runtime.complete_layout: type declaration layout completed twice"

(* Layout of a variant that carries no representation attributes other than
   [@unboxed]; used for predefined types, whose declarations are built by hand.
   Their payloads are type variables, so an unboxed payload has an unknown
   runtime type. *)
let plain_layout ~unboxed (cases : (string * bool (* has payload *)) list) :
    layout_ref =
  let case (name, has_payload) =
    (* The empty list is the number 0 *)
    let literal = if name = "[]" then Int 0 else String name in
    let tag = {name; literal} in
    if not has_payload then Constant tag
    else if unboxed then Block (Untagged {tag; block_type = UnknownType})
    else Block (Tagged {tag; tag_name = None})
  in
  ref
    (Complete
       (make_layout ~configuration:{unboxed; tag_name = None}
          (Array.of_list (List.map case cases))))
