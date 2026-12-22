module String_set : Set.S with type elt = string

(** Build state is the authoritative mutable dependency and freshness store.
    Compile-asset indexes supply filesystem metadata, but publication updates
    graph dirtiness here so every successful or partial CMI publication follows
    the same invalidation path. *)
type module_kind =
  | Source_module
  | Variant_contract
  | Variant_implementation
  | Namespace_map

type cmi_change = Cmi_changed | Cmi_unchanged | Cmi_change_unknown

type module_ = {
  key: string;
  kind: module_kind;
  mutable dependencies: string list;
  mutable dependents: String_set.t;
  mutable compile_dirty: bool;
  mutable last_compiled_cmi: float option;
      (** Public consumer freshness: the latest CMI/CMJ for a contract. None for
      a private variant implementation. *)
  mutable last_compiled_cmt: float option;
      (** Completion marker: CMT for ordinary modules and implementations; CMTI
      for a contract. Variant completion also requires the owned CMJ. *)
}

type t

val create : int -> t

val add :
  t ->
  key:string ->
  kind:module_kind ->
  last_compiled_cmi:float option ->
  last_compiled_cmt:float option ->
  unit

val find : t -> string -> module_ option
val find_exn : t -> string -> module_
val carry_forward_compile_dirty :
  previous:t -> next:t -> same_source:(string -> bool) -> unit
val has_complete_compile_assets : module_ -> bool
val dependency_tree_compiled_after :
  ?namespace_freshness:(string, float option) Hashtbl.t ->
  t ->
  module_ ->
  module_ ->
  bool
val set_dependencies : t -> key:string -> string list -> unit

val mark_dependents_compile_dirty :
  ?visited:(string, unit) Hashtbl.t -> t -> module_ -> unit
(** Marks the direct source dependents of [module_], looking through namespace
    maps. Dependents further away are marked only when a dependent's own
    recompilation publishes a changed CMI ({!record_published_cmi}), because a
    byte-identical CMI cannot affect them. [visited] is shared across one
    publication batch so each dependent is visited once. *)

val mark_transitive_dependents_compile_dirty : t -> module_ -> string list
(** Marks the complete dependent closure for a change in logical import
    contract identity and returns the visited keys for durable invalidation.
    Namespace maps are traversed without marking them dirty. *)

val record_published_cmi :
  ?dirty_propagation:(string, unit) Hashtbl.t ->
  t ->
  compile_assets:Compile_assets.t ->
  module_ ->
  path:string ->
  cmi_change ->
  unit

val record_successful_compile :
  compile_assets:Compile_assets.t -> module_ -> cmt_path:string -> unit
