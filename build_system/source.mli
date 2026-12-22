(** Discovery keeps filesystem files separate from compilable modules. Commands
    such as formatting can operate on orphan interfaces and duplicate basenames,
    while compilation uses [module_] after pairing and duplicate validation. *)

type variant_implementation = {path: string; label: string option}
(** A physical implementation. [None] denotes the genuine unsuffixed fallback,
    not an implementation selected by declaration order. *)

type module_kind =
  | Ordinary of {implementation: string; interface: string option}
  | Variant_family of {
      interface: string;
      implementations: variant_implementation list;
    }

type module_ = {name: string; kind: module_kind; is_dev: bool}

val interface : module_ -> string option
val implementations : module_ -> variant_implementation list
val implementation_paths : module_ -> string list
val source_paths : module_ -> string list
val logical_source_path : module_ -> string

(* Ordinary implementation or a variant family's shared interface. This is
    a logical path for identity and diagnostics, never a primary variant. *)
val is_variant_family : module_ -> bool

val variant_artifact_dir : string option -> string
(** Relative private directory for a family implementation. *)

type discovery = {
  modules: module_ list;
  source_mtimes: (string * float) list;
  inventory_files: string list;
  present_files: string list;
  gentype_dirs: string list;
}

exception Error of string

type source_kind = Implementation | Interface

val source_kind : string -> source_kind option
val module_name : string -> string
val variant_path : Config.t -> string -> (string * string) option

(* [Some (stem, label)] for a named variant source, with the physical label
    and extension removed from [stem]. Rejects malformed recognized stems
    and variant-specific interfaces. *)
val logical_module_name : Config.t -> string -> string

val without_current_dir_segments : string -> string
(** [path] without its "." segments: "./src/./A.res" is "src/A.res". *)

val namespace_members : entry:string option -> module_ list -> module_ list

val duplicate_error :
  display_root:string -> string -> string -> string -> string -> exn

val resolve_active_features :
  Config.t -> string list -> (string, unit) Hashtbl.t

val active_sources :
  Config.t -> prod:bool -> features:string list option -> Config.source list

val discover_for_cleanup :
  on_missing:(string -> unit) -> Config.t -> prod:bool -> string list

val discover_files :
  on_missing:(string -> unit) ->
  Config.t ->
  prod:bool ->
  features:string list option ->
  string list

val discover_with_inventory :
  ?on_orphan:(string -> unit) ->
  on_missing:(string -> unit) ->
  ?display_root:string ->
  Config.t ->
  prod:bool ->
  features:string list option ->
  filter:Source_filter.t option ->
  discovery

val ast_path : string -> string
(** The file name, without directory, of a source's AST in the artifact
    directory: [A.ast] for an implementation, [A.iast] for an interface. *)

val compiler_basename : Config.t -> string -> string
val compiler_asset_basename : Config.t -> string -> string
