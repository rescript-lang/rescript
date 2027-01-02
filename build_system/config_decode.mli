val fail : string -> string -> 'a
val fail_read : string -> string -> 'a
val member : string -> (string * 'a) list -> 'a option

val optional_member :
  string -> (string * Yojson.Safe.t) list -> Yojson.Safe.t option

type field_policy

val deprecated_field_aliases : (string * string) list
val supported_fields : field_policy -> string list
val configuration_fields : field_policy
val source_fields : field_policy
val dependency_fields : field_policy
val gentype_fields : field_policy
val package_spec_fields : field_policy
val warning_fields : field_policy
val jsx_fields : field_policy
val js_post_build_fields : field_policy

val reject_duplicate_fields :
  string -> string -> field_policy -> (string * 'a) list -> unit

val reject_duplicates : string -> string -> (string * 'a) list -> unit

val string : string -> string -> Yojson.Safe.t -> string
val strings : string -> string -> Yojson.Safe.t -> string list
val decode_module_variants :
  string -> (string * Yojson.Safe.t) list -> string list

val pascal_case : string -> string
val is_upper_flat_case : string -> bool
val is_module_name : string -> bool
val module_path : string -> string -> Yojson.Safe.t -> string
val compiler_flags : string -> string -> Yojson.Safe.t -> string list

val dependency_alias :
  string ->
  string ->
  string ->
  (string * Yojson.Safe.t) list ->
  Config_types.dependency list

val parse_sources :
  string -> (string * Yojson.Safe.t) list -> Config_types.source list

val unknown_fields : (string * Yojson.Safe.t) list -> string list
val unsupported_fields : (string * 'a) list -> string list
val parse_package_spec : string -> Yojson.Safe.t -> Config_types.package_spec
val package_specs_use_alias : string -> Yojson.Safe.t -> bool

val gentype_args :
  string ->
  string option ->
  Yojson.Safe.t option ->
  Config_types.dependency list ->
  Yojson.Safe.t ->
  string list
