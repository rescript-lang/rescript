include module type of Config_types

val namespace_name : namespace -> string option
val namespace_entry : namespace -> string option
val namespace_compiler_name : namespace -> string option

val dev_namespace_compiler_name : namespace -> string option
(** The unit that aliases a package's dev modules, which only its dev modules
    open: [Ns-dev] for namespace [Ns]. *)

val namespaced_module_name : namespace -> string -> string
val path_in_root : string -> string
val exists_in_root : string -> bool
val source_is_dev : t -> string -> bool

val configured_source_path : t -> string -> string option
(** The path from the package root that the build compiles the source file
    at an absolute path with symlinks resolved by: under the directory of its
    configured source as written, such as ["link/A.res"] for
    ["/project/src/real/A.res"] with the source ["link"] a symlink to
    ["src/real"]. [None] outside every source. *)

val with_root_options : t -> t -> t
val load : string -> t
val load_root : string -> t

val check_outputs : t -> unit
(** Fails when a package-spec would write files with unusable names, or when
    there is none. Only for the configuration that a build uses, as those of a
    dependency have no effect (see [with_root_options]), and only for commands
    that need the outputs: [clean] and [format] work without. *)

val package_spec_suffix : t -> package_spec -> string
val module_format_name : module_format -> string
