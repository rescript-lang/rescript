(** A package plan holds the discovery and configuration decisions for one
    package, and [compilation] the compiler arguments that build preparation
    derives from it. Both live as long as the session that prepared them, so
    retained watch attempts reuse them without rediscovery. *)

type dependency = {
  declaration: Config.dependency;
  directory: string;
  kind: Package_traversal.dependency_kind;
}

type t = {
  name: string;
  root: string;
  is_local: bool;
  config: Config.t;
  compile_config: Config.t;
  artifact_dir: string;
  dependencies: dependency list;
  gentype_dependency_args: string list;
  modules: Source.module_ list;
  source_mtimes: (string, float) Hashtbl.t;
  present_source_files: string list;
}

type compilation = {
  regular_common_args: string list;
  development_common_args: string list;
}

val source_paths : t -> string list
val implementation_paths : t -> string list
