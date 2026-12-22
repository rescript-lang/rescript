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

let source_paths package = List.concat_map Source.source_paths package.modules
let implementation_paths package =
  List.concat_map Source.implementation_paths package.modules
