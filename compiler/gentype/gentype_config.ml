module Module_name_map = Map.Make (Module_name)

type module_ = CommonJS | ESModule

(** Compatibility for `compilerOptions.moduleResolution` in TypeScript projects. *)
type module_resolution =
  | Node  (** should drop extension on import statements *)
  | Node16
      (** should use TS output's extension (e.g. `.gen.js`) on import statements *)
  | Bundler
      (** should use TS input's extension (e.g. `.gen.tsx`) on import statements *)

(** The nested-option markers [Some(v)] can be, for the values [v] of an
    option's payload type: [Some(v)] is the frozen marker
    [{BS_PRIVATE_NESTED_SOME_NONE: 0}] when [v] is [undefined], the marker of
    depth [d + 1] when [v] is the marker of depth [d], and [v] itself
    otherwise (Primitive_option.some). *)
type option_markers =
  | No_markers  (** [Some(v)] is [v] for every value of the payload type *)
  | Depths of int list  (** a marker of one of these depths, or [v] *)
  | Any_depth  (** a marker of a depth not known here, or [v] *)

(* Describe the type spelling separately from the runtime lowering. Profiles
   may choose imported numeric types, but this never changes JS semantics. *)
type numeric_type =
  | Number
  | Imported_type of {module_name: string; name: string}
type numeric_types = {int: numeric_type; float: numeric_type}

let standard_numeric_types = {int = Number; float = Number}

type t = {
  bs_dependencies: string list;
  dep_paths: (string, string) Hashtbl.t;
      (** Map from package name to its install path, used to locate
          [.cmt]/[.cmti] files of cross-package references. *)
  mutable emit_import_react: bool;
  mutable emit_type_prop_done: bool;
  mutable everything: bool;
  export_interfaces: bool;
  export_type_declarations: bool;
  generated_file_extension: string option;
  module_: module_;
  module_resolution: module_resolution;
  namespace: string option;
  project_root: string;
  shims_map: Module_name.t Module_name_map.t;
  sources: string list;
  suffix: string;
  numeric_types: numeric_types;
  option_payload_markers: Types.type_expr -> option_markers;
      (** The markers [option<t>] can hold for this payload [t], which the
          option then prints beside [t] *)
}

let default =
  {
    bs_dependencies = [];
    dep_paths = Hashtbl.create 0;
    emit_import_react = false;
    emit_type_prop_done = false;
    everything = false;
    export_interfaces = false;
    export_type_declarations = true;
    generated_file_extension = None;
    module_ = ESModule;
    module_resolution = Node;
    namespace = None;
    project_root = "";
    shims_map = Module_name_map.empty;
    sources = [];
    suffix = ".bs.js";
    numeric_types = standard_numeric_types;
    option_payload_markers = (fun _ -> No_markers);
  }

(* ----- CLI-flag backing state ----------------------------------------- *)

(** The following refs are populated by bsc's CLI flags (registered in
    [rescript_compiler_main.ml]). Everything the gentype config used to read
    from [rescript.json] now comes through here instead. *)

type flag_refs = {
  project_root_ref: string ref;
  bsb_project_root_ref: string ref;
  module_ref: module_ option ref;
  module_resolution_ref: module_resolution option ref;
  export_interfaces_ref: bool ref;
  generated_file_extension_ref: string option ref;
  suffix_ref: string option ref;
  shims_ref: (string * string) list ref;
  bs_dependencies_ref: string list ref;
  source_dirs_ref: string list ref;
  dep_paths_ref: (string * string) list ref;
}

(* A request builds its GenType config from these flags. Another request must
   not reset them while its CMT or declaration output is being generated. *)
let flag_refs =
  Request_local.new_key (fun () ->
      {
        project_root_ref = ref "";
        bsb_project_root_ref = ref "";
        module_ref = ref None;
        module_resolution_ref = ref None;
        export_interfaces_ref = ref false;
        generated_file_extension_ref = ref None;
        suffix_ref = ref None;
        shims_ref = ref [];
        bs_dependencies_ref = ref [];
        source_dirs_ref = ref [];
        dep_paths_ref = ref [];
      })

let project_root () = (Domain.DLS.get flag_refs).project_root_ref
let bsb_project_root () = (Domain.DLS.get flag_refs).bsb_project_root_ref
let module_flag () = (Domain.DLS.get flag_refs).module_ref
let module_resolution_flag () = (Domain.DLS.get flag_refs).module_resolution_ref
let export_interfaces_flag () = (Domain.DLS.get flag_refs).export_interfaces_ref
let generated_file_extension_flag () =
  (Domain.DLS.get flag_refs).generated_file_extension_ref
let suffix_flag () = (Domain.DLS.get flag_refs).suffix_ref
let shims () = (Domain.DLS.get flag_refs).shims_ref
let bs_dependencies_flag () = (Domain.DLS.get flag_refs).bs_dependencies_ref
let source_dirs_flag () = (Domain.DLS.get flag_refs).source_dirs_ref
let dep_paths_flag () = (Domain.DLS.get flag_refs).dep_paths_ref

let module_of_string = function
  | "commonjs" -> Some CommonJS
  | "esmodule" -> Some ESModule
  | _ -> None

let module_resolution_of_string = function
  | "node" -> Some Node
  | "node16" -> Some Node16
  | "bundler" -> Some Bundler
  | _ -> None

let add_shim raw =
  match String.split_on_char '=' raw with
  | [from_module; to_module] ->
    shims () := (from_module, to_module) :: !(shims ())
  | _ -> ()

let add_bs_dependency name =
  bs_dependencies_flag () := name :: !(bs_dependencies_flag ())

let add_source_dir dir = source_dirs_flag () := dir :: !(source_dirs_flag ())

let add_dep_path raw =
  match String.split_on_char '=' raw with
  | [name; path] -> dep_paths_flag () := (name, path) :: !(dep_paths_flag ())
  | _ -> ()

(* ----- Build the Config.t from flags ---------------------------------- *)

let build_config ~namespace =
  let shims_map =
    !(shims ())
    |> List.fold_left
         (fun map (from_module, to_module) ->
           let module_name =
             (from_module |> Module_name.from_string_unsafe : Module_name.t)
           in
           let shim_module_name = to_module |> Module_name.from_string_unsafe in
           Module_name_map.add module_name shim_module_name map)
         Module_name_map.empty
  in
  let project_root =
    match !(project_root ()) with
    | "" -> Compiler_request_state.cwd ()
    | dir -> dir
  in
  let bsb_project_root =
    match !(bsb_project_root ()) with
    | "" -> project_root
    | dir -> dir
  in
  let module_ =
    match !(module_flag ()) with
    | Some m -> m
    | None -> default.module_
  in
  let module_resolution =
    match !(module_resolution_flag ()) with
    | Some r -> r
    | None -> default.module_resolution
  in
  let suffix =
    match !(suffix_flag ()) with
    | Some s -> s
    | None -> default.suffix
  in
  if !(Debug.config ()) then (
    Log_.item "Project root: %s\n" project_root;
    if bsb_project_root <> project_root then
      Log_.item "bsb project root: %s\n" bsb_project_root;
    Log_.item "Config shims:%d entries \n"
      (shims_map |> Module_name_map.cardinal));
  let dep_paths =
    let tbl = Hashtbl.create (List.length !(dep_paths_flag ())) in
    List.iter
      (fun (name, path) -> Hashtbl.add tbl name path)
      !(dep_paths_flag ());
    tbl
  in
  {
    bs_dependencies = !(bs_dependencies_flag ());
    dep_paths;
    emit_import_react = false;
    emit_type_prop_done = false;
    everything = false;
    export_interfaces = !(export_interfaces_flag ());
    export_type_declarations = true;
    generated_file_extension = !(generated_file_extension_flag ());
    module_;
    module_resolution;
    namespace;
    project_root;
    shims_map;
    sources = !(source_dirs_flag ());
    suffix;
    numeric_types = default.numeric_types;
    option_payload_markers = default.option_payload_markers;
  }
