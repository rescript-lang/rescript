let str s = if s = "" then "\"\"" else s
let list l = "[" ^ (l |> List.map str |> String.concat ", ") ^ "]"
let ident l = l |> List.map str |> String.concat "."

type path = string list

type typed_fn_arg = Asttypes.arg_label * Types.type_expr

let path_to_string (path : path) = path |> String.concat "."

module Module_path = struct
  type t =
    | File of Uri.t * string
    | NotVisible
    | IncludedModule of Path.t * t
    | ExportedModule of {name: string; module_path: t; is_type: bool}

  let to_path module_path tip_name : path =
    let rec loop module_path current =
      match module_path with
      | File _ -> current
      | IncludedModule (_, inner) -> loop inner current
      | ExportedModule {name; module_path = inner} ->
        loop inner (name :: current)
      | NotVisible -> current
    in
    loop module_path [tip_name]

  (* For a member of an included module, the path of the member it copies,
     inside the module the include names. *)
  let rec included_path module_path name =
    match module_path with
    | IncludedModule (source, _) -> Some (Path.Pdot (source, name, 0))
    | ExportedModule {name = parent; module_path} ->
      included_path module_path parent
      |> Option.map (fun path -> Path.Pdot (path, name, 0))
    | File _ | NotVisible -> None
end

type field = {
  stamp: int;
  fname: string Location.loc;
  typ: Types.type_expr;
  optional: bool;
  docstring: string list;
  deprecated: string option;
}

type constructor_args =
  | InlineRecord of field list
  | Args of (Types.type_expr * Location.t) list

module Constructor = struct
  type t = {
    stamp: int;
    cname: string Location.loc;
    args: constructor_args;
    res: Types.type_expr option;
    type_decl: string * Types.type_declaration;
    docstring: string list;
    deprecated: string option;
  }
end

module Type = struct
  type kind =
    | Abstract of (Path.t * Types.type_expr list) option
    | Open
    | Tuple of Types.type_expr list
    | Record of field list
    | Variant of Constructor.t list

  type t = {
    kind: kind;
    decl: Types.type_declaration;
    name: string;
    attributes: Parsetree.attributes;
  }

  (* The kind of an abstract type, from its manifest. *)
  let abstract_kind (manifest : Types.type_expr option) =
    match manifest with
    | Some {desc = Tconstr (path, args, _)} -> Abstract (Some (path, args))
    | Some {desc = Ttuple items} -> Tuple items
    (* TODO dig *)
    | _ -> Abstract None
end

module Exported = struct
  type named_stamp_map = (string, int) Hashtbl.t

  type t = {
    types_: named_stamp_map;
    values_: named_stamp_map;
    modules_: named_stamp_map;
  }

  type kind = Type | Value | Module

  let init () =
    {
      types_ = Hashtbl.create 10;
      values_ = Hashtbl.create 10;
      modules_ = Hashtbl.create 10;
    }

  let add t kind name x =
    let tbl =
      match kind with
      | Type -> t.types_
      | Value -> t.values_
      | Module -> t.modules_
    in
    if Hashtbl.mem tbl name then false
    else
      let () = Hashtbl.add tbl name x in
      true

  let find t kind name =
    let tbl =
      match kind with
      | Type -> t.types_
      | Value -> t.values_
      | Module -> t.modules_
    in
    Hashtbl.find_opt tbl name

  let iter t kind f =
    let tbl =
      match kind with
      | Type -> t.types_
      | Value -> t.values_
      | Module -> t.modules_
    in
    Hashtbl.iter f tbl
end

module Module = struct
  type kind =
    | Value of Types.type_expr
    | Type of Type.t * Types.rec_status
    | Module of {type_: t; is_module_type: bool}

  and item = {
    kind: kind;
    name: string;
    loc: Location.t;
    docstring: string list;
    deprecated: string option;
  }

  and structure = {
    name: string;
    docstring: string list;
    exported: Exported.t;
    items: item list;
    deprecated: string option;
    functor_params: (Ident.t * Types.module_type option) list;
        (** the parameters, such as [O: Ord], when this is a functor's result *)
  }

  and t =
    | Ident of Path.t
    | Structure of structure
    | Constraint of t * t
    | Applied of t * Types.module_type
        (** A functor application [F(X)]: the functor, whose body declares the
            members, and the module type the compiler computed for the
            application. Its signature has the members' types with [X] for
            the parameter; a partial application's is a functor type. *)
end

module Declared = struct
  type 'item t = {
    name: string Location.loc;
    extent_loc: Location.t;
    stamp: int;
    module_path: Module_path.t;
    is_exported: bool;
    deprecated: string option;
    docstring: string list;
    item: 'item;
  }
end

module Stamps : sig
  type kind =
    | KType of Type.t Declared.t
    | KValue of Types.type_expr Declared.t
    | KModule of Module.t Declared.t
    | KConstructor of Constructor.t Declared.t

  val loc_of_kind : kind -> Warnings.loc

  type t

  val add_constructor : t -> int -> Constructor.t Declared.t -> unit
  val add_module : t -> int -> Module.t Declared.t -> unit
  val add_type : t -> int -> Type.t Declared.t -> unit
  val add_value : t -> int -> Types.type_expr Declared.t -> unit
  val find_module : t -> int -> Module.t Declared.t option
  val find_type : t -> int -> Type.t Declared.t option
  val find_value : t -> int -> Types.type_expr Declared.t option
  val init : unit -> t
  val iter_constructors : (int -> Constructor.t Declared.t -> unit) -> t -> unit
  val iter_modules : (int -> Module.t Declared.t -> unit) -> t -> unit
  val iter_types : (int -> Type.t Declared.t -> unit) -> t -> unit
  val iter_values : (int -> Types.type_expr Declared.t -> unit) -> t -> unit
  val get_entries : t -> (int * kind) list
end = struct
  type kind =
    | KType of Type.t Declared.t
    | KValue of Types.type_expr Declared.t
    | KModule of Module.t Declared.t
    | KConstructor of Constructor.t Declared.t

  let loc_of_kind = function
    | KType declared -> declared.extent_loc
    | KValue declared -> declared.extent_loc
    | KModule declared -> declared.extent_loc
    | KConstructor declared -> declared.extent_loc

  type t = (int, kind) Hashtbl.t

  let init () = Hashtbl.create 10

  let add_constructor (stamps : t) stamp declared =
    Hashtbl.add stamps stamp (KConstructor declared)

  let add_module stamps stamp declared =
    Hashtbl.add stamps stamp (KModule declared)

  let add_type stamps stamp declared = Hashtbl.add stamps stamp (KType declared)

  let add_value stamps stamp declared =
    Hashtbl.add stamps stamp (KValue declared)

  let find_module stamps stamp =
    match Hashtbl.find_opt stamps stamp with
    | Some (KModule declared) -> Some declared
    | _ -> None

  let find_type stamps stamp =
    match Hashtbl.find_opt stamps stamp with
    | Some (KType declared) -> Some declared
    | _ -> None

  let find_value stamps stamp =
    match Hashtbl.find_opt stamps stamp with
    | Some (KValue declared) -> Some declared
    | _ -> None

  let iter_modules f stamps =
    Hashtbl.iter
      (fun stamp d ->
        match d with
        | KModule d -> f stamp d
        | _ -> ())
      stamps

  let iter_types f stamps =
    Hashtbl.iter
      (fun stamp d ->
        match d with
        | KType d -> f stamp d
        | _ -> ())
      stamps

  let iter_values f stamps =
    Hashtbl.iter
      (fun stamp d ->
        match d with
        | KValue d -> f stamp d
        | _ -> ())
      stamps

  let iter_constructors f stamps =
    Hashtbl.iter
      (fun stamp d ->
        match d with
        | KConstructor d -> f stamp d
        | _ -> ())
      stamps

  let get_entries t = t |> Hashtbl.to_seq |> List.of_seq
end

module File = struct
  type t = {
    uri: Uri.t;
    stamps: Stamps.t;
    module_name: string;
    structure: Module.structure;
  }
end

module Query_env : sig
  (* A functor application [F(X)], or a module nested in it. [root_env] is
     the env the application
     [Applied (root_functor, Mty_signature root_signature)] is a member of,
     in the file that applies the functor, whose scope the signature's types
     are in, and [root_name] is the application's name there. [path] names
     the nested module from the application, and
     [signature] is its signature. *)
  type applied = {
    root_env: t;
    root_name: string;
    root_functor: Module.t;
    root_signature: Types.signature;
    path: string list;
    signature: Types.signature;
  }

  and t = private {
    file: File.t;
    exported: Exported.t;
    path_rev: path;
    parent: t option;
    applied: applied option;
        (** When the structure is the body of a functor reached through an
            application, or a module nested in it, the application. Only the
            application's types may be resolved in such an env: paths in
            them are in the applying file's scope, while paths in the body's
            own declarations, such as module aliases, are in the body's. *)
  }
  val from_file : File.t -> t
  val enter_structure : t -> Module.structure -> t
  val set_applied_if_some : t -> applied option -> t
  val without_applied : t -> t

  (* Express a path starting from the module represented by the env.
     E.g. the env is at A.B.C and the path is D.
     The result is A.B.C.D if D is inside C.
     Or A.B.D or A.D or D if it's in one of its parents. *)
  val path_from_env : t -> path -> bool * path
end = struct
  type applied = {
    root_env: t;
    root_name: string;
    root_functor: Module.t;
    root_signature: Types.signature;
    path: string list;
    signature: Types.signature;
  }

  and t = {
    file: File.t;
    exported: Exported.t;
    path_rev: path;
    parent: t option;
    applied: applied option;
  }

  let from_file (file : File.t) =
    {
      file;
      exported = file.structure.exported;
      path_rev = [];
      parent = None;
      applied = None;
    }

  (* Prune a path and find a parent environment that contains the module name *)
  let rec prune_path path_rev env name =
    if Exported.find env.exported Module name <> None then (true, path_rev)
    else
      match (path_rev, env.parent) with
      | _ :: rest, Some env -> prune_path rest env name
      | _ -> (false, [])

  let path_from_env env path =
    match path with
    | [] -> (true, env.path_rev |> List.rev)
    | name :: _ ->
      let found, pruned_path_rev = prune_path env.path_rev env name in
      (found, List.rev_append pruned_path_rev path)

  let enter_structure env (structure : Module.structure) =
    let name = structure.name in
    let path_rev = name :: snd (prune_path env.path_rev env name) in
    {
      env with
      exported = structure.exported;
      path_rev;
      parent = Some env;
      applied = None;
    }

  let set_applied_if_some env applied =
    match applied with
    | None -> env
    | Some _ -> {env with applied}

  let without_applied env = {env with applied = None}
end

(* The members of a functor application are the declarations of the functor's
   body, whose types mention the parameter. Where a member's type is shown,
   take it from the application's signature instead, by name. *)
module Applied = struct
  (* Whether the types of [signature] name a module by an application path,
     such as [F(X).t], which no source can write. The compiler does so when a
     functor's argument is itself an application. The manifest the compiler
     gives each type of an application, such as [type t = F(X).t], is not
     counted: it is left out where the types are shown (see [retype_type]). *)
  let names_application (signature : Types.signature) =
    let seen = Hashtbl.create 8 in
    let rec type_expr (typ : Types.type_expr) =
      let typ = Btype.repr typ in
      if not (Hashtbl.mem seen typ.id) then (
        Hashtbl.add seen typ.id ();
        (match typ.desc with
        | Tconstr (path, _, _) when Path.flatten path = `Contains_apply ->
          raise_notrace Exit
        | _ -> ());
        Btype.iter_type_expr type_expr typ)
    in
    let rec signature_item (item : Types.signature_item) =
      match item with
      | Sig_value (_, {val_type}) -> type_expr val_type
      | Sig_type (_, decl, _) ->
        (match decl.type_manifest with
        | Some {desc = Tconstr (path, args, _)}
          when Path.flatten path = `Contains_apply ->
          List.iter type_expr args
        | Some manifest -> type_expr manifest
        | None -> ());
        Btype.iter_type_expr_kind type_expr decl.type_kind
      | Sig_typext (_, {ext_args}, _) ->
        Btype.iter_type_expr_cstr_args type_expr ext_args
      | Sig_module (_, {md_type = Mty_signature signature}, _) ->
        List.iter signature_item signature
      | Sig_module _ | Sig_modtype _ -> ()
    in
    match List.iter signature_item signature with
    | () -> false
    | exception Exit -> true

  let find_value (signature : Types.signature) name =
    List.find_map
      (function
        | Types.Sig_value (id, {val_type}) when Ident.name id = name ->
          Some val_type
        | _ -> None)
      signature

  let find_type (signature : Types.signature) name =
    List.find_map
      (function
        | Types.Sig_type (id, decl, _) when Ident.name id = name -> Some decl
        | _ -> None)
      signature

  let find_module (signature : Types.signature) name =
    List.find_map
      (function
        | Types.Sig_module (id, {md_type = Mty_signature signature}, _)
          when Ident.name id = name ->
          Some signature
        | _ -> None)
      signature

  (* The application seen in its member module [name]. *)
  let enter (applied : Query_env.applied) name =
    find_module applied.signature name
    |> Option.map (fun signature ->
        {applied with path = applied.path @ [name]; signature})

  (* The application [Applied (functor_, Mty_signature signature)], the
     member [name] of [env]. *)
  let root ~env ~name functor_ signature : Query_env.applied =
    {
      root_env = env;
      root_name = name;
      root_functor = functor_;
      root_signature = signature;
      path = [];
      signature;
    }

  (* The application that holds the member at [path] in the application
     [Applied (functor_, Mty_signature signature)], the member [name] of
     [env]: the nested module that the names before the last one name. *)
  let holder ~env ~name functor_ signature path =
    let rec loop applied path =
      match path with
      | [] | [_] -> Some applied
      | name :: path ->
        Option.bind (enter applied name) (fun applied -> loop applied path)
    in
    loop (root ~env ~name functor_ signature) path

  let retype_fields fields (label_declarations : Types.label_declaration list) =
    fields
    |> List.map (fun (field : field) ->
        match
          List.find_opt
            (fun (ld : Types.label_declaration) ->
              Ident.name ld.ld_id = field.fname.txt)
            label_declarations
        with
        | Some ld -> {field with typ = ld.ld_type}
        | None -> field)

  let retype_constructor decl
      (constructor_declarations : Types.constructor_declaration list)
      (constructor : Constructor.t) =
    match
      List.find_opt
        (fun (cd : Types.constructor_declaration) ->
          Ident.name cd.cd_id = constructor.cname.txt)
        constructor_declarations
    with
    | None -> constructor
    | Some cd ->
      let args =
        match (constructor.args, cd.cd_args) with
        | Args args, Cstr_tuple types when List.length args = List.length types
          ->
          Args (List.map2 (fun (_, loc) typ -> (typ, loc)) args types)
        | InlineRecord fields, Cstr_record label_declarations ->
          InlineRecord (retype_fields fields label_declarations)
        | (Args _ | InlineRecord _), (Cstr_tuple _ | Cstr_record _) ->
          constructor.args
      in
      {
        constructor with
        args;
        res = cd.cd_res;
        type_decl = (fst constructor.type_decl, decl);
      }

  let retype_type (item : Type.t) (decl : Types.type_declaration) =
    (* When the functor and its argument are paths, the compiler names each
       record, variant and abstract type of the application by a path that no
       source can write, such as [F(X).t]. Leave that manifest out. *)
    let decl =
      match decl.type_manifest with
      | Some {desc = Tconstr (path, _, _)}
        when Path.flatten path = `Contains_apply ->
        {decl with type_manifest = None}
      | _ -> decl
    in
    (* Keep the location of the declaration the type stands for. *)
    let decl = {decl with type_loc = item.decl.type_loc} in
    let kind : Type.kind =
      match (item.kind, decl.type_kind) with
      | (Abstract _ | Tuple _), Type_abstract ->
        Type.abstract_kind decl.type_manifest
      | Record fields, Type_record (label_declarations, _) ->
        Record (retype_fields fields label_declarations)
      | Variant constructors, Type_variant (constructor_declarations, _) ->
        Variant
          (constructors
          |> List.map (retype_constructor decl constructor_declarations))
      (* The application's signature has the shape of the body. *)
      | (Abstract _ | Tuple _ | Open | Record _ | Variant _), _ -> item.kind
    in
    {item with decl; kind}

  (* A member of the structure [env] lists, with the types of the application
     it is reached through, if any. *)
  let value_type (env : Query_env.t) name typ =
    Option.bind env.applied (fun {signature} -> find_value signature name)
    |> Option.value ~default:typ

  let type_declared (env : Query_env.t) (declared : Type.t Declared.t) =
    match
      Option.bind env.applied (fun {signature} ->
          find_type signature declared.name.txt)
    with
    | Some decl -> {declared with item = retype_type declared.item decl}
    | None -> declared

  (* The application seen in the member module [name] of [env]. *)
  let member_module (env : Query_env.t) name =
    Option.bind env.applied (fun applied -> enter applied name)

  let binds (signature : Types.signature) ident =
    List.exists
      (function
        | Types.Sig_type (id, _, _) | Sig_module (id, _, _) | Sig_modtype (id, _)
          ->
          Ident.same id ident
        | Sig_value _ | Sig_typext _ -> false)
      signature

  (* The path from the application to the module whose signature binds
     [ident], if the path headed by [ident] names a member of the module
     [applied] stands for or of a module enclosing it in the application:
     the types of the signatures name the other members by their
     identifiers. The innermost binding wins. *)
  let binding_path ({root_signature; path} : Query_env.applied) ident =
    let rec loop signature prefix path found =
      let found = if binds signature ident then Some prefix else found in
      match path with
      | [] -> found
      | name :: path -> (
        match find_module signature name with
        | Some signature -> loop signature (prefix @ [name]) path found
        | None -> found)
    in
    loop root_signature [] path None

  (* The env to look up a stamp in that a path of the application's types
     resolves to: the applying file's. *)
  let stamp_env (env : Query_env.t) =
    match env.applied with
    | Some {root_env} -> Query_env.from_file root_env.file
    | None -> env

  (* An item of the functor's body, with the types of [signature]. *)
  let module_item signature (item : Module.item) =
    match item.kind with
    | Value _ -> (
      match find_value signature item.name with
      | Some typ -> {item with kind = Value typ}
      | None -> item)
    | Type (type_, rec_status) -> (
      match find_type signature item.name with
      | Some decl ->
        {item with kind = Type (retype_type type_ decl, rec_status)}
      | None -> item)
    | Module {type_; is_module_type} -> (
      match find_module signature item.name with
      | Some signature ->
        {
          item with
          kind =
            Module
              {type_ = Applied (type_, Mty_signature signature); is_module_type};
        }
      | None -> item)
end

type type_arg_context = {
  env: Query_env.t;
  type_args: Types.type_expr list;
  type_params: Types.type_expr list;
}

type poly_variant_constructor = {
  name: string;
  display_name: string;
  args: Types.type_expr list;
}

(* TODO(env-stuff) All envs for bool string etc can be removed. *)
type inner_type =
  | TypeExpr of Types.type_expr
  | ExtractedType of completion_type
and completion_type =
  | Tuple of Query_env.t * Types.type_expr list * Types.type_expr
  | Texn of Query_env.t
  | Tpromise of Query_env.t * Types.type_expr
  | Toption of Query_env.t * inner_type
  | Tresult of {
      env: Query_env.t;
      ok_type: Types.type_expr;
      error_type: Types.type_expr;
    }
  | Tbool of Query_env.t
  | Tarray of Query_env.t * inner_type
  | Tlist of Query_env.t * inner_type
  | Tdict of Query_env.t * inner_type
  | Tstring of Query_env.t
  | TtypeT of {env: Query_env.t; path: Path.t}
  | Tvariant of {
      env: Query_env.t;
      constructors: Constructor.t list;
      variant_decl: Types.type_declaration;
      variant_name: string;
    }
  | Tpolyvariant of {
      env: Query_env.t;
      constructors: poly_variant_constructor list;
      type_expr: Types.type_expr;
    }
  | Trecord of {
      env: Query_env.t;
      fields: field list;
      definition:
        [ `NameOnly of string
          (** When we only have the name, like when pulling the record from a declared type. *)
        | `TypeExpr of Types.type_expr
          (** When we have the full type expr from the compiler. *) ];
    }
  | TinlineRecord of {env: Query_env.t; fields: field list}
  | Tfunction of {
      env: Query_env.t;
      args: typed_fn_arg list;
      typ: Types.type_expr;
      return_type: Types.type_expr;
    }

module Env = struct
  type t = {
    stamps: Stamps.t;
    module_path: Module_path.t;
    last_label_stamp: int ref;
        (** Constructors and record fields read from a signature get stamps of
            their own. Their identifiers are those of the declarations they
            come from: an include or a module type does not rename them, and a
            signature from another file brings that compilation's stamps, which
            can equal stamps of this one. The compiler's stamps are positive, 0
            marks a persistent identifier and -1 a hidden one, so stamps from -2
            down can't collide. Each file starts at -1, so reading a file again
            gives the same stamps. *)
  }
  let fresh_label_stamp env =
    decr env.last_label_stamp;
    !(env.last_label_stamp)
  let add_exported_module ~name ~is_type env =
    {
      env with
      module_path =
        ExportedModule {name; module_path = env.module_path; is_type};
    }
  let add_module ~name env = env |> add_exported_module ~name ~is_type:false
  let add_module_type ~name env = env |> add_exported_module ~name ~is_type:true
end

type file_path = string

type paths =
  | Impl of {cmt: file_path; res: file_path}
  | Namespace of {cmt: file_path}
  | IntfAndImpl of {
      cmti: file_path;
      resi: file_path;
      cmt: file_path;
      res: file_path;
    }

let show_paths paths =
  match paths with
  | Impl {cmt; res} ->
    Printf.sprintf "Impl cmt:%s res:%s" (Utils.dump_path cmt)
      (Utils.dump_path res)
  | Namespace {cmt} -> Printf.sprintf "Namespace cmt:%s" (Utils.dump_path cmt)
  | IntfAndImpl {cmti; resi; cmt; res} ->
    Printf.sprintf "IntfAndImpl cmti:%s resi:%s cmt:%s res:%s"
      (Utils.dump_path cmti) (Utils.dump_path resi) (Utils.dump_path cmt)
      (Utils.dump_path res)

let get_src p =
  match p with
  | Impl {res} -> [res]
  | Namespace _ -> []
  | IntfAndImpl {resi; res} -> [resi; res]

let get_uri p =
  match p with
  | Impl {res} -> Uri.from_path res
  | Namespace {cmt} -> Uri.from_path cmt
  | IntfAndImpl {resi} -> Uri.from_path resi

let get_uris p =
  match p with
  | Impl {res} -> [Uri.from_path res]
  | Namespace {cmt} -> [Uri.from_path cmt]
  | IntfAndImpl {res; resi} -> [Uri.from_path res; Uri.from_path resi]

let get_cmt_path ~uri p =
  match p with
  | Impl {cmt} -> cmt
  | Namespace {cmt} -> cmt
  | IntfAndImpl {cmti; cmt} -> if Uri.is_interface uri then cmti else cmt

module Tip = struct
  type t = Value | Type | Field of string | Constructor of string | Module

  let to_string tip =
    match tip with
    | Value -> "Value"
    | Type -> "Type"
    | Field f -> "Field(" ^ f ^ ")"
    | Constructor a -> "Constructor(" ^ a ^ ")"
    | Module -> "Module"
end

let rec path_ident_to_string (p : Path.t) =
  match p with
  | Pident {name} -> name
  | Pdot (next_path, id, _) ->
    Printf.sprintf "%s.%s" (path_ident_to_string next_path) id
  | Papply _ -> ""

type loc_kind =
  | LocalReference of int * Tip.t
  | GlobalReference of string * string list * Tip.t
  | NotFound
  | Definition of int * Tip.t

type loc_type =
  | Typed of string * Types.type_expr * loc_kind
  | Constant of Asttypes.constant
  | LModule of loc_kind
  | TopLevelModule of string
  | TypeDefinition of string * Types.type_declaration * int

type loc_item = {loc: Location.t; loc_type: loc_type}

module Location_set = Set.Make (struct
  include Location

  let compare loc1 loc2 = compare loc2 loc1

  (* polymorphic compare should be OK *)
end)

type extra = {
  internal_references: (int, Location.t list) Hashtbl.t;
  external_references:
    (string, (string list * Tip.t * Location.t) list) Hashtbl.t;
  file_references: (string, Location_set.t) Hashtbl.t;
  mutable loc_items: loc_item list;
}

type file = string

module File_set = Set.Make (String)

type state = {
  packages_by_root: (string, package) Hashtbl.t;
  root_for_uri: (Uri.t, string) Hashtbl.t;
  cmt_cache: (file_path, File.t) Hashtbl.t;
}

and package = {
  generic_jsx_module: string option;
  jsx_elements_module: string option;
  suffix: string;
  root_path: file_path;
  project_files: File_set.t;
  dependencies_files: File_set.t;
  paths_for_module: (file, paths) Hashtbl.t;
  namespace: string option;
  opens: path list;
  autocomplete: file list Misc.String_map.t;
}

(* Sets the modules of the JSX library, named as in the [jsx] settings of
   rescript.json or in a [@@jsxConfig]. As in the JSX transform, their first
   name is capitalized, and naming the module alone goes back to its default
   host elements. *)
let configure_jsx ~module_ ~elements package =
  let package =
    match module_ with
    | None -> package
    | Some name ->
      {
        package with
        generic_jsx_module =
          (if String.lowercase_ascii name = "react" then None
           else Some (String.capitalize_ascii name));
        jsx_elements_module = None;
      }
  in
  match elements with
  | None -> package
  | Some name ->
    {package with jsx_elements_module = Some (String.capitalize_ascii name)}

let all_files_in_package package =
  File_set.union package.project_files package.dependencies_files

type full = {extra: extra; file: File.t; package: package}

let init_extra () =
  {
    internal_references = Hashtbl.create 10;
    external_references = Hashtbl.create 10;
    file_references = Hashtbl.create 10;
    loc_items = [];
  }

let create_state () =
  {
    packages_by_root = Hashtbl.create 1;
    root_for_uri = Hashtbl.create 30;
    cmt_cache = Hashtbl.create 30;
  }

let loc_kind_to_string = function
  | LocalReference (_, tip) -> "(LocalReference " ^ Tip.to_string tip ^ ")"
  | GlobalReference _ -> "GlobalReference"
  | NotFound -> "NotFound"
  | Definition (_, tip) -> "(Definition " ^ Tip.to_string tip ^ ")"

let loc_type_to_string = function
  | Typed (name, e, loc_kind) ->
    "Typed " ^ name ^ " " ^ Shared.type_to_string e ^ " "
    ^ loc_kind_to_string loc_kind
  | Constant _ -> "Constant"
  | LModule loc_kind -> "LModule " ^ loc_kind_to_string loc_kind
  | TopLevelModule _ -> "TopLevelModule"
  | TypeDefinition _ -> "TypeDefinition"

let loc_item_to_string {loc = {Location.loc_start; loc_end}; loc_type} =
  let pos1 = Utils.cmt_pos_to_position loc_start in
  let pos2 = Utils.cmt_pos_to_position loc_end in
  Printf.sprintf "%d:%d-%d:%d %s" pos1.line pos1.character pos2.line
    pos2.character
    (loc_type_to_string loc_type)

(* needed for debugging *)
let _ = loc_item_to_string

module Completable = struct
  (* Completion context *)
  type completion_context = Type | Value | Module | Field | ValueOrField

  type argument_label =
    | Unlabelled of {argument_position: int}
    | Labelled of string
    | Optional of string

  (** Additional context for nested completion where needed. *)
  type nested_context =
    | RecordField of {seen_fields: string list}
        (** Completing for a record field, and we already saw the following fields... *)
    | CameFromRecordField of string
        (** We just came from this field (we leverage use this for better
            completion names etc) *)

  type nested_path =
    | NTupleItem of {item_num: int}
    | NFollowRecordField of {field_name: string}
    | NRecordBody of {seen_fields: string list}
    | NVariantPayload of {
        constructor_name: string;
        item_num: int;
        source_arity: int;
      }
    | NPolyvariantPayload of {
        constructor_name: string;
        item_num: int;
        source_arity: int;
      }
    | NArray
    | NList  (** An element of a list literal *)
    | NDictValue of {optional: bool}
        (** The pattern or expression of a dict entry, [?P] if [optional] *)

  let nested_path_to_string p =
    match p with
    | NTupleItem {item_num} -> "tuple($" ^ string_of_int item_num ^ ")"
    | NFollowRecordField {field_name} -> "recordField(" ^ field_name ^ ")"
    | NRecordBody _ -> "recordBody"
    | NVariantPayload {constructor_name; item_num} ->
      "variantPayload::" ^ constructor_name ^ "($" ^ string_of_int item_num
      ^ ")"
    | NPolyvariantPayload {constructor_name; item_num} ->
      "polyvariantPayload::" ^ constructor_name ^ "($" ^ string_of_int item_num
      ^ ")"
    | NArray -> "array"
    | NList -> "list"
    | NDictValue {optional} -> if optional then "dictValue(?)" else "dictValue"

  type context_path =
    | CPString
    | CPArray of context_path option
    | CPList of context_path option
    | CPDict of context_path option
    | CPInt
    | CPFloat
    | CPBool
    | CPOption of context_path
    | CPApply of context_path * Asttypes.arg_label list
    | CPId of {
        path: string list;
        completion_context: completion_context;
        loc: Location.t;
      }
    | CPField of {
        context_path: context_path;
        field_name: string;
        pos_of_dot: (int * int) option;
            (** After the dot, in the editor's UTF-16 columns. *)
        expr_loc: Location.t;
        in_jsx: bool;
            (** Whether this field access was found in a JSX context. *)
      }
    | CPObj of context_path * string
    | CPAwait of context_path
    | CPPipe of {
        synthetic: bool;  (** Whether this pipe completion is synthetic. *)
        context_path: context_path;
        id: string;
        in_jsx: bool;  (** Whether this pipe was found in a JSX context. *)
        lhs_loc: Location.t;
            (** The loc item for the left hand side of the pipe. *)
      }
    | CTuple of context_path list
    | CArgument of {
        function_context_path: context_path;
        argument_label: argument_label;
      }
    | CJsxPropValue of {
        path_to_component: string list;
        prop_name: string;
        empty_jsx_prop_name_hint: string option;
            (* This helps handle a special case in JSX prop completion. More info where this is used. *)
      }
    | CPatternPath of {root_ctx_path: context_path; nested: nested_path list}
    | CTypeAtPos of Location.t
        (** A position holding something that might have a *compiled* type. *)

  type pattern_mode = Default | Destructuring

  type decorator_payload =
    | Module of string
    | ModuleWithImportAttributes of {nested: nested_path list; prefix: string}
    | JsxConfig of {nested: nested_path list; prefix: string}

  type t =
    | Cdecorator of string  (** e.g. @module *)
    | CdecoratorPayload of decorator_payload
    | CextensionNode of string  (** e.g. %todo *)
    | CnamedArg of context_path * string * string list
        (** e.g. (..., "label", ["l1", "l2"]) for ...(...~l1...~l2...~label...) *)
    | Cnone  (** e.g. don't complete inside strings *)
    | Cpath of context_path
    | Cjsx of string list * string * string list
        (** E.g. (["M", "Comp"], "id", ["id1", "id2"]) for <M.Comp id1=... id2=... ... id *)
    | Cexpression of {
        context_path: context_path;
        nested: nested_path list;
        prefix: string;
      }
    | Cpattern of {
        context_path: context_path;
        nested: nested_path list;
        prefix: string;
        pattern_mode: pattern_mode;
        fallback: t option;
      }
    | CexhaustiveSwitch of {context_path: context_path; expr_loc: Location.t}
    | ChtmlElement of {prefix: string}

  let completion_context_to_string = function
    | Value -> "Value"
    | Type -> "Type"
    | Module -> "Module"
    | Field -> "Field"
    | ValueOrField -> "ValueOrField"

  let rec context_path_to_string = function
    | CPString -> "string"
    | CPInt -> "int"
    | CPFloat -> "float"
    | CPBool -> "bool"
    | CPAwait ctx_path -> "await " ^ context_path_to_string ctx_path
    | CPOption ctx_path -> "option<" ^ context_path_to_string ctx_path ^ ">"
    | CPApply (cp, labels) ->
      context_path_to_string cp ^ "("
      ^ (labels
        |> List.map (function
          | Asttypes.Nolabel -> "Nolabel"
          | Labelled {txt} -> "~" ^ txt
          | Optional {txt} -> "?" ^ txt)
        |> String.concat ", ")
      ^ ")"
    | CPArray (Some ctx_path) ->
      "array<" ^ context_path_to_string ctx_path ^ ">"
    | CPArray None -> "array"
    | CPList (Some ctx_path) -> "list<" ^ context_path_to_string ctx_path ^ ">"
    | CPList None -> "list"
    | CPDict (Some ctx_path) -> "dict<" ^ context_path_to_string ctx_path ^ ">"
    | CPDict None -> "dict"
    | CPId {path; completion_context} ->
      completion_context_to_string completion_context ^ list path
    | CPField {context_path = cp; field_name = s} ->
      context_path_to_string cp ^ "." ^ str s
    | CPObj (cp, s) -> context_path_to_string cp ^ "[\"" ^ s ^ "\"]"
    | CPPipe {context_path; id; in_jsx} ->
      context_path_to_string context_path
      ^ "->" ^ id
      ^ if in_jsx then " <<jsx>>" else ""
    | CTuple ctx_paths ->
      "CTuple("
      ^ (ctx_paths |> List.map context_path_to_string |> String.concat ", ")
      ^ ")"
    | CArgument {function_context_path; argument_label} ->
      "CArgument "
      ^ context_path_to_string function_context_path
      ^ "("
      ^ (match argument_label with
        | Unlabelled {argument_position} ->
          "$" ^ string_of_int argument_position
        | Labelled name -> "~" ^ name
        | Optional name -> "~" ^ name ^ "=?")
      ^ ")"
    | CJsxPropValue {path_to_component; prop_name} ->
      "CJsxPropValue " ^ (path_to_component |> list) ^ " " ^ prop_name
    | CPatternPath {root_ctx_path; nested} ->
      "CPatternPath("
      ^ context_path_to_string root_ctx_path
      ^ ")" ^ "->"
      ^ (nested
        |> List.map (fun nested_path -> nested_path_to_string nested_path)
        |> String.concat "->")
    | CTypeAtPos _loc -> "CTypeAtPos()"

  let to_string = function
    | Cpath cp -> "Cpath " ^ context_path_to_string cp
    | Cdecorator s -> "Cdecorator(" ^ str s ^ ")"
    | CextensionNode s -> "CextensionNode(" ^ str s ^ ")"
    | CdecoratorPayload (Module s) -> "CdecoratorPayload(module=" ^ s ^ ")"
    | CdecoratorPayload (ModuleWithImportAttributes _) ->
      "CdecoratorPayload(moduleWithImportAttributes)"
    | CdecoratorPayload (JsxConfig _) -> "JsxConfig"
    | CnamedArg (cp, s, sl2) ->
      "CnamedArg("
      ^ (cp |> context_path_to_string)
      ^ ", " ^ str s ^ ", " ^ (sl2 |> list) ^ ")"
    | Cnone -> "Cnone"
    | Cjsx (sl1, s, sl2) ->
      "Cjsx(" ^ (sl1 |> list) ^ ", " ^ str s ^ ", " ^ (sl2 |> list) ^ ")"
    | Cpattern {context_path; nested; prefix} -> (
      "Cpattern "
      ^ context_path_to_string context_path
      ^ (if prefix = "" then "" else "=" ^ prefix)
      ^
      match nested with
      | [] -> ""
      | nested_paths ->
        "->"
        ^ (nested_paths
          |> List.map (fun nested_path -> nested_path_to_string nested_path)
          |> String.concat ", "))
    | Cexpression {context_path; nested; prefix} -> (
      "Cexpression "
      ^ context_path_to_string context_path
      ^ (if prefix = "" then "" else "=" ^ prefix)
      ^
      match nested with
      | [] -> ""
      | nested_paths ->
        "->"
        ^ (nested_paths
          |> List.map (fun nested_path -> nested_path_to_string nested_path)
          |> String.concat ", "))
    | CexhaustiveSwitch {context_path} ->
      "CexhaustiveSwitch " ^ context_path_to_string context_path
    | ChtmlElement {prefix} -> "ChtmlElement <" ^ prefix
end

module Scope_types = struct
  type item =
    | Constructor of string * Location.t
    | Field of string * Location.t
    | Module of string * Location.t
    | Open of string list
    | Type of string * Location.t
    | Value of string * Location.t * Completable.context_path option * item list
    | Include of string * Location.t
    | Jsx_config of {module_: string option; elements: string option}
        (** A [@@jsxConfig], which applies to the items after it *)

  let item_to_string = function
    | Constructor (name, loc) ->
      "Constructor " ^ name ^ " " ^ Warnings.loc_to_string loc
    | Field (name, loc) -> "Field " ^ name ^ " " ^ Warnings.loc_to_string loc
    | Module (name, loc) -> "Module " ^ name ^ " " ^ Warnings.loc_to_string loc
    | Open path -> "Open " ^ (path |> String.concat ".")
    | Type (name, loc) -> "Type " ^ name ^ " " ^ Warnings.loc_to_string loc
    | Value (name, loc, _, _) ->
      "Value " ^ name ^ " " ^ Warnings.loc_to_string loc
    | Include (name, loc) ->
      "Include " ^ name ^ " " ^ Warnings.loc_to_string loc
    | Jsx_config {module_; elements} ->
      Printf.sprintf "Jsx_config module_:%s elements:%s"
        (Option.value module_ ~default:"-")
        (Option.value elements ~default:"-")
end

module Completion = struct
  type kind =
    | Module of {docstring: string list; module_: Module.t}
    | Value of Types.type_expr
    | ObjLabel of Types.type_expr
    | Label of string
    | Type of Type.t
    | Constructor of Constructor.t * string
    | PolyvariantConstructor of poly_variant_constructor * string
    | Field of field * string
    | FileModule of string
    | Snippet of string
    | ExtractedType of completion_type * [`Value | `Type]
    | FollowContextPath of Completable.context_path * Scope_types.item list

  type t = {
    name: string;
    sort_text: string option;
    insert_text: string option;
    filter_text: string option;
    insert_text_format: Lsp.Types.InsertTextFormat.t option;
    env: Query_env.t;
    deprecated: string option;
    docstring: string list;
    kind: kind;
    detail: string option;
    additional_text_edits: Lsp.Types.TextEdit.t list option;
    synthetic: bool;
        (** Whether this item is an made up, synthetic item or not. *)
  }

  let create ?(synthetic = false) ?additional_text_edits
      ?(includes_snippets = false) ?insert_text ~kind ~env ?sort_text
      ?deprecated ?detail ?(docstring = []) name =
    {
      name;
      env;
      deprecated;
      docstring;
      kind;
      sort_text;
      insert_text;
      insert_text_format =
        (if includes_snippets then Some Lsp.Types.InsertTextFormat.Snippet
         else None);
      filter_text = None;
      detail;
      additional_text_edits;
      synthetic;
    }

  (* https://microsoft.github.io/language-server-protocol/specifications/specification-current/#textDocument_completion *)
  (* https://microsoft.github.io/language-server-protocol/specifications/lsp/3.17/specification/#completionItemKind *)
  let kind_to_lsp_completion_item kind =
    match kind with
    | Module _ -> Lsp.Types.CompletionItemKind.Module
    | FileModule _ -> Lsp.Types.CompletionItemKind.Module
    | Constructor (_, _) | PolyvariantConstructor (_, _) ->
      Lsp.Types.CompletionItemKind.Constructor
    | ObjLabel _ -> Lsp.Types.CompletionItemKind.Constructor
    | Label _ -> Lsp.Types.CompletionItemKind.Constructor
    | Field (_, _) -> Lsp.Types.CompletionItemKind.Field
    | Type _ | ExtractedType (_, `Type) -> Lsp.Types.CompletionItemKind.Struct
    | Value _ | ExtractedType (_, `Value) -> Lsp.Types.CompletionItemKind.Value
    | Snippet _ | FollowContextPath _ -> Lsp.Types.CompletionItemKind.Snippet
end

let kind_from_inner_type (t : inner_type) =
  match t with
  | ExtractedType extracted_type ->
    Completion.ExtractedType (extracted_type, `Value)
  | TypeExpr typ -> Value typ

module Cursor_position = struct
  type t = NoCursor | HasCursor | EmptyLoc

  let classify_loc loc ~pos =
    if loc |> Loc.has_pos ~pos then HasCursor
    else if loc |> Loc.end_ = (Location.none |> Loc.end_) then EmptyLoc
    else NoCursor

  let classify_location_loc (loc : 'a Location.loc) ~pos =
    if Loc.start loc.Location.loc <= pos && pos <= Loc.end_ loc.loc then
      HasCursor
    else if loc.loc |> Loc.end_ = (Location.none |> Loc.end_) then EmptyLoc
    else NoCursor

  let classify_positions pos ~pos_start ~pos_end =
    if pos_start <= pos && pos <= pos_end then HasCursor
    else if pos_end = (Location.none |> Loc.end_) then EmptyLoc
    else NoCursor

  let loc_has_cursor loc ~pos = loc |> classify_loc ~pos = HasCursor

  let loc_is_empty loc ~pos = loc |> classify_loc ~pos = EmptyLoc
end

type labelled = {
  name: string;
  opt: bool;
  pos_start: int * int;
  pos_end: int * int;
}

type label = labelled option
type arg = {label: label; exp: Parsetree.expression}

let extract_exp_apply_args ~args =
  let rec process_args ~acc args =
    match args with
    | ( ((Asttypes.Labelled {txt = s; loc} | Optional {txt = s; loc}) as label),
        (e : Parsetree.expression) )
      :: rest -> (
      let named_arg_loc = if loc = Location.none then None else Some loc in
      match named_arg_loc with
      | Some loc ->
        let labelled =
          {
            name = s;
            opt =
              (match label with
              | Optional _ -> true
              | _ -> false);
            pos_start = Loc.start loc;
            pos_end = Loc.end_ loc;
          }
        in
        process_args ~acc:({label = Some labelled; exp = e} :: acc) rest
      | None -> process_args ~acc rest)
    | (Nolabel, (e : Parsetree.expression)) :: rest ->
      if e.pexp_loc.loc_ghost then process_args ~acc rest
      else process_args ~acc:({label = None; exp = e} :: acc) rest
    | [] -> List.rev acc
  in
  args |> process_args ~acc:[]
