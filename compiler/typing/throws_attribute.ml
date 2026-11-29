(* A [@throws([E, M.F])] attribute names exceptions as written, so only the
   type checker knows which exceptions they are: the names depend on the
   opens, aliases and includes in scope. [resolve] looks each name up there.
   The result is stored in the declaration ([val_throws] and [vb_throws]), and
   each exception's identity in its definition ([ext_identity]), so both reach
   the .cmi, and reanalyze's exception analysis compares them with the
   exceptions that callers catch. *)

(* [Lib-Ns] is the module [Lib] of namespace [Ns]. *)
let without_namespace name =
  match String.index_opt name '-' with
  | Some i -> String.sub name 0 i
  | None -> name

(* Where the current file defines its modules and exceptions, as module paths
   within the file ([M; N; E] for [E] in [M.N]), and the module being typed.
   [Typemod] records them, so exceptions get an identity and messages can name
   a file's own exceptions exactly. *)
type definitions = {
  mutable current: string list;  (** The module being typed, outermost first *)
  defined: (Ident.t, string list) Hashtbl.t;
  warned: (Location.t, unit) Hashtbl.t;
      (** Names already warned about: a [let] that destructures a tuple
          carries its attributes on every binding *)
}

let definitions =
  Request_local.new_key (fun () ->
      {current = []; defined = Hashtbl.create 16; warned = Hashtbl.create 1})

(* Type the module [name] with [f], recording what it defines under [name]. *)
let in_module name f =
  let d = Request_local.get definitions in
  let outer = d.current in
  d.current <- outer @ [name];
  Fun.protect ~finally:(fun () -> d.current <- outer) f

(* Record that the module being typed defines [id]. *)
let define id =
  let d = Request_local.get definitions in
  Hashtbl.replace d.defined id (d.current @ [Ident.name id])

(* The identity of an exception [name] that the module being typed defines:
   the compilation unit and module path, as [Lib.Inner.E]. A module's .res
   and .resi give it the same identity. *)
let definition_identity name =
  String.concat "."
    ((Env.get_unit_name () :: (Request_local.get definitions).current) @ [name])

(* Whether [cstr] constructs an exception, rather than another extensible
   variant *)
let is_exception (cstr : Types.constructor_description) =
  match (Btype.repr cstr.cstr_res).desc with
  | Tconstr (path, _, _) -> Path.same path Predef.path_exn
  | _ -> false

let identity (cstr : Types.constructor_description) =
  match cstr.cstr_kind with
  | Extension_constructor (Pident id) when Ident.is_predef_exn id ->
    Some (Ident.name id)
  | Extension_constructor _ when is_exception cstr -> (
    match cstr.cstr_identity with
    | Some id -> Some id
    | None -> Some ("#" ^ cstr.cstr_name))
  | Extension_constructor _ | Ordinary_constructor _ -> None

(* A readable name for messages: [Lib.E] for another module's exception,
   aliases resolved, and [Lib.M.E] for one that the current file [Lib]
   defines in its module [M]. *)
let display_name env (cstr : Types.constructor_description) =
  let unit = without_namespace (Env.get_unit_name ()) in
  let local id =
    match Hashtbl.find_opt (Request_local.get definitions).defined id with
    | Some path -> unit :: path
    | None -> [unit; Ident.name id]
  in
  match cstr.cstr_kind with
  | Extension_constructor (Pident id) when Ident.is_predef_exn id ->
    Ident.name id
  | Extension_constructor (Pident id) -> String.concat "." (local id)
  | Extension_constructor (Pdot (prefix, name, _)) -> (
    let prefix = Env.normalize_path None env prefix in
    match Path.flatten prefix with
    | `Ok (head, rest) ->
      let head =
        if Ident.persistent head then [without_namespace (Ident.name head)]
        else local head
      in
      String.concat "." (head @ rest @ [name])
    | `Contains_apply -> Path.name prefix ^ "." ^ name)
  | Extension_constructor (Papply _ as path) -> Path.name path
  | Ordinary_constructor _ -> cstr.cstr_name

(* The names a [@throws] payload lists: one name, as [E] or [M.E(_)], or
   several in an array, a tuple or a [list{...}]. A payload-less [@throws]
   lists none. *)
let names (payload : Parsetree.payload) =
  let rec of_expr (e : Parsetree.expression) =
    (* A string, also a template without interpolation, names an exception
       as text; braces around a payload are dropped, as for other
       attributes. *)
    match Ast_payload.semantic_string_of_expression e with
    | Some s -> [(Longident.parse (String.trim s), e.pexp_loc)]
    | None -> (
      let e = Ast_payload.unwrap_braces e in
      match e.pexp_desc with
      | Pexp_construct ({txt = Lident "[]"}, {txt = []}) -> []
      | Pexp_construct ({txt = Lident "::"}, {txt = [head; tail]}) ->
        of_expr head @ of_expr tail
      | Pexp_construct ({txt; loc}, _) | Pexp_ident {txt; loc} -> [(txt, loc)]
      | Pexp_tuple es | Pexp_array es -> List.concat_map of_expr es
      | _ -> [])
  in
  match payload with
  | PStr [{pstr_desc = Pstr_eval (e, _)}] ->
    (* [""] or ["Lib."] names nothing *)
    of_expr e |> List.filter (fun (lid, _) -> Longident.last lid <> "")
  | _ -> []

(* The exceptions the [@throws] in [attributes] names, with their identities.
   A name that is not an exception in [env] gets a warning and is listed as
   written, as its own identity. *)
let resolve env (attributes : Parsetree.attributes) : Types.throws list =
  match
    List.find_opt
      (fun (({txt}, _) : Parsetree.attribute) -> txt = "throws")
      attributes
  with
  | None -> []
  | Some (_, payload) ->
    names payload
    |> List.map (fun (lid, loc) : Types.throws ->
        (* The first exception of that name: a variant constructor declared
           later may shadow it, as for [throw(E)]. *)
        let found =
          match Env.lookup_all_constructors ~loc lid env with
          | constructors ->
            constructors
            |> List.find_map (fun (cstr, use) ->
                match identity cstr with
                | Some id ->
                  use ();
                  Some
                    {
                      Types.throws_name = display_name env cstr;
                      throws_identity = id;
                    }
                | None -> None)
          | exception (Not_found | Env.Error _) -> None
        in
        (* A lowercase name is never an exception, as reanalyze's
           [genericException] for [throw(e)], so it is not warned about. *)
        let is_value_name =
          match (Longident.last lid).[0] with
          | 'A' .. 'Z' -> false
          | _ -> true
        in
        match found with
        | Some throws -> throws
        | None ->
          let written = String.concat "." (Longident.flatten lid) in
          let warned = (Request_local.get definitions).warned in
          if (not is_value_name) && not (Hashtbl.mem warned loc) then (
            Hashtbl.replace warned loc ();
            Loc_report.prerr_warning loc (Warnings.Throws_unbound written));
          {throws_name = written; throws_identity = written})
