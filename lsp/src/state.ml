open Lsp.Types

type status =
  | Uninitialized
  | Initialized of {
      params: InitializeParams.t;
      diagnostics: Diagnostics.t;
      analysis_state: Analysis.Shared_types.state;
      compiler_config: Compiler_config.t;
      position_encoding: [`UTF16 | `UTF8];
    }

type t = {
  status: status;
  store: Document_store.t;
  configuration: Configuration.t;
  execute_command_id_suffix: string;
}

let make ~store ~configuration =
  (* Some clients register advertised commands globally, even when each
     project has its own server. Keep IDs unique and stable for this session. *)
  let random = Random.State.make_self_init () in
  let execute_command_id_suffix =
    String.init 32 (fun _ -> "0123456789abcdef".[Random.State.int random 16])
  in
  {status = Uninitialized; store; configuration; execute_command_id_suffix}

let initialize t ~params ~diagnostics ~analysis_state ~compiler_config
    ~position_encoding =
  {
    t with
    status =
      Initialized
        {
          params;
          diagnostics;
          analysis_state;
          compiler_config;
          position_encoding;
        };
  }

let diagnostics t =
  match t.status with
  | Uninitialized -> assert false
  | Initialized init -> init.diagnostics

let params t =
  match t.status with
  | Uninitialized -> assert false
  | Initialized init -> init.params

let position_encoding t =
  match t.status with
  | Uninitialized -> assert false
  | Initialized init -> init.position_encoding

(* TODO: Consider storing initialized state in a separate record so updates do
   not need to reconstruct the full Initialized payload by hand. *)
let update_diagnostics diagnostics t =
  match t.status with
  | Uninitialized -> assert false
  | Initialized {params; analysis_state; compiler_config; position_encoding} ->
    {
      t with
      status =
        Initialized
          {
            params;
            analysis_state;
            diagnostics;
            compiler_config;
            position_encoding;
          };
    }

let analysis_state t =
  match t.status with
  | Uninitialized -> assert false
  | Initialized {analysis_state} -> analysis_state

let compiler_config t =
  match t.status with
  | Uninitialized -> assert false
  | Initialized {compiler_config} -> compiler_config

let workspace_root t =
  match t.status with
  | Uninitialized -> assert false
  | Initialized init -> Helpers.root_uri_of_initialize_params init.params

let to_yojson (t : t) : Yojson.Safe.t =
  let document_store_to_yojson (store : Document_store.t) =
    store.documents |> Hashtbl.to_seq
    |> Seq.map (fun (uri, doc) ->
        ( uri,
          `Assoc
            [
              ("version", `Int (Lsp.Text_document.version doc));
              ( "text_length",
                `Int (doc |> Lsp.Text_document.text |> String.length) );
            ] ))
    |> List.of_seq
    |> fun fields -> `Assoc fields
  in

  let diagnostics_to_yojson (diagnostics : Diagnostics.t) =
    diagnostics |> Diagnostics.get_all |> Diagnostics.Uri_map.to_seq
    |> Seq.map (fun (uri, diagnostics) ->
        ( Lsp.Uri.to_string uri,
          `List (List.map Diagnostic.yojson_of_t diagnostics) ))
    |> List.of_seq
    |> fun fields -> `Assoc fields
  in

  let compiler_config_to_yojson (compiler_config : Compiler_config.t) =
    compiler_config |> Compiler_config.Uri_map.to_seq
    |> Seq.map (fun (uri, config) ->
        (Lsp.Uri.to_string uri, Compiler_config.to_yojson config))
    |> List.of_seq
    |> fun fields -> `Assoc fields
  in

  let status_to_yojson = function
    | Uninitialized -> `Assoc [("kind", `String "Uninitialized")]
    | Initialized {params; diagnostics; compiler_config; position_encoding} ->
      `Assoc
        [
          ("kind", `String "Initialized");
          ("diagnostics", diagnostics_to_yojson diagnostics);
          ("compiler_config", compiler_config_to_yojson compiler_config);
          ( "position_encoding",
            match position_encoding with
            | `UTF16 -> `String "utf-16"
            | `UTF8 -> `String "utf-8" );
          ("params", InitializeParams.yojson_of_t params);
        ]
  in

  let analysis_state_to_yojson state =
    let open Analysis.Shared_types in
    let option_to_yojson f = function
      | None -> `Null
      | Some value -> f value
    in

    let string_set_to_yojson set =
      `List (set |> File_set.elements |> List.map (fun value -> `String value))
    in

    let path_to_yojson path =
      `List (List.map (fun item -> `String item) path)
    in

    let paths_to_yojson = function
      | Impl {cmt; res} ->
        `Assoc
          [("kind", `String "Impl"); ("cmt", `String cmt); ("res", `String res)]
      | Namespace {cmt} ->
        `Assoc [("kind", `String "Namespace"); ("cmt", `String cmt)]
      | IntfAndImpl {cmti; resi; cmt; res} ->
        `Assoc
          [
            ("kind", `String "IntfAndImpl");
            ("cmti", `String cmti);
            ("resi", `String resi);
            ("cmt", `String cmt);
            ("res", `String res);
          ]
    in

    let paths_for_module_to_yojson paths_for_module =
      paths_for_module |> Hashtbl.to_seq
      |> Seq.map (fun (file, paths) -> (file, paths_to_yojson paths))
      |> List.of_seq
      |> fun fields -> `Assoc fields
    in

    let autocomplete_to_yojson autocomplete =
      autocomplete |> Misc.String_map.bindings
      |> List.map (fun (name, files) ->
          (name, `List (List.map (fun file -> `String file) files)))
      |> fun fields -> `Assoc fields
    in

    let package_to_yojson (package : package) =
      `Assoc
        [
          ( "generic_jsx_module",
            option_to_yojson
              (fun value -> `String value)
              package.generic_jsx_module );
          ("suffix", `String package.suffix);
          ("root_path", `String package.root_path);
          ("project_files", string_set_to_yojson package.project_files);
          ("dependencies_files", string_set_to_yojson package.dependencies_files);
          ( "paths_for_module",
            paths_for_module_to_yojson package.paths_for_module );
          ( "namespace",
            option_to_yojson (fun value -> `String value) package.namespace );
          ("opens", `List (List.map path_to_yojson package.opens));
          ("autocomplete", autocomplete_to_yojson package.autocomplete);
        ]
    in

    let file_to_yojson (file : File.t) =
      `Assoc
        [
          ("uri", `String (file.uri |> Lsp.Uri.to_string));
          ("module_name", `String file.module_name);
          ("stamps_count", `Int (List.length (Stamps.get_entries file.stamps)));
          ("structure_name", `String file.structure.name);
          ( "structure_docstring",
            `List
              (List.map (fun value -> `String value) file.structure.docstring)
          );
          ("structure_items_count", `Int (List.length file.structure.items));
        ]
    in

    let cmt_cache =
      state.cmt_cache |> Hashtbl.to_seq
      |> Seq.map (fun (file_path, file) -> (file_path, file_to_yojson file))
      |> List.of_seq
    in

    let root_for_uri =
      state.root_for_uri |> Hashtbl.to_seq |> List.of_seq
      |> List.map (fun (uri, str) -> [(Lsp.Uri.to_string uri, `String str)])
      |> List.flatten
    in

    let packages_by_root =
      state.packages_by_root |> Hashtbl.to_seq |> List.of_seq
      |> List.map (fun (root, package) -> (root, package_to_yojson package))
    in

    `Assoc
      [
        ("cmt_cache", `Assoc cmt_cache);
        ("root_for_uri", `Assoc root_for_uri);
        ("packages_by_root", `Assoc packages_by_root);
      ]
  in

  `Assoc
    [
      ("status", status_to_yojson t.status);
      ("store", document_store_to_yojson t.store);
      ("configuration", Configuration.to_yojson t.configuration);
      ("analysis_state", analysis_state_to_yojson (analysis_state t));
    ]
