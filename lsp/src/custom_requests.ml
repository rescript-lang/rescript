open Lsp
open Lsp.Types

let make_error ?(code = Jsonrpc.Response.Error.Code.InternalError) message =
  Jsonrpc.Response.Error.make ~message ~code ()

module Open_compiled_file = struct
  let meth = "rescript/openCompiled"

  (* Custom request to open compiled file

    Request params: TextDocumentIdentifier
    Return: TextDocumentIdentifier | ResponseError
  *)
  let on_request ~(params : Jsonrpc.Structured.t option) ~(state : State.t) =
    let make ~(uri : Uri.t) ~(state : State.t) =
      let compiled_uri =
        Helpers.get_compiled_file ~uri
          ~compiler_config:(State.compiler_config state)
      in
      match compiled_uri with
      | Some uri -> Ok uri
      | None -> Error ("Failed to get compiled file for " ^ Uri.to_path uri)
    in
    match params with
    | Some json -> (
      let doc =
        json |> Jsonrpc.Structured.yojson_of_t
        |> TextDocumentIdentifier.t_of_yojson
      in
      match make ~uri:doc.uri ~state with
      | Ok uri ->
        Ok
          (TextDocumentIdentifier.create ~uri
          |> TextDocumentIdentifier.yojson_of_t)
      | Error message -> Error (make_error message))
    | _ ->
      Error
        (make_error ?code:(Some InvalidParams)
           (Printf.sprintf
              "Invalid params for request %s, expected a TextDocumentIdentifier"
              meth))
end

module Create_interface_file = struct
  let meth = "rescript/createInterface"

  let make ~uri ~cmi_uri ~(state : State.t) =
    match Document.kind_of_uri uri with
    | Res -> (
      let resi_file = Uri.to_path uri ^ "i" in
      let already_exists () =
        Error
          (Printf.sprintf "Cannot create interface file %s: it already exists."
             resi_file)
      in
      if Fs.exists ~follow:false resi_file then already_exists ()
      else
        match
          Analysis.Create_interface.command ~path:(Uri.to_path uri)
            ~source:(Document_store.get ~uri state.store |> Document.text)
            ~cmi_file:(cmi_uri |> Uri.to_path)
        with
        | Ok content -> (
          try
            (* A file may appear after the availability check, including after
               a code action was offered. Never truncate an existing interface. *)
            Fs.save ~append:false ~create:(`Exclusive 0o644) resi_file content;
            Ok (Uri.of_path resi_file)
          with Fs.Error (`EEXIST, _) -> already_exists ())
        | Error e -> Error e)
    | _ ->
      Error
        (Printf.sprintf
           "Invalid file to create interface for %s. Expected a .res file"
           (Uri.to_string uri))

  (* Custom request to create a interface file.

    Request params: TextDocumentIdentifier
    Return: TextDocumentIdentifier | ResponseError
  *)
  let on_request ~(params : Jsonrpc.Structured.t option) ~(state : State.t) =
    match params with
    | Some json ->
      let doc =
        json |> Jsonrpc.Structured.yojson_of_t
        |> TextDocumentIdentifier.t_of_yojson
      in
      let uri = doc.uri in
      let cmi_file =
        Helpers.get_cmi_file ~uri ~compiler_config:(State.compiler_config state)
      in
      let result =
        match cmi_file with
        | Some cmi_file ->
          let response =
            match make ~uri ~cmi_uri:(Uri.of_path cmi_file) ~state with
            | Ok uri ->
              Ok
                (TextDocumentIdentifier.create ~uri
                |> TextDocumentIdentifier.yojson_of_t)
            | Error message -> Error (make_error message)
          in
          response
        | None ->
          Error
            (make_error
               (Printf.sprintf
                  "Failed to find cmi file for %s to create interface file"
                  (Uri.to_string uri)))
      in
      result
    | _ ->
      Error
        (make_error ?code:(Some InvalidParams)
           (Printf.sprintf
              "Invalid params for request %s, expected a TextDocumentIdentifier"
              meth))
end

module Config_completion = struct
  let meth = "rescript/configCompletion"

  let on_request ~(params : Jsonrpc.Structured.t option) ~(state : State.t) =
    let bad_params () =
      Error (make_error ~code:InvalidParams "Expected a config document and position")
    in
    match Option.map Jsonrpc.Structured.yojson_of_t params with
    | Some (`Assoc fields) -> (
      match List.assoc_opt "textDocument" fields, List.assoc_opt "position" fields with
      | Some document, Some position -> (
        match TextDocumentItem.t_of_yojson document, Position.t_of_yojson position with
        | item, position ->
          let doc =
            Document.make (DidOpenTextDocumentParams.create ~textDocument:item)
              ~position_encoding:(State.position_encoding state)
          in
          let items =
            let module Project_context = Build_system.Project_context in
            try
              let root = State.workspace_root state |> Uri.to_path |> Project_context.canonical_project_root in
              let package_root = Uri.to_path item.uri |> Filename.dirname |> Project_context.canonical_project_root in
              if Project_context.path_is_within_canonical ~root package_root then
                Config_completion.complete ~doc ~position
              else []
            with Project_context.Error _ | Unix.Unix_error _ -> []
          in
          Ok (`List (List.map CompletionItem.yojson_of_t items))
        | exception _ -> bad_params ())
      | _ -> bad_params ())
    | _ -> bad_params ()
end
