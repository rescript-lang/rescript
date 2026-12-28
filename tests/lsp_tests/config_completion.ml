open Lsp
open Types

let request client ~root text =
  let offset = String.index text '|' in
  let text =
    String.sub text 0 offset
    ^ String.sub text (offset + 1) (String.length text - offset - 1)
  in
  let doc =
    TextDocumentItem.create ~languageId:LanguageKind.JSON ~text
      ~uri:(Uri.of_path (Filename.concat root "rescript.json")) ~version:1
  in
  let params =
    `Assoc
      [
        ("textDocument", TextDocumentItem.yojson_of_t doc);
        ("position", Position.yojson_of_t (Position.create ~line:0 ~character:offset));
      ]
  in
  Test.Client.request client
    (Client_request.UnknownRequest
       {
         meth = "rescript/configCompletion";
         params = Some (Jsonrpc.Structured.t_of_yojson params);
       })

let%expect_test "config value completions, including unfinished JSON" =
  Test.with_project ~name:"config-completion" ~run_build:false
    ~text:"let value = 42" (fun ~root ~doc:_ client ->
      Test.mkdir_p (Filename.concat root "src");
      Test.mkdir_p (Filename.concat root "scripts");
      Test.write_file (Filename.concat root "package.json")
        {|{"dependencies":{"@scope/dep":"1","ordinary-js":"1","missing":"1"}}|};
      Test.write_file
        (Filename.concat root "node_modules/@scope/dep/rescript.json")
        {|{"name":"@scope/dep","sources":"."}|};
      Test.write_file
        (Filename.concat root "node_modules/ordinary-js/package.json")
        {|{"name":"ordinary-js"}|};
      let items text =
        match request client ~root text with
        | `List items -> List.map CompletionItem.t_of_yojson items
        | _ -> failwith "expected completion list"
      in
      let print text =
        items text |> List.iter (fun (item : CompletionItem.t) -> print_endline item.label)
      in
      print {|{"sources":"sr|c"}|};
      print {|{"sources":[{"dir":"sc|"}]}|};
      print {|{"dependencies":["@s|"]}|};
      print {|{"dev-dependencies":[{"name":"@s|"}]}|};
      print {|{"dependencies":["|"]}|};
      print {|{"name":"@s|"}|};
      print {|{"sour|ces":""}|};
      print {|{"unknown":{"dependencies":["@s|"]}}|};
      print {|{"dependencies":["@s||};
      print {|{"dependencies":["||};
      print {|{"dependencies":["@s|"] "name":"incomplete"}|};
      print {|{"name":"foo" "dependencies":["@s|"]}|};
      let check_edit text expected_end =
        match items text with
        | [{textEdit = Some (`TextEdit {newText; range}); _}] ->
          assert (newText = {|"@scope/dep"|});
          assert (range.start.line = 0 && range.end_.line = 0);
          assert (range.start.character = 17);
          assert (range.end_.character = expected_end)
        | _ -> failwith "expected exactly one dependency text edit"
      in
      check_edit {|{"dependencies":["@s|uffix"]}|} 26;
      check_edit {|{"dependencies":["@s||} 20;
      print_endline "text edits verified");
  [%expect
    {|
    src
    scripts
    @scope/dep
    @scope/dep
    @scope/dep
    @scope/dep
    @scope/dep
    @scope/dep
    text edits verified
    |}]

let%expect_test "advertises config completion separately from source completion" =
  Test.with_project ~name:"config-capability" ~run_build:false
    ~text:"let value = 42" (fun ~root ~doc:_ _ ->
      let client = Test.Client.start () in
      Fun.protect
        ~finally:(fun () -> ignore (Test.Client.stop client))
        (fun () ->
          let result =
            Test.Client.request client
              (Client_request.Initialize
                 (InitializeParams.create ~capabilities:Test.client_capabilities
                    ~rootUri:(Uri.of_path root) ()))
          in
          match result.capabilities.experimental with
          | Some (`Assoc values) ->
            assert (List.assoc_opt "rescriptConfigCompletion" values = Some (`Bool true));
            print_endline "config completion advertised"
          | _ -> failwith "missing config completion capability"));
  [%expect {| config completion advertised |}]
