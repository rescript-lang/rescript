let document_syntax ~source ~kind_file =
  let get_diagnostics diagnostics =
    diagnostics
    |> List.map (fun diagnostic ->
        let start_pos = Res_diagnostics.get_start_pos diagnostic in
        Utf16_column.set_source ~file:start_pos.pos_fname source;
        let range =
          Lsp.Types.Range.create
            ~start:(Loc.lsp_position start_pos)
            ~end_:(Loc.lsp_position (Res_diagnostics.get_end_pos diagnostic))
        in
        Lsp.Types.Diagnostic.create ~range ~source:"ReScript"
          ~message:(`String (Res_diagnostics.explain diagnostic))
          ~severity:Lsp.Types.DiagnosticSeverity.Error ())
  in
  if kind_file = Files.Res then
    let parse_implementation =
      Res_driver.parsing_engine.parse_implementation_from_source ~source
    in
    get_diagnostics parse_implementation.diagnostics
  else if kind_file = Files.Resi then
    let parse_interface =
      Res_driver.parsing_engine.parse_interface_from_source ~source
    in
    get_diagnostics parse_interface.diagnostics
  else []
