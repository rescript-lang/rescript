type t = {loc: Location.t; warnings: Warnings.state; mutable reported: bool}

let create loc =
  if Warnings.is_active Warnings.Expect_tailcall then
    Some {loc; warnings = Warnings.backup (); reported = false}
  else None

let warn = function
  | None | Some {reported = true} -> ()
  | Some check ->
    check.reported <- true;
    let previous = Warnings.backup () in
    Fun.protect
      ~finally:(fun () -> Warnings.restore previous)
      (fun () ->
        Warnings.restore check.warnings;
        Loc_report.prerr_warning check.loc Warnings.Expect_tailcall)
