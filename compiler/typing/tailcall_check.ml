type expectation = {
  call_loc: Location.t;
  attribute_loc: Location.t;
  warnings: Warnings.state;
}

let collecting = Request_local.new_key (fun () -> ref None)

let collect f =
  let expectations = ref [] in
  let result =
    Misc.protect_refs [Misc.R (Domain.DLS.get collecting, Some expectations)] f
  in
  let source_order {attribute_loc = {loc_start = {pos_fname; pos_cnum}}} =
    (pos_fname, pos_cnum)
  in
  let expectations =
    List.stable_sort
      (fun left right -> compare (source_order left) (source_order right))
      !expectations
  in
  (result, expectations)

let record ~call_loc ~attribute_loc =
  match !(Domain.DLS.get collecting) with
  | Some expectations when Warnings.is_active Warnings.Expect_tailcall ->
    expectations :=
      {call_loc; attribute_loc; warnings = Warnings.backup ()} :: !expectations
  | Some _ | None -> ()

type lowering = Pending | Loop | Call

type checks = {
  expectations: expectation list;
  lowered_at: (Location.t, lowering) Hashtbl.t;
}

type t = checks option

(* Use the source location that Lambda already preserves on applications.
   Keeping expectations off Lambda also keeps them out of .cmj files: an
   importing module must not report a warning for another module's call. *)
let create expectations =
  match expectations with
  | [] -> None
  | _ ->
    let lowered_at = Hashtbl.create (List.length expectations) in
    List.iter
      (fun {call_loc; _} -> Hashtbl.replace lowered_at call_loc Pending)
      expectations;
    Some {expectations; lowered_at}

let lowered check loc ~loop =
  match check with
  | None -> ()
  | Some {lowered_at; _} -> (
    match Hashtbl.find_opt lowered_at loc with
    | None | Some Call -> ()
    | Some (Pending | Loop) ->
      (* Inlining can copy a call. A regular call must not be hidden by
         another copy that the backend did turn into a loop. *)
      Hashtbl.replace lowered_at loc (if loop then Loop else Call))

let report = function
  | None -> ()
  | Some {expectations; lowered_at} ->
    List.iter
      (fun {call_loc; attribute_loc; warnings} ->
        match Hashtbl.find lowered_at call_loc with
        | Loop -> ()
        | Call | Pending ->
          let previous = Warnings.backup () in
          Fun.protect
            ~finally:(fun () -> Warnings.restore previous)
            (fun () ->
              Warnings.restore warnings;
              Loc_report.prerr_warning attribute_loc Warnings.Expect_tailcall))
      expectations
