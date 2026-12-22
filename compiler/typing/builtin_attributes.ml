(**************************************************************************)
(*                                                                        *)
(*                                 OCaml                                  *)
(*                                                                        *)
(*                         Alain Frisch, LexiFi                           *)
(*                                                                        *)
(*   Copyright 2012 Institut National de Recherche en Informatique et     *)
(*     en Automatique.                                                    *)
(*                                                                        *)
(*   All rights reserved.  This file is distributed under the terms of    *)
(*   the GNU Lesser General Public License version 2.1, with the          *)
(*   special exception on linking described in the file LICENSE.          *)
(*                                                                        *)
(**************************************************************************)

open Asttypes
open Parsetree

let string_of_payload payload = Ast_payload.semantic_string_of_payload payload

let string_of_opt_payload p =
  match string_of_payload p with
  | Some s -> s
  | None -> ""

let uninterpreted_extension ~loc name =
  Loc_report.errorf ~loc "Uninterpreted extension '%s'." name

let rec error_of_extension ext =
  match ext with
  | {txt = "error" as txt; loc}, p -> (
    let rec sub_from inner =
      match inner with
      | {pstr_desc = Pstr_extension (ext, _)} :: rest ->
        error_of_extension ext :: sub_from rest
      | _ :: rest ->
        Loc_report.errorf ~loc "Invalid syntax for sub-error of extension '%s'."
          txt
        :: sub_from rest
      | [] -> []
    in
    match p with
    | PStr [] -> raise Loc_report.Already_displayed_error
    | PStr ({pstr_desc = Pstr_eval (message, _)} :: inner) -> (
      match Ast_payload.semantic_string_of_expression message with
      | Some msg -> (
        match inner with
        | {pstr_desc = Pstr_eval (highlight, _)} :: rest -> (
          match Ast_payload.semantic_string_of_expression highlight with
          | Some if_highlight ->
            Loc_report.error ~loc ~if_highlight ~sub:(sub_from rest) msg
          | None -> Loc_report.error ~loc ~sub:(sub_from inner) msg)
        | _ -> Loc_report.error ~loc ~sub:(sub_from inner) msg)
      | None -> Loc_report.errorf ~loc "Invalid syntax for extension '%s'." txt)
    | _ -> Loc_report.errorf ~loc "Invalid syntax for extension '%s'." txt)
  | {txt; loc}, _ -> uninterpreted_extension ~loc txt

let cat s1 s2 =
  if s2 = "" then s1
  else (* 2 spaces indentation for the next line *)
    s1 ^ "\n  " ^ s2

let rec deprecated_of_attrs = function
  | [] -> None
  | ({txt = "deprecated"; _}, p) :: _ -> Some (string_of_opt_payload p)
  | _ :: tl -> deprecated_of_attrs tl

let deprecated_attributes attrs =
  List.filter (fun ({txt}, _) -> txt = "deprecated") attrs

let rec deprecated_of_attrs_with_migrate = function
  | [] -> None
  | ({txt = "deprecated"; _}, payload) :: _ -> (
    match Ast_payload.unwrap_payload_expression payload with
    | PStr [{pstr_desc = Pstr_eval ({pexp_desc = Pexp_record (fields, _)}, _)}]
      -> (
      let reason =
        fields
        |> List.find_map (fun field ->
            match field with
            | {lid = {txt = Lident "reason"}; x} ->
              Ast_payload.semantic_string_of_expression x
            | _ -> None)
      in
      let migration_template =
        fields
        |> List.find_map (fun field ->
            match field with
            | {lid = {txt = Lident "migrate"}; x = migration_template} ->
              Some migration_template
            | _ -> None)
      in
      let migration_in_pipe_chain_template =
        fields
        |> List.find_map (fun field ->
            match field with
            | {
             lid = {txt = Lident "migrateInPipeChain"};
             x = migration_in_pipe_chain_template;
            } ->
              Some migration_in_pipe_chain_template
            | _ -> None)
      in
      (* TODO: Validate and error if expected shape mismatches *)
      match reason with
      | Some reason ->
        Some (reason, migration_template, migration_in_pipe_chain_template)
      | None -> None)
    | _ -> Some (string_of_opt_payload payload, None, None))
  | _ :: tl -> deprecated_of_attrs_with_migrate tl

let check_deprecated ?deprecated_context loc attrs s =
  match deprecated_of_attrs_with_migrate attrs with
  | None -> ()
  | Some (txt, migration_template, migration_in_pipe_chain_template) ->
    !Cmt_utils.record_deprecated_used
      ?deprecated_context ?migration_template ?migration_in_pipe_chain_template
      loc;
    Loc_report.deprecated
      ~can_be_automigrated:
        (Option.is_some migration_template
        || Option.is_some migration_in_pipe_chain_template)
      loc (cat s txt)

let check_deprecated_inclusion ~def ~use loc attrs1 attrs2 s =
  match (deprecated_of_attrs attrs1, deprecated_of_attrs attrs2) with
  | None, _ | Some _, Some _ -> ()
  | Some txt, None -> Loc_report.deprecated ~def ~use loc (cat s txt)

let rec deprecated_of_sig = function
  | {psig_desc = Psig_attribute a} :: tl -> (
    match deprecated_of_attrs [a] with
    | None -> deprecated_of_sig tl
    | Some _ as r -> r)
  | _ -> None

let rec deprecated_of_str = function
  | {pstr_desc = Pstr_attribute a} :: tl -> (
    match deprecated_of_attrs [a] with
    | None -> deprecated_of_str tl
    | Some _ as r -> r)
  | _ -> None

(* Applies a [@warning] or [@warnerror] attribute to the warning state. With
   [report], also reports a malformed payload and a [@ppwarning]. *)
let apply_warning_attribute ~report =
  let process loc txt errflag payload =
    let malformed msg =
      if report then
        Loc_report.prerr_warning loc (Warnings.Attribute_payload (txt, msg))
    in
    match string_of_payload payload with
    | Some s -> (
      try Warnings.parse_options errflag s
      with Arg.Bad _ -> malformed "Ill-formed list of warnings")
    | None -> malformed "A single string literal is expected"
  in
  function
  | {txt = "warning" as txt; loc}, payload -> process loc txt false payload
  | {txt = "warnerror" as txt; loc}, payload -> process loc txt true payload
  | {txt = "ppwarning"}, (PStr [{pstr_loc; _}] as payload) when report -> (
    match string_of_payload payload with
    | Some s -> Loc_report.prerr_warning pstr_loc (Warnings.Preprocessor s)
    | None -> ())
  | _ -> ()

let warning_attribute = apply_warning_attribute ~report:true
let replay_warning_attribute = apply_warning_attribute ~report:false

let scope apply attrs f =
  let prev = Warnings.backup () in
  try
    (* Most nodes have no attributes *)
    (match attrs with
    | [] -> ()
    | _ -> List.iter apply (List.rev attrs));
    let ret = f () in
    Warnings.restore prev;
    ret
  with exn ->
    Warnings.restore prev;
    raise exn

let warning_scope attrs f = scope warning_attribute attrs f
let replay_warning_scope attrs f = scope replay_warning_attribute attrs f

let warn_on_literal_pattern =
  List.exists (function
    | {txt = "warn_on_literal_pattern"; _}, _ -> true
    | _ -> false)

let immediate =
  List.exists (function
    | {txt = "immediate"; _}, _ -> true
    | _ -> false)

let has_unboxed =
  List.exists (function
    | {txt = "unboxed"; _}, _ -> true
    | _ -> false)
