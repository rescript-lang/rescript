open Shared_types

type inlay_hint_kind = Type
let inlay_kind_to_lsp_inlay_hint = function
  | Type -> Lsp.Types.InlayHintKind.Type

let loc_item_to_type_hint ~state ~full:{file; package} loc_item =
  match loc_item.loc_type with
  | Constant t ->
    Some
      (match t with
      | Const_int _ -> "int"
      | Const_char _ -> "char"
      | Const_string _ -> "string"
      | Const_float _ -> "float"
      | Const_bigint _ -> "bigint")
  | Typed (_, t, loc_kind) ->
    let from_type typ =
      typ |> Shared.type_to_string
      |> Str.global_replace (Str.regexp "[\r\n\t]") ""
    in
    Some
      (match References.defined_for_loc ~state ~file ~package loc_kind with
      | None -> from_type t
      | Some (_, res) -> (
        match res with
        | `Declared -> from_type t
        | `Constructor _ -> from_type t
        | `Field -> from_type t))
  | _ -> None

let inlay ~source ~kind_file ~pos ~max_length ~full ~state ~debug =
  let hints = ref [] in
  let start_line, end_line = pos in
  let push loc kind =
    let range = Utils.cmt_loc_to_range loc in
    if start_line <= range.end_.line && end_line >= range.start.line then
      hints := (loc, kind) :: !hints
  in
  let rec process_pattern (pat : Parsetree.pattern) =
    match pat.ppat_desc with
    | Ppat_tuple pl -> pl |> List.iter process_pattern
    | Ppat_dict entries ->
      List.iter
        (fun {Parsetree.pdp_pattern} -> process_pattern pdp_pattern)
        entries
    | Ppat_record (fields, _, rest) -> (
      List.iter (fun {Parsetree.x = p} -> process_pattern p) fields;
      match rest with
      | Some {rest_name; _} -> push rest_name.loc Type
      | None -> ())
    | Ppat_array fields -> fields |> List.iter process_pattern
    | Ppat_var {loc} -> push loc Type
    | _ -> ()
  in
  let value_binding (iterator : Ast_iterator.iterator)
      (vb : Parsetree.value_binding) =
    let expr = Res_parsetree_viewer.unwrap_braces vb.pvb_expr in
    (match vb with
    | {pvb_pat = {ppat_desc = Ppat_var _}; pvb_constraint = None} -> (
      match expr.pexp_desc with
      | Pexp_constant _ | Pexp_tuple _ | Pexp_record _ | Pexp_variant _
      | Pexp_apply _ | Pexp_placeholder_apply _ | Pexp_match _
      | Pexp_construct _ | Pexp_ifthenelse _ | Pexp_ternary _ | Pexp_array _
      | Pexp_dict _ | Pexp_spread _ | Pexp_ident _ | Pexp_try _
      | Pexp_object_get _ | Pexp_object_set _ | Pexp_array_get _
      | Pexp_array_set _ | Pexp_field _ | Pexp_open _ | Pexp_fun _
      | Pexp_template _ | Pexp_tagged_template _ ->
        push vb.pvb_pat.ppat_loc Type
      | _ -> ())
    | {pvb_pat = {ppat_desc = Ppat_tuple _}} -> process_pattern vb.pvb_pat
    | {pvb_pat = {ppat_desc = Ppat_record _ | Ppat_dict _}} ->
      process_pattern vb.pvb_pat
    | _ -> ());
    Ast_iterator.default_iterator.value_binding iterator vb
  in
  let iterator = {Ast_iterator.default_iterator with value_binding} in
  (if kind_file = Files.Res then
     let parser = Res_driver.parsing_engine.parse_implementation_from_source in
     let {Res_driver.parsetree = structure} = parser ~source in
     iterator.structure iterator structure |> ignore);
  match full with
  | None -> None
  | Some full ->
    let result =
      !hints
      |> List.filter_map (fun ((loc : Location.t), hint_kind) ->
          let line, character = Loc.start loc in
          match
            References.get_loc_item ~full ~pos:(line, character + 1) ~debug
          with
          | None -> None
          | Some loc_item -> (
            let range = Utils.cmt_loc_to_range loc in
            let position =
              Lsp.Types.Position.create ~line:range.start.line
                ~character:range.end_.character
            in
            match loc_item_to_type_hint loc_item ~state ~full with
            | Some label -> (
              let kind = inlay_kind_to_lsp_inlay_hint hint_kind in
              let label = ": " ^ label in
              let result =
                Lsp.Types.InlayHint.create ~position ~kind ~paddingLeft:true
                  ~paddingRight:false ~label:(`String label) ()
              in
              match max_length with
              | Some value ->
                if String.length label > value then None else Some result
              | None -> Some result)
            | None -> None))
    in
    Some result

let code_lens ~source ~kind_file ~full ~debug =
  let lenses = ref [] in
  let push loc = lenses := loc :: !lenses in
  (* Code lenses are only emitted for functions right now. So look for value bindings that are functions,
     and use the loc of the value binding itself so we can look up the full function type for our code lens. *)
  let value_binding (iterator : Ast_iterator.iterator)
      (vb : Parsetree.value_binding) =
    (match vb with
    | {pvb_pat = {ppat_desc = Ppat_var _; ppat_loc}; pvb_constraint = None} -> (
      match (Res_parsetree_viewer.unwrap_braces vb.pvb_expr).pexp_desc with
      | Pexp_fun _ | Pexp_placeholder_apply _ -> push ppat_loc
      | _ -> ())
    | _ -> ());
    Ast_iterator.default_iterator.value_binding iterator vb
  in
  let iterator = {Ast_iterator.default_iterator with value_binding} in
  (* We only print code lenses in implementation files. This is because they'd be redundant in interface files,
     where the definition itself will be the same thing as what would've been printed in the code lens. *)
  (if kind_file = Files.Res then
     let parser = Res_driver.parsing_engine.parse_implementation_from_source in
     let {Res_driver.parsetree = structure} = parser ~source in
     iterator.structure iterator structure |> ignore);
  match full with
  | None -> None
  | Some full ->
    let result =
      !lenses
      |> List.filter_map (fun (loc : Location.t) ->
          let line, character = Loc.start loc in
          match
            References.get_loc_item ~full ~pos:(line, character + 1) ~debug
          with
          | Some {loc_type = Typed (_, type_expr, _)} ->
            (* Code lenses can run commands. An empty command string means we just want the editor
                   to print the text, not link to running a command. *)
            let command =
              Lsp.Types.Command.create
                ~command:""
                  (* Print the type with a huge line width, because the code lens always prints on a
                       single line in the editor. *)
                ~title:(type_expr |> Shared.type_to_string ~line_width:400)
                ()
            in
            Some
              (Lsp.Types.CodeLens.create
                 ~range:(Utils.cmt_loc_to_range loc)
                 ~command ())
          | _ -> None)
    in
    Some result
