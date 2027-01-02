(* Copyright (C) 2017 Hongbo Zhang, Authors of ReScript
 * 
 * This program is free software: you can redistribute it and/or modify
 * it under the terms of the GNU Lesser General Public License as published by
 * the Free Software Foundation, either version 3 of the License, or
 * (at your option) any later version.
 *
 * In addition to the permissions granted to you by the LGPL, you may combine
 * or link a "work that uses the Library" with a publicly distributed version
 * of this file to produce a combined library or application, then distribute
 * that combined work under the terms of your choosing, with no requirement
 * to comply with the obligations normally placed on you by section 4 of the
 * LGPL version 3 (or the corresponding section of a later version of the LGPL
 * should you choose to use a later version).
 *
 * This program is distributed in the hope that it will be useful,
 * but WITHOUT ANY WARRANTY; without even the implied warranty of
 * MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
 * GNU Lesser General Public License for more details.
 * 
 * You should have received a copy of the GNU Lesser General Public License
 * along with this program; if not, write to the Free Software
 * Foundation, Inc., 59 Temple Place - Suite 330, Boston, MA 02111-1307, USA. *)

module P = Ext_pp
module L = Js_dump_lit

let empty_explanation =
  "/* This output is empty. Its source's type definitions, externals and/or \
   unused code got optimized away. */\n"

let program_is_empty (x : J.program) =
  match x with
  | {block = []; exports = []} -> true
  | _ -> false

let deps_program_is_empty (x : J.deps_program) =
  match x with
  | {modules = []; program; side_effect = None} -> program_is_empty program
  | _ -> false

let rec extract_block_comments acc (x : J.block) =
  match x with
  | {
      statement_desc =
        Exp
          {
            expression_desc =
              Raw_js_code {code; code_info = Stmt Js_stmt_comment};
          };
    }
    :: rest ->
    extract_block_comments (code :: acc) rest
  | _ -> (acc, x)

let extract_file_comments (x : J.deps_program) =
  let comments, new_block = extract_block_comments [] x.program.block in
  (comments, {x with program = {x.program with block = new_block}})

(* The initial scope for printing [x], reserving the raw JS names it refers
   to so that renamed locals can't capture them. Toplevel bindings avoid a
   name that [%%raw] declares at the toplevel only where the program also reads
   it as a JS global: a [%raw] snippet may read a ReScript binding of that name
   by its name. *)
let initial_scope (x : J.program) =
  let names = ref Set_string.empty in
  let toplevel_raw = Js_pass_external_shadow.raw_declared x.block in
  let raw = ref Set_string.empty in
  let super = Js_record_iter.super in
  let self =
    {
      super with
      ident =
        (fun _ id ->
          if Ext_ident.is_js id then names := Set_string.add id.name !names);
      block =
        (fun self block ->
          raw :=
            Set_string.union (Js_pass_external_shadow.raw_declared block) !raw;
          super.block self block);
    }
  in
  self.program self x;
  (* A generated [$N] suffix or temporary must not take any name a [%%raw]
     program declares either *)
  let reserved = Set_string.union !raw !names in
  let reserved =
    if Js_ts_annot.uses_named_imports () then
      Hashtbl.fold
        (fun _ alias names -> Set_string.add alias names)
        (Js_ts_annot.current ()).named_imports reserved
    else reserved
  in
  Ext_pp_scope.reserve Ext_pp_scope.empty
    ~declared:(Set_string.inter toplevel_raw !names)
    reserved

let program f cxt (x : J.program) =
  P.at_least_two_lines f;
  let cxt = Js_dump.statements ~assignable:x.assignable true cxt f x.block in
  Js_dump_import_export.exports cxt f x.exports

let dump_program (x : J.program) oc =
  ignore (program (P.from_channel oc) (initial_scope x) x)

let[@inline] is_default (x : Js_op.kind) =
  match x with
  | External {default} -> default
  | _ -> false

let commonjs_program ~output_dir f (x : J.deps_program) =
  if Js_ts_annot.is_view () then Misc.fatal_error "TSX view requires ESM";
  P.string f L.strict_directive;
  P.newline f;
  let cxt =
    Js_dump_import_export.requires L.require (initial_scope x.program) f
      (* Not be emitted in require statements *)
      (List.filter_map
         (fun (x : J.module_id) ->
           match x.dynamic_import with
           | true -> None
           | false ->
             Some
               ( x.id,
                 Js_name_of_module_id.string_of_module_id x ~output_dir Commonjs,
                 is_default x.kind ))
         x.modules)
  in
  program f cxt x.program

(* A named import is allocated for each qualified external reference that
   will actually be printed. Reserve aliases against every source identifier,
   including nested scopes, rather than rewriting the emitted text. A view
   admits only this restricted subset; a MicroTS model keeps ordinary imports
   for modules that cannot be represented by named bindings. *)
let named_imports ~view ~output_dir fmt f (x : J.deps_program) =
  let fail message = Misc.fatal_error ("TSX view: " ^ message) in
  if view then (
    if not !((Clflags.current ()).jsx_preserve) then
      fail "requires jsx.preserve";
    match (x.program.exports, x.program.block) with
    | ( [id],
        [
          {
            statement_desc =
              Variable
                {
                  ident;
                  value =
                    Some
                      {
                        expression_desc =
                          Fun {async = false; is_method = false; _};
                        _;
                      };
                  _;
                };
            _;
          };
        ] )
      when id.name = "default" && Ident.same id ident ->
      if Js_ts_annot.overloads id <> [] then
        fail "overloaded components are unsupported"
    | _ -> fail "expected exactly one default-exported synchronous function");
  let super = Js_record_iter.super in
  let used = ref Set_string.empty in
  let ids =
    {
      super with
      ident =
        (fun _ id ->
          used := Set_string.add (Ext_ident.convert id.Ident.name) !used);
    }
  in
  ids.program ids x.program;
  let aliases = (Js_ts_annot.current ()).named_imports in
  Hashtbl.reset aliases;
  let members = ref [] in
  let blocked = ref Set_ident.empty in
  let raw = ref false in
  let add id name =
    let key = (Js_ts_annot.key_of id, name) in
    if not (Hashtbl.mem aliases key) then (
      let base = (if view then "ViewImport_" else "ModelImport_") ^ name in
      let rec fresh n =
        let alias = if n = 0 then base else base ^ string_of_int n in
        if Set_string.mem alias !used then fresh (n + 1) else alias
      in
      let alias = fresh 0 in
      used := Set_string.add alias !used;
      Hashtbl.add aliases key alias;
      members := (id, name, alias) :: !members)
  in
  let saw_jsx = ref false in
  let self =
    {
      super with
      vident =
        (fun _ -> function
          | J.Qualified
              ( {
                  id;
                  kind = External {default = false; import_attributes = None};
                  dynamic_import = false;
                },
                Some name ) ->
            if Js_dump_property.obj_property_no_need_quot name then add id name
            else if view then
              fail "named imports require identifier export names"
            else blocked := Set_ident.add id !blocked
          | Qualified ({id; _}, _) ->
            if view then
              fail "only named external imports are supported in views"
            else blocked := Set_ident.add id !blocked
          | Id id -> if not view then blocked := Set_ident.add id !blocked);
      expression =
        (fun self e ->
          match e.expression_desc with
          | Jsx {tag; spread; props; children; key; _} when view ->
            if not (Js_dump.is_printable_jsx e) then
              fail "JSX could not be preserved";
            saw_jsx := true;
            self.expression self tag;
            Option.iter (self.expression self) spread;
            List.iter (fun (_, value) -> self.expression self value) props;
            Option.iter (List.iter (self.expression self)) children;
            Option.iter (self.expression self) key
          | Raw_js_code _ ->
            if view then fail "raw JavaScript in views is unsupported"
            else raw := true
          | _ -> super.expression self e);
    }
  in
  self.program self x.program;
  if view && not !saw_jsx then fail "expected preserved JSX";
  let members =
    List.rev !members
    |> List.filter (fun (id, name, _) ->
        if !raw || Set_ident.mem id !blocked then (
          Hashtbl.remove aliases (Js_ts_annot.key_of id, name);
          false)
        else true)
  in
  List.fold_left
    (fun cxt (module_id : J.module_id) ->
      if module_id.dynamic_import then (
        if view then fail "dynamic imports are unsupported";
        cxt)
      else
        let file =
          Js_name_of_module_id.string_of_module_id module_id ~output_dir fmt
        in
        let names =
          List.filter_map
            (fun (id, name, alias) ->
              if Ident.same module_id.id id then Some (name, alias) else None)
            members
        in
        match names with
        | [] ->
          if view then (
            if file <> "solid-js/jsx-runtime" then
              fail ("unused or side-effect-only module: " ^ file);
            cxt)
          else
            Js_dump_import_export.imports cxt f
              [
                ( module_id.id,
                  file,
                  is_default module_id.kind,
                  match module_id.kind with
                  | External {import_attributes; _} -> import_attributes
                  | _ -> None );
              ]
        | _ ->
          P.string f "import {";
          List.iteri
            (fun i (name, alias) ->
              if i > 0 then P.string f ", ";
              P.string f name;
              P.string f " as ";
              P.string f alias)
            names;
          P.string f "} from ";
          Js_dump_string.pp_string f file;
          P.string f L.semi;
          P.newline f;
          cxt)
    (initial_scope x.program) x.modules

let esmodule_program ~output_dir fmt f (x : J.deps_program) =
  let cxt =
    if Js_ts_annot.uses_named_imports () then
      named_imports ~view:(Js_ts_annot.is_view ()) ~output_dir fmt f x
    else
      Js_dump_import_export.imports (initial_scope x.program) f
        (* Not be emitted in import statements *)
        (List.filter_map
           (fun (x : J.module_id) ->
             match x.dynamic_import with
             | true -> None
             | false ->
               Some
                 ( x.id,
                   Js_name_of_module_id.string_of_module_id x ~output_dir fmt,
                   is_default x.kind,
                   match x.kind with
                   | External {import_attributes} -> import_attributes
                   | _ -> None ))
           x.modules)
  in
  let () = P.at_least_two_lines f in
  if Js_ts_annot.enabled () then (
    Js_ts_annot.set_exports x.program.exports;
    match Js_ts_annot.header () with
    | "" -> ()
    | header ->
      P.string f header;
      P.newline f;
      P.at_least_two_lines f);
  let cxt =
    Js_dump.statements ~assignable:x.program.assignable true cxt f
      x.program.block
  in
  Js_dump_import_export.esmodule_export cxt f x.program.exports

let pp_deps_program ~(output_prefix : string)
    (kind : Js_packages_info.module_system) (program : J.deps_program)
    (f : Ext_pp.t) =
  !((Js_config.current ()).directives)
  |> List.iter (fun prim ->
      P.string f prim;
      P.newline f);
  if not !((Js_config.current ()).no_version_header) then (
    P.string f Config.header;
    P.newline f);

  if deps_program_is_empty program then (
    if Js_ts_annot.is_view () then Misc.fatal_error "TSX view cannot be empty";
    P.string f empty_explanation
    (* This is empty module, it won't be referred anywhere *))
  else
    let comments, program = extract_file_comments program in
    Ext_list.rev_iter comments (fun comment ->
        P.string f comment;
        P.newline f);
    let output_dir = Filename.dirname output_prefix in
    ignore
      (match kind with
      | Esmodule -> esmodule_program ~output_dir kind f program
      | Commonjs -> commonjs_program ~output_dir f program);
    P.newline f;
    P.string f
      (match program.side_effect with
      | None -> "/* No side effect */"
      | Some v -> Printf.sprintf "/* %s Not a pure module */" v);
    P.newline f;
    P.flush f ()

let dump_deps_program ~output_prefix kind x (oc : out_channel) =
  pp_deps_program ~output_prefix kind x (P.from_channel oc)
