(* Copyright (C) 2015 - 2016 Bloomberg Finance L.P.
 * Copyright (C) 2017 - Hongbo Zhang, Authors of ReScript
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

let compile_group output_prefix (meta : Lam_stats.t) (x : Lam_group.t) :
    Js_output.t =
  match x with
  | Single (kind, id, lam) ->
    Lam_compile.compile_lambda ~output_prefix
      {
        continuation = Declare (kind, id);
        jmp_table = Lam_compile_context.empty_handler_map;
        switch_depth = 0;
        loop_stack = [];
        loop_label_counter = ref 0;
        meta;
      }
      lam
  | Recursive id_lams ->
    Lam_compile.compile_recursive_lets ~output_prefix
      {
        continuation = EffectCall Not_tail;
        jmp_table = Lam_compile_context.empty_handler_map;
        switch_depth = 0;
        loop_stack = [];
        loop_label_counter = ref 0;
        meta;
      }
      id_lams
  | Nop lam ->
    (* TODO: Side effect callls, log and see statistics *)
    Lam_compile.compile_lambda ~output_prefix
      {
        continuation = EffectCall Not_tail;
        jmp_table = Lam_compile_context.empty_handler_map;
        switch_depth = 0;
        loop_stack = [];
        loop_label_counter = ref 0;
        meta;
      }
      lam

(* When a toplevel group always throws, [Js_output.concat] drops every later
   group, and a [let] whose right-hand side throws compiles to the [throw]
   alone. The identifiers those groups bind are then undeclared, and an export
   list naming them is a JavaScript syntax error. This appends a declaration
   for each such exported identifier after the [throw]. *)
let declare_undeclared_exports (exports : Ident.t list) (block : J.block) :
    J.block =
  let declared =
    List.fold_left
      (fun acc (stmt : J.statement) ->
        match stmt.statement_desc with
        | Variable {ident} -> Set_ident.add ident acc
        | _ -> acc)
      Set_ident.empty block
  in
  block
  @ List.filter_map
      (fun id ->
        if Set_ident.mem id declared then None
        else Some (Js_stmt_make.declare_variable ~kind:Strict id))
      exports

(** Also need analyze its depenency is pure or not *)
let no_side_effects (rest : Lam_group.t list) : string option =
  rest
  |> List.find_map (fun (x : Lam_group.t) ->
      match x with
      | Single (kind, id, body) -> (
        match kind with
        | Strict | Variable ->
          if not @@ Lam_analysis.no_side_effects body then
            Some (Printf.sprintf "%s" id.name)
          else None
        | _ -> None)
      | Recursive bindings ->
        bindings
        |> List.find_map (fun (id, lam) ->
            if not @@ Lam_analysis.no_side_effects lam then
              Some (Printf.sprintf "%s" id.Ident.name)
            else None)
      | Nop lam ->
        if not @@ Lam_analysis.no_side_effects lam then Some ""
        else None (* TODO :*))

(* Export every nested [make] of the final signature under its flat name, see
   [Translmod.implementation]. The alias resolves the source path through
   toplevel aliases and known module blocks. When that ends at a toplevel
   binding, the alias names it ([let A$B$make = make]), which bundlers can
   drop when it is unused. When it ends at a module of another compilation
   unit, possibly awaited, the alias reads that unit's flat export
   ([let A$make = Other.B$make]), so a re-exported client component never
   reads [make] from a client reference. Otherwise it reads the value through
   the module objects. The paths carry the runtime field positions, which a
   coerced module block shares with its signature. *)
let flat_make_aliases (export_ids : Ident.t list)
    (paths : Translmod.flat_make_path list) (groups : Lam_group.t list) =
  if paths = [] then []
  else
    let group_map =
      List.fold_left
        (fun group_map (group : Lam_group.t) ->
          match group with
          | Single (_, id, lam) -> Map_ident.add id lam group_map
          | Recursive bindings ->
            List.fold_left
              (fun group_map (id, lam) -> Map_ident.add id lam group_map)
              group_map bindings
          | Nop _ -> group_map)
        Map_ident.empty groups
    in
    let rec access loc base fields =
      match fields with
      | [] -> base
      | {Translmod.pos; name} :: fields ->
        access loc
          (Lambda.prim
             ~primitive:(Lambda.Pfield (pos, Lambda.Fld_module {name}))
             ~args:[base] loc)
          fields
    in
    (* Reads only toplevel bindings and other compilation units, so it can be
       evaluated again in the alias. *)
    let rec is_path (lam : Lambda.t) =
      match lam with
      | Lvar id -> Map_ident.mem id group_map
      | Lglobal_module _ -> true
      | Lprim {primitive = Pfield (_, Fld_module _); args = [base]} ->
        is_path base
      | _ -> false
    in
    (* Follows toplevel bindings that hold a module or an alias, and reads of
       known module block fields. *)
    let rec resolve seen (lam : Lambda.t) =
      match lam with
      | Lvar id when not (Set_ident.mem id seen) -> (
        match Map_ident.find_opt id group_map with
        | Some
            (( Lvar _ | Lglobal_module _
             | Lprim {primitive = Pfield (_, Fld_module _) | Pmakeblock _} ) as
             bound) ->
          resolve (Set_ident.add id seen) bound
        | Some _ | None -> lam)
      | Lprim
          {
            primitive = Pfield (pos, Fld_module {name}) as primitive;
            args = [base];
            loc;
          } -> (
        match resolve seen base with
        | Lprim {primitive = Pmakeblock (Blk_module names); args}
          when List.nth_opt names pos = Some name ->
          resolve seen (List.nth args pos)
        | base -> Lambda.prim ~primitive ~args:[base] loc)
      | _ -> lam
    in
    let exported_modules =
      List.fold_left
        (fun modules id -> Map_string.add id.Ident.name id modules)
        Map_string.empty export_ids
    in
    (* Only export names can clash: the printer renames other bindings. *)
    let occupied_names =
      List.fold_left
        (fun occupied id ->
          Set_string.add (Ext_ident.convert id.Ident.name) occupied)
        Set_string.empty export_ids
    in
    let loc = Location.in_file (Loc_report.get_input_name ()) in
    List.rev @@ fst
    @@ List.fold_left
         (fun (aliases, occupied_names) path ->
           let names = List.map (fun {Translmod.name} -> name) path in
           let name = Translmod.flat_export_name names in
           let js_name = Ext_ident.convert name in
           if Set_string.mem js_name occupied_names then
             Loc_report.raise_errorf ~loc
               "Cannot export `%s` as `%s` because that name is already \
                exported."
               (String.concat "." names) name;
           match path with
           | {name = top} :: fields -> (
             match Map_string.find_opt top exported_modules with
             | Some top_id ->
               let read = access loc (Lambda.var top_id) fields in
               let resolved = resolve Set_ident.empty read in
               let alias = if is_path resolved then resolved else read in
               ( (Ident.create name, alias) :: aliases,
                 Set_string.add js_name occupied_names )
             | None ->
               Loc_report.raise_errorf ~loc
                 "Internal error: no export for module `%s` of `%s`." top
                 (String.concat "." names))
           | [] -> assert false)
         ([], occupied_names) paths

let is_awaited_unit (lam : Lambda.t) =
  match lam with
  | Lprim
      {
        primitive = Pawait;
        args = [Lprim {primitive = Pimport (Import_module {path = []})}];
      } ->
    true
  | _ -> false

(* See [Lam_stats.assignable]. *)
let assigned_variables (group : Lam_group.t) =
  match group with
  | Single (_, _, lam) | Nop lam -> Lambda_traverse.assigned_variables lam
  | Recursive bindings ->
    List.fold_left
      (fun acc (_, lam) ->
        Set_ident.union acc (Lambda_traverse.assigned_variables lam))
      Set_ident.empty bindings

(* See [Lam_stats.awaited_units]. *)
let awaited_units (groups : Lam_group.t list) =
  let units = ref Set_ident.empty in
  let rec collect (lam : Lambda.t) =
    (match lam with
    | Llet (_, id, bound, _) when is_awaited_unit bound ->
      units := Set_ident.add id !units
    | _ -> ());
    Lambda_traverse.iter collect lam
  in
  List.iter
    (fun (group : Lam_group.t) ->
      match group with
      | Single (_, id, lam) ->
        if is_awaited_unit lam then units := Set_ident.add id !units;
        collect lam
      | Recursive bindings -> List.iter (fun (_, lam) -> collect lam) bindings
      | Nop lam -> collect lam)
    groups;
  !units

(* The other compilation units this one refers to. Conversion used to drop
   [Lglobal_module] references and have module analysis add them back (see
   #3852); they are read off the Lambda term instead. A reference the
   optimizer deletes still has to be imported when the module it names is
   impure. A use of an [@inline] constant of another unit is a literal, so
   those units come from translation instead. *)
let required_modules ~inline_const_units (lam : Lambda.t) :
    unit Lam_module_ident.Hash_set.t =
  let required = Lam_module_ident.Hash_set.create 0 in
  List.iter
    (fun id -> Lam_module_ident.set_add required (Lam_module_ident.of_ml id))
    inline_const_units;
  let rec collect (lam : Lambda.t) =
    (match lam with
    | Lglobal_module id ->
      Lam_module_ident.set_add required (Lam_module_ident.of_ml id)
    | _ -> ());
    Lambda_traverse.iter collect lam
  in
  collect lam;
  required

(* The most inlining rounds a file gets, and the most times the facts are
   collected again after them. No file of the runtime, Belt and the tests
   changes in more than 5 rounds, but some code changes in every round: each
   round inlines one more level of a chain of functors applied one level at a
   time, and an arity can grow in each collection, as with a function that
   returns itself through an unboxed type. The cap bounds the work, and the
   code inlining makes, on such code. *)
let max_inline_rounds = 6

let compile ?on_optimized_lambda (output_prefix : string)
    ({
       lambda = lam;
       exports = export_idents;
       flat_make_paths;
       inline_const_units;
     } :
      Translmod.implementation) =
  let debug_ir = !((Js_config.current ()).debug_ir) in
  let diagnostics =
    if debug_ir then Some (Ir_diagnostics.create ~output_prefix) else None
  in
  let d ?(after_sroa = false) pass lam =
    (match diagnostics with
    | Some diagnostics ->
      Ir_diagnostics.dump_lam diagnostics ~pass lam;
      Ir_log.dwarn ~__POS__ "START CHECKING PASS %s@." pass
    | None -> ());
    if !((Js_config.current ()).check_lam) || debug_ir then (
      ignore
      @@ Lam_check.check
           ~file:(Loc_report.get_input_name ())
           ~pass ~after_sroa lam;
      if debug_ir then Ir_log.dwarn ~__POS__ "FINISH CHECKING PASS %s@." pass);
    lam
  in
  let j pass program =
    diagnostics
    |> Option.iter (fun diagnostics ->
        Ir_diagnostics.dump_js diagnostics ~pass program);
    program
  in
  let export_ident_sets = Set_ident.of_list export_idents in
  (* To make toplevel happy - reentrant for js-demo *)
  let () =
    if debug_ir then
      List.iter
        (fun (id : Ident.t) ->
          Ir_log.dwarn ~__POS__ "export idents: %s/%d" id.name id.stamp)
        export_idents;
    Lam_compile_env.reset ()
  in
  let may_required_modules = required_modules ~inline_const_units lam in
  let lam = d "initial" lam in
  let lam =
    Lam_pass_collapse_var_aliases.collapse ~exports:export_ident_sets lam
  in
  let lam = d "collapse_var_aliases" lam in
  let lam = Lam_pass_deep_flatten.deep_flatten lam in
  let lam = d "deep_flatten" lam in
  let lam = Lam_pass_exits.simplify_exits lam in
  let lam = d "simplify_exits" lam in
  let meta : Lam_stats.t =
    {
      (Lam_stats.make ~export_idents ~export_ident_sets) with
      raw_declared = Lam_analysis.raw_declared lam;
    }
  in
  (* Inlining rounds. Each collects what is known about the variables of the
     term, inlines with it, and brings the inlined code back to the shape the
     next round expects. They stop at the first round that leaves the term as
     it was, which the passes give back unchanged when they change nothing. *)
  let rec rounds round lam =
    ignore (Lam_pass_collect.collect_info meta lam : bool);
    if debug_ir then
      Ir_log.dwarn ~__POS__ "Before simplify_alias %d: %a@." round
        Lam_stats.print meta;
    let lam' =
      lam
      |> Lam_pass_remove_alias.simplify_alias meta
      |> d (Printf.sprintf "simplify_alias %d" round)
      |> Lam_pass_deep_flatten.deep_flatten
      |> d (Printf.sprintf "deep_flatten %d" round)
      |> Lam_pass_exits.simplify_exits
      |> d (Printf.sprintf "simplify_exits %d" round)
    in
    if lam' == lam || round = max_inline_rounds then lam'
    else rounds (round + 1) lam'
  in
  let lam = rounds 1 lam in
  (* Collecting again can refine what the last collection found without
     changing the term, such as the arity of a function defined before one it
     calls. Later passes and the [.cmj] use these arities. *)
  let rec collect_facts n =
    if n < max_inline_rounds && Lam_pass_collect.collect_info meta lam then
      collect_facts (n + 1)
  in
  collect_facts 0;
  let lam =
    lam |> Lam_pass_lets_dce.simplify_lets |> d "simplify_lets"
    |> Lam_pass_sroa.simplify |> d ~after_sroa:true "sroa"
    |> Lam_pass_exits.simplify_exits
    |> d ~after_sroa:true "simplify_exits after sroa"
    |> fun lam ->
    if debug_ir then
      Ir_log.dwarn ~__POS__ "Before coercion: %a@." Lam_stats.print meta;
    lam
  in

  (* Capture the final whole-term optimization result before export grouping
     and JavaScript lowering. The callback is absent in normal compilation. *)
  Option.iter (fun capture -> capture lam) on_optimized_lambda;
  let ({Lam_coercion.groups} as coerced_input), meta =
    Lam_coercion.coerce_and_group_big_lambda meta lam
  in

  let () =
    if debug_ir then (
      Ir_log.dwarn ~__POS__ "After coercion: %a@." Lam_stats.print meta;
      diagnostics
      |> Option.iter (fun diagnostics ->
          Ir_diagnostics.dump_groups diagnostics coerced_input.groups))
  in
  let maybe_pure = no_side_effects groups in
  (* Add the generated alias groups before JS lowering so regular export
     printing, tree shaking, and .cmj metadata all see the flat runtime value. *)
  let flat_aliases = flat_make_aliases meta.exports flat_make_paths groups in
  let flat_exports = List.map fst flat_aliases in
  let groups =
    groups
    @ List.map (fun (id, lam) -> Lam_group.Single (Alias, id, lam)) flat_aliases
  in
  let meta =
    {
      meta with
      awaited_units = awaited_units groups;
      assignable =
        List.fold_left
          (fun acc group -> Set_ident.union acc (assigned_variables group))
          Set_ident.empty groups;
      exports = meta.exports @ flat_exports;
      export_idents =
        List.fold_left
          (fun acc id -> Set_ident.add id acc)
          meta.export_idents flat_exports;
    }
  in
  let export_map =
    List.fold_left
      (fun acc (id, lam) -> Map_ident.add id lam acc)
      coerced_input.export_map flat_aliases
  in
  let () =
    if debug_ir then
      Ir_log.dwarn ~__POS__ "\n@[[TIME:]Pre-compile: %f@]@."
        (Sys.time () *. 1000.)
  in
  let body =
    let output =
      List.map (fun group -> compile_group output_prefix meta group) groups
      |> Js_output.concat
    in
    let block = Js_output.output_as_block output in
    if output.output_finished = True then
      declare_undeclared_exports meta.exports block
    else block
  in
  let () =
    if debug_ir then
      Ir_log.dwarn ~__POS__ "\n@[[TIME:]Post-compile: %f@]@."
        (Sys.time () *. 1000.)
  in
  let meta_exports = meta.exports in
  let export_set = Set_ident.of_list meta_exports in
  let js : J.program =
    {
      exports = meta_exports;
      export_set;
      assignable = meta.assignable;
      block = body;
    }
  in
  js |> j "initial" |> Js_pass_flatten.program |> j "flatten"
  |> Js_pass_tailcall_inline.tailcall_inline |> j "inline_and_shake"
  |> Js_pass_record_rest.program |> j "record_rest"
  |> Js_pass_flatten_and_mark_dead.program |> j "flatten_and_mark_dead"
  (* After the passes that add bindings, so that a JS global read in one of
     them, as in [let t_0 = t_0], is not captured by the binding *)
  |> Js_pass_external_shadow.program
       ~imports:
         (if !((Js_config.current ()).all_module_aliases) then []
          else Lam_compile_env.side_effect_modules may_required_modules)
  |> j "external_shadow" |> Js_shake.shake_program |> j "shake"
  |> fun (program : J.program) ->
  let external_module_ids : Lam_module_ident.t list =
    if !((Js_config.current ()).all_module_aliases) then []
    else
      let hard_deps = Js_fold_basic.calculate_hard_dependencies program.block in
      Lam_compile_env.populate_required_modules may_required_modules hard_deps;
      Ext_list.sort_via_array
        (Lam_module_ident.Hash_set.fold
           (fun id () acc -> id :: acc)
           hard_deps [])
        (fun id1 id2 ->
          match
            Ext_string.compare
              (Lam_module_ident.name id1)
              (Lam_module_ident.name id2)
          with
          | 0 -> Lam_module_ident.compare_same_name id1 id2
          | c -> c)
  in
  let effect_ =
    Lam_stats_export.get_dependent_module_effect maybe_pure external_module_ids
  in
  let v : Js_cmj_format.t =
    Lam_stats_export.export_to_cmj meta effect_ export_map
      (Ext_filename.case output_prefix)
  in
  (* After the export, which reports warning 113. *)
  Warnings.check_fatal ();
  if not !((Clflags.current ()).dont_write_files) then
    Js_cmj_format.to_file
      ~check_exists:(not !((Js_config.current ()).force_cmj))
      (output_prefix ^ Literals.suffix_cmj)
      v;
  {J.program; side_effect = effect_; modules = external_module_ids}

let ( // ) = Filename.concat

let remove_stale_source_map ?(remove_stale_map = true) target_file =
  if remove_stale_map && not !((Clflags.current ()).dont_write_files) then
    Misc.remove_file (target_file ^ ".map")

(* Where a program is printed: the request's stdout, or a buffer that becomes
   the output file. *)
type sink = {printer: Ext_pp.t; add_string: string -> unit}

let channel_sink ~track_positions channel =
  {
    printer = Ext_pp.from_channel ~track_positions channel;
    add_string = output_string channel;
  }

let buffer_sink ~track_positions buffer =
  {
    printer = Ext_pp.from_buffer ~track_positions buffer;
    add_string = Buffer.add_string buffer;
  }

let dump_deps_program_with_source_map ?(remove_stale_map = true) ~target_file
    ~output_prefix module_system lambda_output sink =
  let builder =
    Js_source_map.make ~generated_file:target_file
      ~source_root:!((Js_config.current ()).source_map_root)
      ~sources_content:!((Js_config.current ()).source_map_sources_content)
  in
  Js_source_map.with_builder builder (fun () ->
      Js_dump_program.pp_deps_program ~output_prefix module_system lambda_output
        sink.printer);
  match !((Js_config.current ()).source_map) with
  | Linked ->
    let json = Js_source_map.json builder in
    sink.add_string
      (Js_source_map.linked_comment ~map_file:(target_file ^ ".map"));
    File_io.write_file (target_file ^ ".map") json
  | Hidden ->
    File_io.write_file (target_file ^ ".map") (Js_source_map.json builder)
  | Inline ->
    sink.add_string
      (Js_source_map.inline_comment ~json:(Js_source_map.json builder));
    remove_stale_source_map ~remove_stale_map target_file
  | No_source_map -> ()

let lambda_as_module (lambda_output : J.deps_program) (output_prefix : string) :
    unit =
  let package_info = Js_packages_state.get_packages_info () in
  if Js_packages_info.is_empty package_info then
    match !((Js_config.current ()).source_map) with
    | Inline ->
      let target_file =
        Ext_namespace.change_ext_ns_suffix
          (Filename.basename output_prefix)
          Literals.suffix_js
      in
      dump_deps_program_with_source_map ~remove_stale_map:false ~target_file
        ~output_prefix Commonjs lambda_output
        (channel_sink ~track_positions:true
           (Compiler_request_output.stdout_channel ()))
    | _ ->
      Js_dump_program.dump_deps_program ~output_prefix Commonjs lambda_output
        (Compiler_request_output.stdout_channel ())
  else
    Js_packages_info.iter package_info (fun {module_system; path; suffix} ->
        let suffix =
          if Js_ts_annot.is_view () then (
            if module_system <> Js_packages_info.Esmodule then
              Misc.fatal_error "TSX view requires an ES module output";
            ".tsx")
          else if !((Js_config.current ()).emit_ts) then Js_ts_annot.ts_suffix suffix
          else suffix
        in
        let basename =
          Ext_namespace.change_ext_ns_suffix
            (Filename.basename output_prefix)
            suffix
        in
        let target_file =
          Ext_path.package_dir () // path
          // basename (* #913 only generate little-case js file *)
        in
        if not !((Clflags.current ()).dont_write_files) then (
          let buffer = Buffer.create 4096 in
          (match !((Js_config.current ()).source_map) with
          | No_source_map ->
            Js_dump_program.pp_deps_program ~output_prefix module_system
              lambda_output
              (Ext_pp.from_buffer buffer);
            remove_stale_source_map target_file
          | Linked | Inline | Hidden ->
            dump_deps_program_with_source_map ~target_file ~output_prefix
              module_system lambda_output
              (buffer_sink ~track_positions:true buffer));
          Build_file_store.write target_file (Buffer.contents buffer)))

(* We can use {!Env.current_unit = "Pervasives"} to tell if it is some specific module,
    We need handle some definitions in standard libraries in a special way, most are io specific,
    includes {!Pervasives.stdin, Pervasives.stdout, Pervasives.stderr}

    However, use filename instead of {!Env.current_unit} is more honest, since node-js module system is coupled with the file name
*)
