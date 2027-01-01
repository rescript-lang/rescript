open Types
open Typedtree
open Lambda

type error = Circular_dependency of Ident.t

exception Error of Location.t * error
(* Reorder bindings to honor dependencies.  *)

(* Utilities for compiling "module rec" definitions *)

let undefined_location loc =
  let fname, line, char = Utf16_column.pos_info loc.Location.loc_start in
  let fname = Filename.basename fname in
  const
    (Const_block
       (Lambda.Blk_tuple, [const_string fname; const_int line; const_int char]))

let init_shape modl =
  (* The runtime reads and writes the fields by these names, so they are the
     names the fields have in JavaScript: [$$delete] for [delete]. *)
  let add_name x id =
    let js_name = Ext_ident.convert (Ident.name id) in
    Const_block (Blk_tuple, [x; const_string js_name])
  in
  let module_tag_info : Lambda.tag_info =
    Blk_constructor
      {
        name = "Module";
        num_nonconst = 2;
        runtime = Runtime_attributes.generated_block_runtime ~name:"Module";
      }
  in
  let value_tag_info : Lambda.tag_info =
    Blk_constructor
      {
        name = "Value";
        num_nonconst = 2;
        runtime = Runtime_attributes.generated_block_runtime ~name:"Value";
      }
  in
  let rec init_shape_mod env mty =
    match Mtype.scrape env mty with
    | Mty_ident _ -> raise Not_found
    | Mty_alias _ -> Const_block (value_tag_info, [const_module_alias])
    | Mty_signature sg ->
      Const_block
        (module_tag_info, [Const_block (Blk_tuple, init_shape_struct env sg)])
    | Mty_functor _ -> raise Not_found
  (* can we do better? *)
  and init_shape_struct env sg =
    match sg with
    | [] -> []
    | Sig_value (id, {val_kind = Val_reg; val_type = ty}) :: rem ->
      let is_function t =
        match t.desc with
        | Tarrow _ -> true
        | _ -> false
      in
      let init_v =
        match Ctype.expand_head env ty with
        | t when is_function t ->
          const_constructor (Runtime_attributes.generated_tag ~name:"Function")
        | _ -> raise Not_found
      in
      add_name init_v id :: init_shape_struct env rem
    | Sig_value (id, {val_kind = Val_prim {prim_kind = Kind_inline_const c}})
      :: rem ->
      (* The field of a constant is known before the module is defined *)
      let init_v =
        Const_block (value_tag_info, [Translcore.lambda_of_inline_const c])
      in
      add_name init_v id :: init_shape_struct env rem
    | Sig_value
        (_, {val_kind = Val_prim {prim_kind = Kind_intrinsic | Kind_external _}})
      :: rem ->
      init_shape_struct env rem
    | Sig_type (id, tdecl, _) :: rem ->
      init_shape_struct (Env.add_type ~check:false id tdecl env) rem
    | Sig_typext _ :: _ -> raise Not_found
    | Sig_module (id, md, _) :: rem ->
      add_name (init_shape_mod env md.md_type) id
      :: init_shape_struct
           (Env.add_module_declaration ~check:false id md env)
           rem
    | Sig_modtype (id, minfo) :: rem ->
      init_shape_struct (Env.add_modtype id minfo env) rem
  in
  try
    Some
      ( undefined_location modl.mod_loc,
        const (init_shape_mod modl.mod_env modl.mod_type) )
  with Not_found -> None

type binding_status = Undefined | Inprogress | Defined

let reorder_rec_bindings bindings =
  let id = Array.of_list (List.map (fun (id, _, _, _) -> id) bindings)
  and loc = Array.of_list (List.map (fun (_, loc, _, _) -> loc) bindings)
  and init = Array.of_list (List.map (fun (_, _, init, _) -> init) bindings)
  and rhs = Array.of_list (List.map (fun (_, _, _, rhs) -> rhs) bindings) in
  let fv = Array.map Lambda_traverse.free_variables rhs in
  let num_bindings = Array.length id in
  let status = Array.make num_bindings Undefined in
  let res = ref [] in
  let rec emit_binding i =
    match status.(i) with
    | Defined -> ()
    | Inprogress -> raise (Error (loc.(i), Circular_dependency id.(i)))
    | Undefined ->
      if init.(i) = None then (
        status.(i) <- Inprogress;
        for j = 0 to num_bindings - 1 do
          if Set_ident.mem id.(j) fv.(i) then emit_binding j
        done);
      res := (id.(i), init.(i), rhs.(i)) :: !res;
      status.(i) <- Defined
  in
  for i = 0 to num_bindings - 1 do
    match status.(i) with
    | Undefined -> emit_binding i
    | Inprogress -> assert false
    | Defined -> ()
  done;
  List.rev !res

type t = Lambda.t

(* Utilities for compiling "module rec" definitions *)

type loc = t

type shape = t

type binding = Ident.t * (loc * shape) option * t

(* A shape with no fields: the module has nothing to initialize and nothing to
   patch, so the runtime dummy and its update are both pointless. The right
   hand side still has to run for its effects. *)
let shape_is_empty (shape : Lambda.t) =
  match shape with
  | Lambda.Lconst (Const_block (_, [Const_block (_, [])])) -> true
  | _ -> false

let eval_rec_bindings_aux (bindings : binding list) (cont : t) : t =
  let rec bind_inits args acc =
    match args with
    | [] -> acc
    | (_id, None, _rhs) :: rem -> bind_inits rem acc
    | (id, Some (loc, shape), _rhs) :: rem ->
      let init =
        if shape_is_empty shape then Lambda.lambda_unit
        else Lambda.prim ~primitive:Pinit_mod ~args:[loc; shape] Location.none
      in
      Lambda.let_ Strict id init (bind_inits rem acc)
  in
  let rec bind_strict args acc =
    match args with
    | [] -> acc
    | (id, None, rhs) :: rem -> Lambda.let_ Strict id rhs (bind_strict rem acc)
    | (_id, Some _, _rhs) :: rem -> bind_strict rem acc
  in
  let rec patch_forwards args =
    match args with
    | [] -> cont
    | (_id, None, _rhs) :: rem -> patch_forwards rem
    | (id, Some (_loc, shape), rhs) :: rem ->
      let patch =
        if shape_is_empty shape then rhs
        else
          Lambda.prim ~primitive:Pupdate_mod
            ~args:[shape; var id; rhs]
            Location.none
      in
      seq patch (patch_forwards rem)
  in
  bind_inits bindings (bind_strict bindings (patch_forwards bindings))

(* collect all function declarations
    if the module creation is just a set of function declarations and consts,
    it is good
*)
let rec is_function_or_const_block (lam : Lambda.t) acc =
  match lam with
  | Lprim {primitive = Pmakeblock _; args; loc = _} ->
    List.for_all
      (fun x ->
        match x with
        | Lvar id -> Set_ident.mem id acc
        | Lfunction _ | Lconst _ -> true
        | _ -> false)
      args
  | Llet (_, id, Lfunction _, cont) ->
    is_function_or_const_block cont (Set_ident.add id acc)
  | Lletrec (bindings, cont) -> (
    let rec aux_bindings bindings acc =
      match bindings with
      | [] -> Some acc
      | (id, Lambda.Lfunction _) :: rest ->
        aux_bindings rest (Set_ident.add id acc)
      | (_, _) :: _ -> None
    in
    match aux_bindings bindings acc with
    | None -> false
    | Some acc -> is_function_or_const_block cont acc)
  | Llet (_, _, Lconst _, cont) -> is_function_or_const_block cont acc
  | Llet (_, id1, Lvar id2, cont) when Set_ident.mem id2 acc ->
    is_function_or_const_block cont (Set_ident.add id1 acc)
  | _ -> false

let is_strict_or_all_functions (xs : binding list) =
  List.for_all
    (fun (_, opt, rhs) ->
      match opt with
      | None -> true
      | _ -> is_function_or_const_block rhs Set_ident.empty)
    xs

(* Without such optimizations:

   {[
     module rec X : sig
       val f : int -> int
     end = struct
       let f x = x + 1
     end
     and Y : sig
       val f : int -> int
     end = struct
       let f x  = x + 2
     end
   ]}
   would generate such rawlambda:

   {[
     (setglobal Debug_tmp!
        (let
          (X/1002 = (#init_mod [0: "debug_tmp.ml" 15 6] [0: [0: [0: 0a "f"]]])
             Y/1003 = (#init_mod [0: "debug_tmp.ml" 20 6] [0: [0: [0: 0a "f"]]]))
            (seq
               (#update_mod [0: [0: [0: 0a "f"]]] X/1002
                  (let (f/1010 = (function x/1011 (+ x/1011 1)))
                       (makeblock 0/[f] f/1010)))
               (#update_mod [0: [0: [0: 0a "f"]]] Y/1003
                  (let (f/1012 = (function x/1013 (+ x/1013 2)))
                       (makeblock 0/[f] f/1012)))
               (makeblock 0/module/exports X/1002 Y/1003))))

   ]}
*)
let eval_rec_bindings (bindings : binding list) (cont : t) : t =
  if is_strict_or_all_functions bindings then
    Lambda_scc.bind_rec (List.map (fun (id, _, rhs) -> (id, rhs)) bindings) cont
  else eval_rec_bindings_aux bindings cont

let compile_recmodule compile_rhs bindings cont =
  eval_rec_bindings
    (reorder_rec_bindings
       (List.map
          (fun {mb_id = id; mb_expr = modl; mb_loc = loc; _} ->
            (id, modl.mod_loc, init_shape modl, compile_rhs id modl loc))
          bindings))
    cont

let report_error ppf = function
  | Circular_dependency id ->
    Format.fprintf ppf
      "@[Cannot safely evaluate the definition@ of the recursively-defined \
       module %a@]"
      Printtyp.ident id

let () =
  Loc_report.register_error_of_exn (function
    | Error (loc, err) ->
      Some (Loc_report.error_of_printer loc report_error err)
    | _ -> None)
