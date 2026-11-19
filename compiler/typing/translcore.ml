(**************************************************************************)
(*                                                                        *)
(*                                 OCaml                                  *)
(*                                                                        *)
(*             Xavier Leroy, projet Cristal, INRIA Rocquencourt           *)
(*                                                                        *)
(*   Copyright 1996 Institut National de Recherche en Informatique et     *)
(*     en Automatique.                                                    *)
(*                                                                        *)
(*   All rights reserved.  This file is distributed under the terms of    *)
(*   the GNU Lesser General Public License version 2.1, with the          *)
(*   special exception on linking described in the file LICENSE.          *)
(*                                                                        *)
(**************************************************************************)

(* Translation from typed abstract syntax to lambda terms,
   for the core language *)

open Asttypes
open Primitive
open Types
open Typedtree
open Typeopt
open Lambda

type error = Unknown_builtin_primitive of string

exception Error of Location.t * error

(* Forward declaration -- to be filled in by Translmod.transl_module *)
let transl_module =
  ref
    (fun _cc _rootpath _modl -> assert false
      : module_coercion -> Path.t option -> module_expr -> Lambda.t)

(* Number of payload-carrying constructors of the variant declaring
   [cstr]; part of the runtime representation of its blocks *)
let num_nonconst_constructors (cstr : Types.constructor_description) =
  Variant_runtime.num_blocks (Datarepr.constructor_variant cstr)

(* Compile an exception/extension definition *)

let transl_extension_constructor env path ext =
  let name =
    match path (*!Clflags.for_package*) with
    | None -> Ident.name ext.ext_id
    | Some p -> Path.name p
  in
  let loc = ext.ext_loc in
  match ext.ext_kind with
  | Text_decl _ -> prim ~primitive:(Pcreate_extension name) ~args:[] loc
  | Text_rebind (path, _lid) -> Transl_path.transl_extension_path ~loc env path

(* Translation of primitives *)

let builtin_of_lowering (l : Unified_ops.lowering) : Lambda.builtin =
  match l with
  | Lower p -> Primitive p
  | Pass_through -> Eliminated Identity

(** This is ad-hoc translation for unifying specific primitive operations
     See [Unified_ops] module for detailed explanation.
  *)
let translate_unified_ops (prim : Primitive.description) (env : Env.t)
    (lhs_type : type_expr) : Lambda.builtin option =
  (* lhs_type is already unified in type-level *)
  let entry = Hashtbl.find_opt Unified_ops.index_by_name prim.prim_name in
  let lowering =
    match entry with
    | Some {specialization} -> (
      match specialization with
      | {int}
        when is_base_type env lhs_type Predef.path_int
             || maybe_pointer_type env lhs_type = Immediate ->
        Some int
      | {float = Some float} when is_base_type env lhs_type Predef.path_float ->
        Some float
      | {bigint = Some bigint} when is_base_type env lhs_type Predef.path_bigint
        ->
        Some bigint
      | {string = Some string} when is_base_type env lhs_type Predef.path_string
        ->
        Some string
      | {bool = Some bool} when is_base_type env lhs_type Predef.path_bool ->
        Some bool
      | {int} -> Some int)
    | _ -> None
  in
  Option.map builtin_of_lowering lowering

type specialized = {
  objcomp: Lambda.primitive;
  intcomp: Lambda.primitive;
  boolcomp: Lambda.primitive;
  floatcomp: Lambda.primitive;
  stringcomp: Lambda.primitive;
  bigintcomp: Lambda.primitive;
  simplify_constant_constructor: bool;
}

let comparisons_table =
  Misc.create_hashtable
    [|
      ( "%equal",
        {
          objcomp = Pobjcomp Ceq;
          intcomp = Pintcomp Ceq;
          boolcomp = Pboolcomp Ceq;
          floatcomp = Pfloatcomp Ceq;
          stringcomp = Pstringcomp Ceq;
          bigintcomp = Pbigintcomp Ceq;
          simplify_constant_constructor = true;
        } );
      ( "%notequal",
        {
          objcomp = Pobjcomp Cneq;
          intcomp = Pintcomp Cneq;
          boolcomp = Pboolcomp Cneq;
          floatcomp = Pfloatcomp Cneq;
          stringcomp = Pstringcomp Cneq;
          bigintcomp = Pbigintcomp Cneq;
          simplify_constant_constructor = true;
        } );
      ( "%lessthan",
        {
          objcomp = Pobjcomp Clt;
          intcomp = Pintcomp Clt;
          boolcomp = Pboolcomp Clt;
          floatcomp = Pfloatcomp Clt;
          stringcomp = Pstringcomp Clt;
          bigintcomp = Pbigintcomp Clt;
          simplify_constant_constructor = false;
        } );
      ( "%greaterthan",
        {
          objcomp = Pobjcomp Cgt;
          intcomp = Pintcomp Cgt;
          boolcomp = Pboolcomp Cgt;
          floatcomp = Pfloatcomp Cgt;
          stringcomp = Pstringcomp Cgt;
          bigintcomp = Pbigintcomp Cgt;
          simplify_constant_constructor = false;
        } );
      ( "%lessequal",
        {
          objcomp = Pobjcomp Cle;
          intcomp = Pintcomp Cle;
          boolcomp = Pboolcomp Cle;
          floatcomp = Pfloatcomp Cle;
          stringcomp = Pstringcomp Cle;
          bigintcomp = Pbigintcomp Cle;
          simplify_constant_constructor = false;
        } );
      ( "%greaterequal",
        {
          objcomp = Pobjcomp Cge;
          intcomp = Pintcomp Cge;
          boolcomp = Pboolcomp Cge;
          floatcomp = Pfloatcomp Cge;
          stringcomp = Pstringcomp Cge;
          bigintcomp = Pbigintcomp Cge;
          simplify_constant_constructor = false;
        } );
      ( "%compare",
        {
          objcomp = Pobjorder;
          intcomp = Pintorder;
          boolcomp = Pboolorder;
          floatcomp = Pfloatorder;
          stringcomp = Pstringorder;
          bigintcomp = Pbigintorder;
          simplify_constant_constructor = false;
        } );
      ( "%max",
        {
          objcomp = Pobjmax;
          intcomp = Pintmax;
          boolcomp = Pboolmax;
          floatcomp = Pfloatmax;
          stringcomp = Pstringmax;
          bigintcomp = Pbigintmax;
          simplify_constant_constructor = false;
        } );
      ( "%min",
        {
          objcomp = Pobjmin;
          intcomp = Pintmin;
          boolcomp = Pboolmin;
          floatcomp = Pfloatmin;
          stringcomp = Pstringmin;
          bigintcomp = Pbigintmin;
          simplify_constant_constructor = false;
        } );
      ( "%equal_null",
        {
          objcomp = Pobjcomp Ceq;
          intcomp = Pintcomp Ceq;
          boolcomp = Pboolcomp Ceq;
          floatcomp = Pfloatcomp Ceq;
          stringcomp = Pstringcomp Ceq;
          bigintcomp = Pbigintcomp Ceq;
          simplify_constant_constructor = false;
        } );
      ( "%equal_undefined",
        {
          objcomp = Pobjcomp Ceq;
          intcomp = Pintcomp Ceq;
          boolcomp = Pboolcomp Ceq;
          floatcomp = Pfloatcomp Ceq;
          stringcomp = Pstringcomp Ceq;
          bigintcomp = Pbigintcomp Ceq;
          simplify_constant_constructor = false;
        } );
      ( "%equal_nullable",
        {
          objcomp = Pobjcomp Ceq;
          intcomp = Pintcomp Ceq;
          boolcomp = Pboolcomp Ceq;
          floatcomp = Pfloatcomp Ceq;
          stringcomp = Pstringcomp Ceq;
          bigintcomp = Pbigintcomp Ceq;
          simplify_constant_constructor = false;
        } );
      (* FIXME: Core compatibility *)
      ( "%bs_min",
        {
          objcomp = Pobjmin;
          intcomp = Pintmin;
          boolcomp = Pboolmin;
          floatcomp = Pfloatmin;
          stringcomp = Pstringmin;
          bigintcomp = Pbigintmin;
          simplify_constant_constructor = false;
        } );
      ( "%bs_max",
        {
          objcomp = Pobjmax;
          intcomp = Pintmax;
          boolcomp = Pboolmax;
          floatcomp = Pfloatmax;
          stringcomp = Pstringmax;
          bigintcomp = Pbigintmax;
          simplify_constant_constructor = false;
        } );
    |]

(* Builtins with no primitive form: [Lambda.mk_builtin] erases them at
   translation. *)
let erased_builtins : (string * Lambda.builtin) array =
  [|
    ("%identity", Eliminated Identity);
    ("%component_identity", Eliminated Identity);
    ("%ignore", Eliminated Ignore);
    ("%null", Constant Const_js_null);
    ("%undefined", Constant (Const_js_undefined {is_unit = false}));
    (* FIXME: Core compatibility *)
    ("#null", Constant Const_js_null);
    ("#undefined", Constant (Const_js_undefined {is_unit = false}));
  |]

let primitive_builtins : (string * Lambda.builtin) array =
  Array.map
    (fun (name, p) -> (name, Lambda.Primitive p))
    [|
      (* BEGIN Triples for  ref data type *)
      ("%makeref", Pmakeblock Lambda.ref_tag_info);
      ("%refset", Psetfield (0, Lambda.ref_field_set_info));
      (* Finish Triples for  ref data type *)
      ("%field0", Pfield (0, Fld_tuple));
      ("%field1", Pfield (1, Fld_tuple));
      ("%obj_tag", Pobjtag);
      ("%obj_size", Pobjsize);
      ("%obj_get_field", Parrayrefu);
      ("%obj_set_field", Parraysetu);
      ("%raise", Praise);
      (* bool primitives *)
      ("%sequand", Psequand);
      ("%sequor", Psequor);
      ("%boolnot", Pnot);
      ("%boolorder", Pboolorder);
      ("%boolmin", Pboolmin);
      ("%boolmax", Pboolmax);
      (* int primitives *)
      ("%negint", Pnegint);
      ("%addint", Paddint);
      ("%subint", Psubint);
      ("%mulint", Pmulint);
      ("%divint", Pdivint);
      ("%modint", Pmodint);
      ("%bitnot_int", Pnotint);
      ("%andint", Pandint);
      ("%orint", Porint);
      ("%xorint", Pxorint);
      ("%lslint", Plslint);
      ("%lsrint", Plsrint);
      ("%asrint", Pasrint);
      ("%eq", Pintcomp Ceq);
      ("%noteq", Pintcomp Cneq);
      ("%ltint", Pintcomp Clt);
      ("%leint", Pintcomp Cle);
      ("%gtint", Pintcomp Cgt);
      ("%geint", Pintcomp Cge);
      ("%intorder", Pintorder);
      ("%intmin", Pintmin);
      ("%intmax", Pintmax);
      (* float primitives *)
      ("%negfloat", Pnegfloat);
      ("%addfloat", Paddfloat);
      ("%subfloat", Psubfloat);
      ("%mulfloat", Pmulfloat);
      ("%divfloat", Pdivfloat);
      ("%modfloat", Pmodfloat);
      ("%eqfloat", Pfloatcomp Ceq);
      ("%noteqfloat", Pfloatcomp Cneq);
      ("%ltfloat", Pfloatcomp Clt);
      ("%lefloat", Pfloatcomp Cle);
      ("%gtfloat", Pfloatcomp Cgt);
      ("%gefloat", Pfloatcomp Cge);
      ("%floatorder", Pfloatorder);
      ("%floatmin", Pfloatmin);
      ("%floatmax", Pfloatmax);
      (* bigint primitives *)
      ("%negbigint", Pnegbigint);
      ("%addbigint", Paddbigint);
      ("%subbigint", Psubbigint);
      ("%mulbigint", Pmulbigint);
      ("%divbigint", Pdivbigint);
      ("%powbigint", Ppowbigint);
      ("%modbigint", Pmodbigint);
      ("%eqbigint", Pbigintcomp Ceq);
      ("%noteqbigint", Pbigintcomp Cneq);
      ("%ltbigint", Pbigintcomp Clt);
      ("%lebigint", Pbigintcomp Cle);
      ("%gtbigint", Pbigintcomp Cgt);
      ("%gebigint", Pbigintcomp Cge);
      ("%bitnot_bigint", Pnotbigint);
      ("%andbigint", Pandbigint);
      ("%orbigint", Porbigint);
      ("%xorbigint", Pxorbigint);
      ("%lslbigint", Plslbigint);
      ("%asrbigint", Pasrbigint);
      ("%bigintorder", Pbigintorder);
      ("%bigintmin", Pbigintmin);
      ("%bigintmax", Pbigintmax);
      (* string primitives *)
      ("%string_length", Pstringlength);
      ("%string_safe_get", Pstringrefs);
      ("%string_unsafe_get", Pstringrefu);
      ("%stringorder", Pstringorder);
      ("%stringmin", Pstringmin);
      ("%stringmax", Pstringmax);
      ("%string_concat", Pstringadd);
      (* array primitives *)
      ("%array_length", Parraylength);
      ("%array_safe_get", Parrayrefs);
      ("%array_unsafe_get", Parrayrefu);
      ("%array_unsafe_set", Parraysetu);
      (* dict primitives *)
      ("%makedict", Pmakedict);
      ("%dict_has", Pdict_has);
      (* promise *)
      ("%await", Pawait);
      (* module *)
      (* hash *)
      ("%hash", Phash);
      ("%hash_mix_int", Phash_mixint);
      ("%hash_mix_string", Phash_mixstring);
      ("%hash_final_mix", Phash_finalmix);
      (* etc *)
      ("%typeof", Ptypeof);
      ("%debugger", Pdebugger);
      ("%intoffloat", Pintoffloat);
      ("%floatofint", Pfloatofint);
      ("%unsafe_eq", Pjscomp Ceq);
      ("%unsafe_neq", Pjscomp Cneq);
      ("%unsafe_lt", Pjscomp Clt);
      ("%unsafe_le", Pjscomp Cle);
      ("%unsafe_gt", Pjscomp Cgt);
      ("%unsafe_ge", Pjscomp Cge);
      ("%is_nullable", Pis_null_undefined);
      ("%makemutablelist", Pmakelist);
      ("%unsafe_to_method", Pjs_fn_method);
      (* Compiler internals, never expose to ReScript files *)
      (* FIXME: Core compatibility *)
      ("#typeof", Ptypeof);
      ("#is_nullable", Pis_null_undefined);
      ("#null_to_opt", Pnull_to_opt);
      ("#nullable_to_opt", Pnull_undefined_to_opt);
      ("#makemutablelist", Pmakelist);
    |]

let builtins_table : (string, Lambda.builtin) Hashtbl.t =
  Misc.create_hashtable (Array.append erased_builtins primitive_builtins)

let find_builtin prim_name = Hashtbl.find builtins_table prim_name

let specialize_comparison
    ({objcomp; intcomp; floatcomp; stringcomp; bigintcomp; boolcomp} :
      specialized) env ty =
  match () with
  | ()
    when is_base_type env ty Predef.path_int
         || maybe_pointer_type env ty = Immediate ->
    intcomp
  | () when is_base_type env ty Predef.path_float -> floatcomp
  | () when is_base_type env ty Predef.path_string -> stringcomp
  | () when is_base_type env ty Predef.path_bigint -> bigintcomp
  | () when is_base_type env ty Predef.path_bool -> boolcomp
  | () -> objcomp

(* Specialize a primitive from available type information,
   raise Not_found if primitive is unknown *)

let specialize_typed_primitive p env ty (* ~has_constant_constructor *) =
  let fn_expr = is_function_type env ty in
  let unified =
    match fn_expr with
    | Some (lhs, _) -> translate_unified_ops p env lhs
    | None -> None
  in
  match unified with
  | Some builtin -> builtin
  | None -> (
    try
      let table = Hashtbl.find comparisons_table p.prim_name in
      match fn_expr with
      | Some (lhs, _rhs) -> Primitive (specialize_comparison table env lhs)
      | None -> Primitive table.objcomp
    with Not_found -> find_builtin p.prim_name)

(* Only unified operators and comparisons read the primitive's type, so the
   others skip scraping it (a copy of the whole function type) when it is a
   function type: scraping one then looks nothing up (only a [Tconstr] head
   is expanded, and only a [Tconstr] result is looked up), so the copy is
   all the skipped work. *)
let specialize_primitive p env ty =
  match (Btype.repr ty).desc with
  | Tarrow _
    when not
           (Hashtbl.mem Unified_ops.index_by_name p.prim_name
           || Hashtbl.mem comparisons_table p.prim_name) ->
    find_builtin p.prim_name
  | _ -> specialize_typed_primitive p env ty

(* [is_unit] excluded: unit shares the undefined constant but is not a
   [%null] / [%undefined] literal, and comparing it never suppressed the
   warning. *)
let is_null_undefined_constant = function
  | Lconst (Const_js_null | Const_js_undefined {is_unit = false}) -> true
  | _ -> false

let warn_polymorphic_comparison loc (builtin : Lambda.builtin) args =
  match (builtin, args) with
  | Primitive (Pobjcomp (Ceq | Cneq)), [arg1; arg2]
    when is_null_undefined_constant arg1 || is_null_undefined_constant arg2 ->
    ()
  | Primitive (Pobjcomp _ | Pobjorder | Pobjmin | Pobjmax), _ ->
    Loc_report.prerr_warning loc Warnings.Bs_polymorphic_comparison
  | _ -> ()

(* Expansion of an external declaration: the final FFI form is produced
   here, at translation, from the structured spec. *)

let lambda_of_inline_const (c : External_ffi_types.inline_const) :
    Lambda.structured_constant =
  match c with
  | External_ffi_types.Const_string s -> Const_string s
  | Const_bool true -> Const_js_true
  | Const_bool false -> Const_js_false
  | Const_int i -> Const_int i
  | Const_bigint {positive; digits} -> Const_bigint (positive, digits)
  | Const_float f -> Const_float f

(* The argument of the dynamic-import primitive is a module reference,
   never an expression: resolve it here, at translation, from the typedtree.
   The backend emits [import("path")[.then(m => m.<name>)]] directly from
   the resolved source. *)
let import_source_of_arg (arg : Typedtree.expression) : Lambda.import_source =
  let unsupported loc =
    Loc_report.raise_errorf ~loc
      "Invalid argument: unsupported argument to dynamic import. If you \
       believe this should be supported, please open an issue."
  in
  let of_global_path ?(is_module = false) loc env (path : Path.t) :
      Lambda.import_source =
    (* a module path is normalized fully (resolving a final alias hop such
       as a namespace's [module List = Stdlib_List]); a value path
       normalizes its module prefix, like [Transl_path.transl_value_path] *)
    let path =
      if is_module then Env.normalize_path (Some loc) env path
      else Env.normalize_path_prefix (Some loc) env path
    in
    let rec segments (p : Path.t) acc =
      match p with
      | Pident id -> if Ident.persistent id then Some (id, acc) else None
      | Pdot (p, name, _) -> segments p (name :: acc)
      | Papply _ -> None
    in
    match segments path [] with
    | Some (module_, path) -> Import_module {module_; path}
    | None ->
      Loc_report.raise_errorf ~loc
        "Invalid argument: Dynamic import requires a module or module value \
         that is a file as argument. Passing a value or local module is not \
         allowed."
  in
  let rec module_path (me : Typedtree.module_expr) =
    match me.mod_desc with
    | Tmod_ident (path, _) -> Some path
    | Tmod_constraint (me, _, _, _) -> module_path me
    | _ -> None
  in
  match arg.exp_desc with
  | Texp_pack me -> (
    match module_path me with
    | Some path -> of_global_path ~is_module:true arg.exp_loc me.mod_env path
    | None -> unsupported arg.exp_loc)
  | Texp_ident (_, _, {val_kind = Val_prim {prim_kind; prim_name}}) -> (
    match prim_kind with
    | Kind_external
        (Ffi_bs (_, _, {kind = Decl_val {name}; module_; scopes; _})) -> (
      match module_ with
      | Some (Module_named emn) ->
        (* the external's value lives at [module.<scopes>.<name>] *)
        Import_external {module_ = emn; path = scopes @ [name]}
      | Some Module_itself ->
        Import_external
          {
            module_ =
              {
                bundle = prim_name;
                module_bind_name = Phint_nothing;
                import_attributes = None;
              };
            path = [];
          }
      | None -> unsupported arg.exp_loc)
    | _ -> unsupported arg.exp_loc)
  | Texp_ident (_, _, {val_attributes})
    when Primitive.has_relative_external_attr val_attributes ->
    (* Its own file exports the external as a value, which imports the
       module statically, so a dynamic import would load nothing lazily. *)
    Loc_report.raise_errorf ~loc:arg.exp_loc
      "Invalid argument: an external with a relative path cannot be imported \
       dynamically in its own file, because the file already imports its \
       module statically. Move the external to a file of its own and import \
       its value from that file."
  | Texp_ident (path, _, _) -> of_global_path arg.exp_loc arg.exp_env path
  | _ -> unsupported arg.exp_loc

(* Does the external's declared type return unit? Decides whether the JS
   call's result is replaced by unit. Computed from the declared scheme so
   it is stable across use sites; aliases of unit count as unit. *)
let external_returns_unit env (p : Primitive.description) (val_type : type_expr)
    =
  let result_type =
    if p.prim_arity = 0 then val_type
    else
      match (Ctype.expand_head env val_type).desc with
      | Tarrow (_, ret) -> ret
      | _ -> val_type
  in
  is_base_type env result_type Predef.path_unit

let external_result_wrap loc (result_type : External_ffi_types.return_wrapper)
    ~returns_unit result =
  match result_type with
  | Return_unset when returns_unit -> seq result (const const_unit)
  | Return_null_to_opt -> prim ~primitive:Pnull_to_opt ~args:[result] loc
  | Return_null_undefined_to_opt ->
    prim ~primitive:Pnull_undefined_to_opt ~args:[result] loc
  | Return_unset | Return_identity -> result

(* Does importing this external as a value require the FFI adaptation a
   direct call would apply? Identity bindings (and pure unit-return
   conventions) hand out the raw JS value; adapters whose absence is
   observably wrong at the import's call sites get a wrapper. *)
let external_import_needs_adaptation (arg_types : External_arg_spec.params)
    (decl : External_ffi_types.external_decl)
    (return_wrapper : External_ffi_types.return_wrapper) =
  decl.variadic
  || (match return_wrapper with
    | Return_null_to_opt | Return_null_undefined_to_opt -> true
    | Return_unset | Return_identity -> false)
  || List.exists
       (fun ({arg_type; arg_label} : External_arg_spec.param) ->
         (match arg_type with
           | Nothing | Extern_unit -> false
           | Poly_var_string _ | Poly_var _ | Int _ | Arg_cst _ | Ignore
           | Unwrap ->
             true)
         ||
         match arg_label with
         | Arg_optional -> true
         | Arg_label | Arg_empty -> false)
       arg_types

(* [import(f)] where [f]'s binding needs adaptation lowers to

     import("module").then(m => (a1 .. an) => <adapted call of m.<f>>)

   so the imported value honestly has the external's ReScript type. The
   [.then] is itself a send, and the adapted call is a send on the awaited
   module (a get for an arity-0 value), reusing the ordinary FFI call
   machinery - including scope-chain access on the receiver. *)
let transl_adapted_external_import loc env
    ~(emn : External_ffi_types.external_module_name) ~name ~scopes ~variadic
    ~(arg_types : External_arg_spec.params) ~return_wrapper
    (p : Primitive.description) (val_type : type_expr) : Lambda.t =
  let returns_unit = external_returns_unit env p val_type in
  let send_call receiver args (kind : External_ffi_types.decl_kind) =
    prim
      ~primitive:
        (Pjs_call
           {
             prim_name = name;
             arg_types = External_arg_spec.dummy :: arg_types;
             ffi =
               {
                 kind;
                 module_ = None;
                 scopes;
                 variadic;
                 effective_arity = List.length arg_types + 1;
               };
           })
      ~args:(receiver :: args) loc
  in
  let m = Ident.create "m" in
  let adapted_value =
    if p.prim_arity = 0 then
      external_result_wrap loc return_wrapper ~returns_unit
        (send_call (var m) [] (Decl_get {name}))
    else
      let params =
        List.init p.prim_arity (fun i ->
            Ident.create ("prim" ^ string_of_int i))
      in
      function_ ~loc ~attr:default_function_attribute ~params
        ~body:
          (external_result_wrap loc return_wrapper ~returns_unit
             (send_call (var m)
                (List.map (fun i -> var i) params)
                (Decl_send {name})))
  in
  let callback =
    function_ ~loc ~attr:default_function_attribute ~params:[m]
      ~body:adapted_value
  in
  prim
    ~primitive:
      (Pjs_call
         {
           prim_name = "then";
           arg_types = [External_arg_spec.dummy; External_arg_spec.dummy];
           ffi =
             {
               kind = Decl_send {name = "then"};
               module_ = None;
               scopes = [];
               variadic = false;
               effective_arity = 2;
             };
         })
    ~args:
      [
        prim
          ~primitive:(Pimport (Import_external {module_ = emn; path = []}))
          ~args:[] loc;
        callback;
      ]
    loc

let transl_dynamic_import loc (arg : Typedtree.expression) : Lambda.t =
  match arg.exp_desc with
  | Texp_ident
      ( _,
        _,
        {
          val_kind =
            Val_prim
              ({
                 prim_kind =
                   Kind_external
                     (Ffi_bs
                        ( arg_types,
                          return_wrapper,
                          ({
                             kind = Decl_val {name};
                             module_ = Some (Module_named emn);
                             scopes;
                             variadic;
                             _;
                           } as decl) ));
               } as p);
          val_type;
        } )
    when external_import_needs_adaptation arg_types decl return_wrapper ->
    transl_adapted_external_import loc arg.exp_env ~emn ~name ~scopes ~variadic
      ~arg_types ~return_wrapper p val_type
  | _ -> prim ~primitive:(Pimport (import_source_of_arg arg)) ~args:[] loc

let transl_external_application loc env (p : Primitive.description)
    ~(val_type : type_expr) argl : Lambda.t =
  match p.prim_kind with
  | Kind_inline_const c -> const (lambda_of_inline_const c)
  | Kind_external (Ffi_obj_create labels) ->
    prim ~primitive:(Pjs_object_create labels) ~args:argl loc
  | Kind_external (Ffi_bs (arg_types, result_type, decl)) ->
    external_result_wrap loc result_type
      ~returns_unit:(external_returns_unit env p val_type)
      (prim
         ~primitive:(Pjs_call {prim_name = p.prim_name; arg_types; ffi = decl})
         ~args:argl loc)
  | Kind_intrinsic ->
    Loc_report.raise_errorf ~loc
      "@{<error>Error:@} internal error, using unrecognized primitive %s"
      p.prim_name

(* Compile-time source location (`__LOC__` / `%loc_*`). Lowered here so
   Lambda never carries a location primitive. *)
type loc_kind = Loc_FILE | Loc_LINE | Loc_MODULE | Loc_LOC | Loc_POS

let loc_kind_of_prim_name = function
  | "%loc_LOC" -> Some Loc_LOC
  | "%loc_FILE" -> Some Loc_FILE
  | "%loc_LINE" -> Some Loc_LINE
  | "%loc_POS" -> Some Loc_POS
  | "%loc_MODULE" -> Some Loc_MODULE
  | _ -> None

let lam_of_loc kind loc =
  let loc_start = loc.Location.loc_start in
  let file, lnum, cnum = Location.get_pos_info loc_start in
  let file = Filename.basename file in
  let enum =
    loc.Location.loc_end.Lexing.pos_cnum - loc_start.Lexing.pos_cnum + cnum
  in
  match kind with
  | Loc_POS ->
    const
      (Const_block
         ( Blk_tuple,
           [const_string file; const_int lnum; const_int cnum; const_int enum]
         ))
  | Loc_FILE -> const (const_string file)
  | Loc_MODULE ->
    let filename = Filename.basename file in
    let name = Env.get_unit_name () in
    let module_name = if name = "" then "//" ^ filename ^ "//" else name in
    const (const_string module_name)
  | Loc_LOC ->
    let loc =
      Printf.sprintf "File %S, line %d, characters %d-%d" file lnum cnum enum
    in
    const (const_string loc)
  | Loc_LINE -> const (const_int lnum)

(* Eta-expand a primitive *)

let transl_primitive loc p env ty ~val_type =
  (* Printf.eprintf "----transl_primitive %s----\n" p.prim_name; *)
  match loc_kind_of_prim_name p.prim_name with
  | Some kind -> (
    let lam = lam_of_loc kind loc in
    match p.prim_arity with
    | 0 -> lam
    | 1 ->
      let param = Ident.create "prim" in
      function_ ~loc ~attr:default_function_attribute ~params:[param]
        ~body:
          (prim ~primitive:(Pmakeblock Blk_tuple) ~args:[lam; var param] loc)
    | _ -> assert false)
  | None -> (
    let prim =
      try Some (specialize_primitive p env ty) with Not_found -> None
    in
    match prim with
    | None when p.prim_name = "%import" || p.prim_name = "#import" ->
      Loc_report.raise_errorf ~loc
        "Dynamic import must be applied directly to a module or a value from \
         another module; it cannot be used as a first-class value."
    | None ->
      (* an external: expand its FFI spec, eta-expanded to its arity *)
      if p.prim_from_constructor || p.prim_arity = 0 then
        transl_external_application loc env p ~val_type []
      else
        let params =
          if p.prim_arity = 1 then [Ident.create "prim"]
          else
            List.init p.prim_arity (fun i ->
                Ident.create ("prim" ^ string_of_int i))
        in
        function_ ~loc ~attr:default_function_attribute ~params
          ~body:
            (transl_external_application loc env p ~val_type
               (List.map (fun id -> var id) params))
    | Some builtin ->
      warn_polymorphic_comparison loc builtin [];
      let rec make_params n total =
        if n <= 0 then []
        else
          Ident.create ("prim" ^ string_of_int (total - n))
          :: make_params (n - 1) total
      in
      let prim_arity = p.prim_arity in
      if p.prim_from_constructor || prim_arity = 0 then
        mk_builtin builtin [] loc
      else
        let params =
          if prim_arity = 1 then [Ident.create "prim"]
          else make_params prim_arity prim_arity
        in
        function_ ~loc ~attr:default_function_attribute ~params
          ~body:(mk_builtin builtin (List.map (fun id -> var id) params) loc))

(* [None] means the primitive is an external whose application must be
   expanded from its FFI spec *)
let transl_primitive_application loc prim env ty args : Lambda.builtin option =
  let prim_name = prim.prim_name in
  let unified =
    match args with
    | [arg1] | [arg1; _] -> translate_unified_ops prim env arg1.exp_type
    | _ -> None
  in
  match unified with
  | Some builtin -> Some builtin
  | None -> (
    try
      match args with
      | [arg1; _]
        when is_base_type env arg1.exp_type Predef.path_bool
             && Hashtbl.mem comparisons_table prim_name ->
        Some (Primitive (Hashtbl.find comparisons_table prim_name).boolcomp)
      | _ ->
        let has_constant_constructor =
          match args with
          | [
              _;
              {
                exp_desc =
                  Texp_construct
                    (_, {cstr_kind = Ordinary_constructor _; cstr_args = []}, _);
              };
            ]
          | [
              {
                exp_desc =
                  Texp_construct
                    (_, {cstr_kind = Ordinary_constructor _; cstr_args = []}, _);
              };
              _;
            ]
          | [_; {exp_desc = Texp_variant (_, None)}]
          | [{exp_desc = Texp_variant (_, None)}; _] ->
            true
          | _ -> false
        in
        if has_constant_constructor then
          match Hashtbl.find_opt comparisons_table prim_name with
          | Some table when table.simplify_constant_constructor ->
            Some (Primitive table.intcomp)
          | Some _ | None -> Some (specialize_primitive prim env ty)
          (* ~has_constant_constructor*)
        else Some (specialize_primitive prim env ty)
    with Not_found ->
      if String.length prim_name > 0 && prim_name.[0] = '%' then
        raise (Error (loc, Unknown_builtin_primitive prim_name));
      None)

(* To propagate structured constants *)

exception Not_constant

let extract_constant = function
  | Lconst sc -> sc
  | _ -> raise_notrace Not_constant

(* Push the default values under the functional abstractions *)
(* Also push bindings of module patterns, since this sound *)

(* Assertions *)

let assert_failed exp =
  let fname, line, char =
    Location.get_pos_info exp.exp_loc.Location.loc_start
  in
  let fname = Filename.basename fname in
  prim ~primitive:Praise
    ~args:
      [
        prim ~primitive:(Pmakeblock Blk_extension)
          ~args:
            [
              Transl_path.transl_normal_path Predef.path_assert_failure;
              const
                (Const_block
                   ( Blk_tuple,
                     [const_string fname; const_int line; const_int char] ));
            ]
          exp.exp_loc;
      ]
    exp.exp_loc

let rec cut n l =
  if n = 0 then ([], l)
  else
    match l with
    | [] -> failwith "Translcore.cut"
    | a :: l ->
      let l1, l2 = cut (n - 1) l in
      (a :: l1, l2)

(* Translation of expressions *)

(* JS catch can receive a ReScript exception or a raw throw. If the handler
   inspects [fv], bind [fv] to [Primitive_exceptions.internalToException raw]
   so matching sees a ReScript value. Pure [throw v] is not an inspect:
   rethrow the raw JS value. *)
let wrap_exn loc arg =
  apply
    (prim
       ~primitive:(Pfield (0, Fld_module {name = "internalToException"}))
       ~args:
         [global_module (Ident.create_persistent Primitive_modules.exceptions)]
       loc)
    [arg] loc
let exception_id_destructed (l : Lambda.t) (fv : Ident.t) : bool =
  let rec hit_list_snd : 'a. ('a * _) list -> bool =
   fun x -> Ext_list.exists_snd x hit
  and hit_cases : 'a. ('a * Lambda.t * Lambda.branch_loc) list -> bool =
    function
    | [] -> false
    | (_, e, _) :: tl -> hit e || hit_cases tl
  and hit_opt = function
    | None -> false
    | Some (e, _) -> hit e
  and hit_list xs = List.exists hit xs
  and hit (l : Lambda.t) =
    match l with
    | Lprim {primitive = Praise; args = [Lvar _]; loc = _} -> false
    | Lprim {primitive = _; args; loc = _} -> hit_list args
    | Lvar id -> Ident.same id fv
    | Lassign (id, e) -> Ident.same id fv || hit e
    | Lstaticcatch (e1, _, e2, _) -> hit e1 || hit e2
    | Ltrywith (e1, _, e2) -> hit e1 || hit e2
    | Ltryfinally (e1, e2) -> hit e1 || hit e2
    | Lfunction {body} -> hit body
    | Llet (_, _, arg, body) -> hit arg || hit body
    | Lletrec (decl, body) -> hit body || hit_list_snd decl
    | Lfor (_, e1, e2, _, e3) -> hit e1 || hit e2 || hit e3
    | Lfor_of (_, e1, e2) | Lfor_await_of (_, e1, e2) -> hit e1 || hit e2
    | Lglobal_module _ | Lconst _ -> false
    | Lapply {ap_func; ap_args} -> hit ap_func || hit_list ap_args
    | Lswitch (arg, sw) ->
      hit arg || hit_cases sw.sw_consts || hit_cases sw.sw_blocks
      || hit_opt sw.sw_failaction
    | Lstringswitch (arg, cases, default, _) ->
      hit arg || hit_cases cases || hit_opt default
    | Lstaticraise (_, args) -> hit_list args
    | Lifthenelse (e1, e2, e3, _) -> hit e1 || hit e2 || hit e3
    | Lsequence (e1, e2) -> hit e1 || hit e2
    | Lbreak | Lcontinue -> false
    | Lwhile (e1, e2) -> hit e1 || hit e2
  in
  hit l

let pack_trywith_exn id handler =
  if exception_id_destructed handler id then
    let raw_id = Ident.create ("raw_" ^ id.name) in
    (raw_id, let_ StrictOpt id (wrap_exn Location.none (var raw_id)) handler)
  else (id, handler)

let extract_directive_for_fn exp =
  exp.exp_attributes
  |> List.find_map (fun ({txt}, payload) ->
      if txt = "directive" then Ast_payload.semantic_string_of_payload payload
      else None)

(* A call of a JSX external as the JSX PPX produces it, which
   [transl_jsx_element] turns into [Pjsx] in both JSX modes, so that they
   evaluate the parts of an element in the same order. The JSX module's names
   ([jsx], [jsxs], [jsxKeyed], [jsxsKeyed], [jsxFragment]) are fixed by the
   PPX, unlike the JS names of the externals. *)
type jsx_props =
  | Jsx_props_spread of expression
      (** The PPX passes the spread itself when there are no other props *)
  | Jsx_props_record of {
      fields: (label_description * Longident.t loc * expression) array;
      init: expression option;
      copy_fields: bool;
          (** [transl_record]'s choice: copy the fields of [init] one by one,
              or take a shallow copy of it *)
      children: expression list option;
    }

type jsx_call = {
  jsx_name: string;
  jsx_ffi: External_ffi_types.external_decl;
  jsx_multi: bool;
  jsx_fragment: bool;
  jsx_tag: expression;
  jsx_props: jsx_props;
  jsx_key: expression option;
}

let jsx_last_name (e : expression) =
  match e.exp_desc with
  | Texp_ident (path, _, _) -> Some (Path.last path)
  | _ -> None

(* A fragment's tag is the [jsxFragment] of the JSX module whose [jsx] or
   [jsxs] the PPX calls; a component of another module may have that name *)
let jsx_is_fragment ~(funct : expression) ~(tag : expression) =
  match (funct.exp_desc, tag.exp_desc) with
  | ( Texp_ident (Pdot (jsx_module, _, _), _, _),
      Texp_ident (Pdot (tag_module, "jsxFragment", _), _, _) ) ->
    Path.same jsx_module tag_module
  | _ -> false

(* The PPX's children: a single child, or for [jsxs] an array literal wrapped
   in the JSX module's [array] identity. An optional [children] field wraps
   that in [Some], which is the identity on an array literal. *)
let jsx_children ~multi (lbl : label_description) (child : expression) =
  if not multi then Some [child]
  else
    let child =
      match child.exp_desc with
      | Texp_construct (_, {cstr_name = "Some"}, [array]) when lbl.lbl_optional
        ->
        array
      | _ -> child
    in
    match child.exp_desc with
    | Texp_apply
        {
          funct =
            {
              exp_desc =
                Texp_ident
                  (_, _, {val_kind = Val_prim {prim_name = "%identity"}});
            };
          args = [(Nolabel, Some {exp_desc = Texp_array children})];
        } ->
      Some children
    | _ -> None

(* All labels of the record a [Texp_record] builds. Its [fields] hold only the
   written ones. *)
let all_labels
    (fields : (label_description * Longident.t loc * expression) array) =
  match fields with
  | [||] -> [||]
  | _ ->
    let lbl, _, _ = fields.(0) in
    lbl.lbl_all

(* Each label of the record with the expression the literal writes for it, if
   any, in position order. A list rather than an array: [Array.map] over more
   than 256 labels (JSX props) forces a minor collection, which stops every
   domain. *)
let fields_by_position fields =
  let lbl_all = all_labels fields in
  let written = Array.make (Array.length lbl_all) None in
  Array.iter (fun (lbl, _, exp) -> written.(lbl.lbl_pos) <- Some exp) fields;
  List.init (Array.length lbl_all) (fun i -> (lbl_all.(i), written.(i)))

(* The values of the fields of a record built by copying those of [init] one by
   one, in position order, and the bindings to evaluate before them, last one
   first. [transl] translates the value the literal writes for a label, or is
   [None] to leave the field out, and [read] reads a label of [init]. The
   values are evaluated in position order, so a mutable field after an override
   that can assign it is bound first. *)
let copied_fields fields ~transl ~read =
  let fields = fields_by_position fields in
  (* Only a mutable field the literal leaves out needs the overrides checked *)
  let copies_mutable =
    List.exists
      (fun ((lbl : label_description), written) ->
        lbl.lbl_mut = Mutable && Option.is_none written)
      fields
  in
  let may_assign = ref false in
  let defs = ref [] in
  let values =
    List.filter_map
      (fun ((lbl : label_description), written) ->
        match written with
        | Some expr -> (
          match transl lbl expr with
          | None -> None
          | Some lam ->
            if
              copies_mutable && (not !may_assign)
              && not (Lambda_effects.no_side_effects lam)
            then may_assign := true;
            Some (lbl, lam))
        | None -> (
          let lam = read lbl in
          match lbl.lbl_mut with
          | Mutable when !may_assign ->
            let id = Ident.create lbl.lbl_name in
            defs := (id, lam) :: !defs;
            Some (lbl, var id)
          | Mutable | Immutable -> Some (lbl, lam)))
      fields
  in
  (values, !defs)

(* Bindings listed last one first *)
let bind_strict defs body =
  List.fold_left (fun body (id, lam) -> let_ Strict id lam body) body defs

(* How [transl_record] builds a record: by copying the fields of [init] one
   by one (or with no [init] at all), or by taking a shallow copy of [init]
   and setting the other fields. JSX props follow the same rule. A shallow
   copy is an object spread, so an array record always copies its fields.
   TODO: More strategies
   3 + 2 * List.length lbl_expr_list >= size (density) *)
let record_copies_fields
    (fields : (label_description * Longident.t loc * expression) array)
    ~(init : expression option) =
  match init with
  | None -> true
  | Some _ -> (
    let lbl_all = all_labels fields in
    match lbl_all.(0).lbl_repres with
    | Record_array -> true
    | Record_regular | Record_unboxed _ | Record_inlined _ | Record_extension ->
      Array.length lbl_all < 20
      && not (Array.exists (fun lbl -> lbl.lbl_optional) lbl_all))

let jsx_props_of ~multi (props : expression) =
  match props.exp_desc with
  | Texp_record
      {fields; representation = Record_regular; extended_expression = init} -> (
    let is_omitted (lbl : label_description) (e : expression) =
      lbl.lbl_optional
      &&
      match e.exp_desc with
      | Texp_construct (_, {cstr_name = "None"}, []) -> true
      | _ -> false
    in
    let children =
      Array.to_list fields
      |> List.find_map (fun ((lbl : label_description), _, child) ->
          if lbl.lbl_name = "children" && not (is_omitted lbl child) then
            Some (lbl, child)
          else None)
    in
    let copy_fields = record_copies_fields fields ~init in
    let record children =
      Some (Jsx_props_record {fields; init; copy_fields; children})
    in
    match children with
    | None -> record None
    (* children printed as JSX children must be the [children] prop *)
    | Some (lbl, _) when lbl.lbl_runtime_name <> "children" -> None
    | Some (lbl, child) -> (
      match jsx_children ~multi lbl child with
      | Some children -> record (Some children)
      | None -> None))
  (* props that are a JavaScript array: an ordinary call *)
  | Texp_record {representation = Record_array} -> None
  | _ -> Some (Jsx_props_spread props)

(* [None] when the call doesn't have the shape the PPX produces; it then
   compiles as an ordinary external call *)
let jsx_call env (funct : expression) (p : Primitive.description)
    ~(val_type : type_expr) (args : (arg_label * expression option) list) :
    jsx_call option =
  let is_plain_param ({arg_label; arg_type} : External_arg_spec.param) =
    arg_label = Arg_empty && arg_type = Nothing
  in
  let is_unit (e : expression) =
    match e.exp_desc with
    | Texp_construct (_, {cstr_name = "()"}, []) -> true
    | _ -> false
  in
  let multi =
    match jsx_last_name funct with
    | Some ("jsx" | "jsxKeyed") -> Some false
    | Some ("jsxs" | "jsxsKeyed") -> Some true
    | _ -> None
  in
  let call =
    match (multi, p.prim_kind) with
    | ( Some multi,
        Kind_external
          (Ffi_bs
             ( arg_types,
               ((Return_unset | Return_identity) as result),
               ({
                  kind = Decl_val {name = _};
                  module_ = None | Some (Module_named _);
                  variadic = false;
                } as ffi) )) )
    (* a call returning unit is sequenced with the unit value, see
       [external_result_wrap] *)
      when not (result = Return_unset && external_returns_unit env p val_type)
      -> (
      match (arg_types, args) with
      | [tag_t; props_t], [(Nolabel, Some tag); (Nolabel, Some props)]
        when is_plain_param tag_t && is_plain_param props_t ->
        Some (multi, ffi, tag, props, None)
      | ( [
            tag_t;
            props_t;
            {arg_label = Arg_optional; arg_type = Nothing};
            unit_t;
          ],
          [
            (Nolabel, Some tag);
            (Nolabel, Some props);
            ((Labelled {txt = "key"} | Optional {txt = "key"}), Some key);
            (Nolabel, Some unit);
          ] )
        when is_plain_param tag_t && is_plain_param props_t
             && unit_t.arg_label = Arg_empty
             && (unit_t.arg_type = Ignore || unit_t.arg_type = Extern_unit)
             && is_unit unit ->
        Some (multi, ffi, tag, props, Some key)
      | _ -> None)
    | _ -> None
  in
  match call with
  | None -> None
  | Some (jsx_multi, jsx_ffi, jsx_tag, props, jsx_key) ->
    Option.map
      (fun jsx_props ->
        {
          jsx_name = p.prim_name;
          jsx_ffi;
          jsx_multi;
          jsx_fragment = jsx_is_fragment ~funct ~tag:jsx_tag;
          jsx_tag;
          jsx_props;
          jsx_key;
        })
      (jsx_props_of ~multi:jsx_multi props)

(* A primitive applied in place is not translated with [transl_exp], so check
   its attributes here, in the warning scope [transl_exp] would use *)
let check_callee_attributes (funct : expression) =
  Builtin_attributes.replay_warning_scope funct.exp_attributes (fun () ->
      List.iter (Translattribute.check_attribute funct) funct.exp_attributes)

(* Whether [ty] is [option<t>] where [t] cannot be [undefined]. Most
   arguments have no option type, so only abbreviations are expanded, and
   first without instantiating them: when the declared payload cannot be
   [undefined], no instance's can, since a type variable counts as maybe
   [undefined]. Only when that check fails, or the declaration ends in a
   bare parameter, is the type expanded. *)
let option_cannot_be_nested env ty =
  (* Most calls return one of these, which no lookup turns into an option *)
  let builtin_not_option path =
    Path.same path Predef.path_unit
    || Predef.type_is_builtin_path_but_option path = For_sure_yes
  in
  let payload_cannot_be_undefined (ty : Types.type_expr) =
    match ty.desc with
    | Tconstr (path, [payload], _) when Path.same path Predef.path_option ->
      Typeopt.type_cannot_contain_undefined payload env
    | _ -> false
  in
  let rec declared fuel (ty : Types.type_expr) =
    let ty = Btype.repr ty in
    match ty.desc with
    | Tconstr (path, _, _)
      when fuel > 0
           && (not (Path.same path Predef.path_option))
           && not (builtin_not_option path) -> (
      match Env.find_type path env with
      | {type_manifest = Some manifest; type_private = Public} ->
        declared (fuel - 1) manifest
      | _ -> ty
      | exception Not_found -> ty)
    | _ -> ty
  in
  let ty = Btype.repr ty in
  match ty.desc with
  | Tconstr (path, _, _) -> (
    match declared 8 ty with
    | {desc = Tconstr (option, [_], _)} as declared
      when Path.same option Predef.path_option ->
      payload_cannot_be_undefined declared
      || (not (Path.same path Predef.path_option))
         && payload_cannot_be_undefined (Ctype.expand_head env ty)
    | {desc = Tvar _} -> payload_cannot_be_undefined (Ctype.expand_head env ty)
    | _ -> false)
  | _ -> false

(* A full application [e] whose own type is [option<t>], where [t] cannot be
   [undefined], is marked as such, so that the body of a function inlined
   here returns a [Some(v)] as [v], without [Primitive_option.some], as a
   [Some(v)] written here would be. Only the call's own type counts: an
   argument mark, from the type the argument is used at, may come from a
   cast. *)
let transl_marked_result (e : expression) (lam : Lambda.t) =
  match lam with
  | Lapply {ap_func; ap_args; ap_loc; ap_result_not_nested = false}
    when option_cannot_be_nested e.exp_env e.exp_type ->
    Lambda.apply ~result_not_nested:true ap_func ap_args ap_loc
  | _ -> lam

(* Whether an argument reads the same wherever it is evaluated, so it can stay
   in place when the arguments around it move. *)
let rec is_module_path (m : Typedtree.module_expr) =
  match m.mod_desc with
  | Tmod_ident _ -> true
  | Tmod_constraint (m, _, _, _) -> is_module_path m
  | _ -> false

let rec is_stable_arg (e : Typedtree.expression) =
  match e.exp_desc with
  | Texp_constant _
  | Texp_ident (_, _, {val_kind = Val_reg})
  | Texp_function _
  | Texp_variant (_, None) ->
    true
  | Texp_construct (_, _, args) -> List.for_all is_stable_arg args
  | Texp_variant (_, Some arg) -> is_stable_arg arg
  | Texp_pack m -> is_module_path m
  | _ -> false

(* A labelled argument can be passed before arguments declared ahead of it, as
   in [f(~b=g(), x)], but an application lists its arguments in declared
   order. When that changes the order of the arguments that are not stable,
   those arguments have to be evaluated in source order first (#9340). A
   stable argument reads the same wherever it is evaluated. An [await] has a
   ghost location at its real position, so ghost locations count too. *)
let args_out_of_source_order
    (args : (Asttypes.arg_label * Typedtree.expression option) list) =
  let rec sorted = function
    | a :: (b :: _ as rest) -> a <= b && sorted rest
    | _ -> true
  in
  let positions =
    List.filter_map
      (function
        | _, Some (e : Typedtree.expression) when not (is_stable_arg e) ->
          Some e.exp_loc.loc_start.pos_cnum
        | _ -> None)
      args
  in
  not (sorted positions)

let rec transl_exp e =
  Builtin_attributes.replay_warning_scope (exp_warning_attributes e) (fun () ->
      List.iter (Translattribute.check_attribute e) e.exp_attributes;
      transl_exp0 e)

and transl_exp0 (e : Typedtree.expression) : Lambda.t =
  match e.exp_desc with
  | Texp_ident (_, _, ({val_kind = Val_prim p} as vd)) ->
    transl_primitive e.exp_loc p e.exp_env e.exp_type ~val_type:vd.val_type
  | Texp_ident (path, _, {val_kind = Val_reg}) ->
    Transl_path.transl_value_path ~loc:e.exp_loc e.exp_env path
  | Texp_constant cst -> const (const_of_typed cst)
  | Texp_let (rec_flag, pat_expr_list, body) ->
    transl_let rec_flag pat_expr_list (transl_exp body)
  | Texp_function {params = fparams; body; async} ->
    let directive = extract_directive_for_fn e in
    let params, lbody, return_unit = transl_function e.exp_loc fparams body in
    let one_unit_arg =
      match (fparams, (Ctype.expand_head e.exp_env e.exp_type).desc) with
      | [{fp_pat}], Tarrow ([{lbl = Nolabel; typ}], _)
        when Typedtree.pat_bound_idents fp_pat = [] -> (
        match (Ctype.expand_head e.exp_env typ).desc with
        | Tconstr (Pident {name = "unit"}, [], _) -> true
        | _ -> false)
      | _ -> false
    in
    let attr =
      {
        default_function_attribute with
        inline = Translattribute.get_inline_attribute e.exp_attributes;
        async;
        return_unit;
        directive;
        one_unit_arg;
      }
    in
    let loc = e.exp_loc in
    function_ ~loc ~attr ~params ~body:lbody
  | Texp_tagged_template {tag; raw_sources; values} ->
    prim ~primitive:(Ptagged_template raw_sources)
      ~args:(transl_exp tag :: transl_list values)
      e.exp_loc
  | Texp_template {segments; values} ->
    prim ~primitive:(Ptemplate segments) ~args:(transl_list values) e.exp_loc
  | Texp_apply {funct; args; partial; transformed_jsx = false}
    when args_out_of_source_order args ->
    transl_apply_in_source_order e funct args ~partial
  | Texp_apply
      ({
         funct =
           {exp_desc = Texp_ident (_, _, {val_kind = Val_prim p; val_type})} as
           funct;
         args;
         transformed_jsx = true;
       } as apply) -> (
    match jsx_call e.exp_env funct p ~val_type args with
    | Some call ->
      check_callee_attributes funct;
      transl_jsx_element e.exp_loc call
    | None ->
      (* not the shape the PPX produces: translate it as any other call *)
      transl_exp0
        {e with exp_desc = Texp_apply {apply with transformed_jsx = false}})
  | Texp_apply
      {
        funct =
          {
            exp_desc = Texp_ident (_, _, ({val_kind = Val_prim p} as prim_vd));
            exp_type = prim_type;
          } as funct;
        args = oargs;
      }
    when List.length oargs >= p.prim_arity
         && List.for_all (fun (_, arg) -> arg <> None) oargs -> (
    check_callee_attributes funct;
    let args, args' = cut p.prim_arity oargs in
    let wrap f = if args' = [] then f else transl_apply f args' e.exp_loc in
    let args =
      List.map
        (function
          | _, Some x -> x
          | _ -> assert false)
        args
    in
    match (p.prim_name, args) with
    | ("%import" | "#import"), [arg] ->
      wrap (transl_dynamic_import e.exp_loc arg)
    | _ -> (
      let argl = transl_list args in
      match loc_kind_of_prim_name p.prim_name with
      | Some kind -> (
        match args with
        | [] -> wrap (lam_of_loc kind e.exp_loc)
        | [arg1] ->
          let lam = lam_of_loc kind arg1.exp_loc in
          wrap
            (prim ~primitive:(Pmakeblock Blk_tuple) ~args:(lam :: argl)
               e.exp_loc)
        | _ -> assert false)
      | None -> (
        match
          transl_primitive_application e.exp_loc p e.exp_env prim_type args
        with
        | None -> (
          (* an external: expand its FFI spec here; %raw parses and classifies
         its snippet *)
          match (p.prim_name, argl) with
          | "#raw_expr", [Lconst (Const_string code)] ->
            wrap
              (prim
                 ~primitive:(Praw_js_code (Classify_function.classify_raw code))
                 ~args:[] e.exp_loc)
          | "#raw_stmt", [Lconst (Const_string code)] ->
            let kind = Classify_function.classify_stmt code in
            wrap
              (prim
                 ~primitive:
                   (Praw_js_code
                      {
                        code;
                        code_info = Stmt kind;
                        ends_in_line_comment = false;
                      })
                 ~args:[] e.exp_loc)
          | ("#raw_expr" | "#raw_stmt"), _ -> assert false
          | _ ->
            wrap
              (transl_external_application e.exp_loc e.exp_env p
                 ~val_type:prim_vd.val_type argl))
        | Some builtin ->
          warn_polymorphic_comparison e.exp_loc builtin argl;
          wrap (mk_builtin builtin argl e.exp_loc))))
  | Texp_apply {funct; args = oargs; partial} ->
    let uncurried_partial_application =
      (* In case of partial application foo(args, ...) when some args are missing,
         get the arity *)
      if partial then
        let arity_opt = Ctype.get_arity funct.exp_env funct.exp_type in
        match arity_opt with
        | Some arity ->
          let real_args = List.filter (fun (_, x) -> Option.is_some x) oargs in
          if arity > List.length real_args then Some arity else None
        | None -> None
      else None
    in
    let lam =
      transl_apply ~uncurried_partial_application (transl_exp funct) oargs
        e.exp_loc
    in
    if partial then lam else transl_marked_result e lam
  | Texp_match (arg, pat_expr_list, exn_pat_expr_list, partial) ->
    transl_match e arg pat_expr_list exn_pat_expr_list partial
  | Texp_try (body, pat_expr_list, finally) -> (
    let body = transl_exp body in
    let body =
      match pat_expr_list with
      | [] -> body
      | _ :: _ ->
        let id = Typecore.name_pattern "exn" pat_expr_list in
        let handler =
          Matching.for_trywith e.exp_loc (var id) (transl_cases pat_expr_list)
        in
        let id, handler = pack_trywith_exn id handler in
        try_ body id handler
    in
    match finally with
    | None -> body
    | Some finally -> try_finally body (transl_exp finally))
  | Texp_tuple el -> (
    let ll = transl_list el in
    try const (Const_block (Blk_tuple, List.map extract_constant ll))
    with Not_constant ->
      prim ~primitive:(Pmakeblock Blk_tuple) ~args:ll e.exp_loc)
  | Texp_construct ({txt = Lident "false"}, _, []) -> const Const_js_false
  | Texp_construct ({txt = Lident "true"}, _, []) -> const Const_js_true
  | Texp_construct (_, cstr, args) -> (
    let ll = transl_list args in
    if cstr.cstr_inlined <> None then
      match ll with
      | [x] -> x
      | _ -> assert false
    else
      match cstr.cstr_kind with
      | Ordinary_constructor _ when cstr.cstr_args = [] ->
        const
          (if Datarepr.constructor_has_optional_shape cstr then const_shape_none
           else
             const_constructor
               (match Datarepr.constructor_case cstr with
               | Constant tag -> tag
               | Block _ -> assert false))
      | Ordinary_constructor _ -> (
        let runtime =
          match Datarepr.constructor_case cstr with
          | Block runtime -> runtime
          | Constant _ -> assert false
        in
        if Datarepr.constructor_is_unboxed cstr then
          match ll with
          | [value] -> value
          | _ -> assert false
        else if Datarepr.constructor_has_optional_shape cstr then
          let value =
            match ll with
            | [value] -> value
            | _ -> assert false
          in
          let primitive : Lambda.primitive =
            match args with
            | [arg]
              when Typeopt.type_cannot_contain_undefined arg.exp_type
                     arg.exp_env ->
              Psome_not_nest
            | _ -> Psome
          in
          try const (Const_some (extract_constant value))
          with Not_constant -> prim ~primitive ~args:ll e.exp_loc
        else
          match runtime with
          | Untagged _ -> (
            (* Untagged payload constructors have no Lambda or JS block.
               Their arity has already been validated by the type checker. *)
            match ll with
            | [value] -> value
            | _ -> assert false)
          | Tagged runtime -> (
            let tag_info : Lambda.tag_info =
              Blk_constructor
                {
                  name = cstr.cstr_name;
                  num_nonconst = num_nonconst_constructors cstr;
                  runtime;
                }
            in
            try const (Const_block (tag_info, List.map extract_constant ll))
            with Not_constant ->
              prim ~primitive:(Pmakeblock tag_info) ~args:ll e.exp_loc))
      | Extension_constructor path ->
        prim ~primitive:(Pmakeblock Blk_extension)
          ~args:(Transl_path.transl_extension_path e.exp_env path :: ll)
          e.exp_loc)
  | Texp_variant (l, arg) -> (
    match arg with
    | None -> const (const_polyvar l)
    | Some arg -> (
      let lam = transl_exp arg in
      let name = const_polyvar_name l in
      try const (Const_block (Blk_poly_var, [name; extract_constant lam]))
      with Not_constant ->
        prim ~primitive:(Pmakeblock Blk_poly_var)
          ~args:[const name; lam]
          e.exp_loc))
  | Texp_record {fields; representation; extended_expression} ->
    transl_record e.exp_loc e.exp_env fields representation extended_expression
  | Texp_field (arg, _, lbl) -> (
    let targ = transl_exp arg in
    match lbl.lbl_repres with
    | Record_regular | Record_array ->
      prim
        ~primitive:
          (Pfield (lbl.lbl_pos, Lambda.fld_record lbl.lbl_runtime_name))
        ~args:[targ] e.exp_loc
    | Record_inlined _ ->
      prim
        ~primitive:
          (Pfield (lbl.lbl_pos, Lambda.fld_record_inline lbl.lbl_runtime_name))
        ~args:[targ] e.exp_loc
    | Record_unboxed _ -> targ
    | Record_extension ->
      prim
        ~primitive:
          (Pfield
             (lbl.lbl_pos + 1, Lambda.fld_record_extension lbl.lbl_runtime_name))
        ~args:[targ] e.exp_loc)
  | Texp_setfield (arg, _, lbl, newval) ->
    let access =
      match lbl.lbl_repres with
      | Record_regular | Record_array ->
        Psetfield (lbl.lbl_pos, Lambda.fld_record_set lbl.lbl_runtime_name)
      | Record_inlined _ ->
        Psetfield
          (lbl.lbl_pos, Lambda.fld_record_inline_set lbl.lbl_runtime_name)
      | Record_unboxed _ -> assert false
      | Record_extension ->
        Psetfield
          (lbl.lbl_pos + 1, Lambda.fld_record_extension_set lbl.lbl_runtime_name)
    in
    prim ~primitive:access ~args:[transl_exp arg; transl_exp newval] e.exp_loc
  | Texp_array expr_list ->
    let ll = transl_list expr_list in
    prim ~primitive:Pmakearray ~args:ll e.exp_loc
  | Texp_spread (kind, parts) ->
    prim
      ~primitive:
        (match kind with
        | Spread_array -> Parray_spread
        | Spread_list -> Plist_spread)
      ~args:[prim ~primitive:Pmakearray ~args:(transl_list parts) e.exp_loc]
      e.exp_loc
  | Texp_dict entries -> (
    (* [%makedict] of the rows ([Primitive_dict.make]), and [Pdict_spread]
       of a dict of the rows before the first spread, the spreads and the
       dicts of the rows between them, which compiles to an object literal
       with spreads *)
    let make rows =
      let row ((key : string loc), value) =
        let ll = [const (Const_string key.txt); transl_exp value] in
        try const (Const_block (Blk_tuple, List.map extract_constant ll))
        with Not_constant ->
          prim ~primitive:(Pmakeblock Blk_tuple) ~args:ll e.exp_loc
      in
      prim ~primitive:Pmakedict
        ~args:[prim ~primitive:Pmakearray ~args:(List.map row rows) e.exp_loc]
        e.exp_loc
    in
    let parts =
      Ast_dict.group
        (List.map
           (function
             | Tdict_entry (key, value) -> `Row (key, value)
             | Tdict_spread spread -> `Spread spread)
           entries)
    in
    match Ast_dict.target_and_sources parts with
    | `Rows rows -> make rows
    | `Spread (target, sources) ->
      prim ~primitive:Pdict_spread
        ~args:
          (make target
          :: List.map
               (function
                 | Ast_dict.Rows rows -> make rows
                 | Spread spread -> transl_exp spread)
               sources)
        e.exp_loc)
  | Texp_ifthenelse (cond, ifso, Some ifnot) ->
    if_ ~loc:e.exp_loc ~then_loc:(branch_loc ifso.exp_loc)
      ~else_loc:(branch_loc ifnot.exp_loc) (transl_exp cond) (transl_exp ifso)
      (transl_exp ifnot)
  | Texp_ifthenelse (cond, ifso, None) ->
    if_ ~loc:e.exp_loc ~then_loc:(branch_loc ifso.exp_loc) (transl_exp cond)
      (transl_exp ifso) lambda_unit
  | Texp_sequence (expr1, expr2) -> seq (transl_exp expr1) (transl_exp expr2)
  | Texp_break -> break
  | Texp_continue -> continue
  | Texp_while (cond, body) -> while_ (transl_exp cond) (transl_exp body)
  | Texp_for (param, _, low, high, dir, body) ->
    for_ param (transl_exp low) (transl_exp high) dir (transl_exp body)
  | Texp_for_of (param, _, iterable, body) ->
    for_of param (transl_exp iterable) (transl_exp body)
  | Texp_for_await_of (param, _, iterable, body) ->
    for_await_of param (transl_exp iterable) (transl_exp body)
  | Texp_object_literal fields ->
    let labels =
      List.map
        (fun ((s : string Asttypes.loc), _) ->
          {
            External_arg_spec.obj_arg_label = External_arg_spec.obj_label s.txt;
            obj_arg_type = External_arg_spec.Nothing;
          })
        fields
    in
    prim ~primitive:(Pjs_object_create labels)
      ~args:(List.map (fun (_, field) -> transl_exp field) fields)
      e.exp_loc
  | Texp_object_get (expr, nm) ->
    prim ~primitive:(Pjs_object_get nm.txt) ~args:[transl_exp expr] e.exp_loc
  | Texp_object_set (expr, nm, value) ->
    prim ~primitive:(Pjs_object_set nm.txt)
      ~args:[transl_exp expr; transl_exp value]
      e.exp_loc
  | Texp_letmodule (id, _loc, modl, body) ->
    let defining_expr = !transl_module Tcoerce_none None modl in
    let_ Strict id defining_expr (transl_exp body)
  | Texp_letexception (cd, body) ->
    let_ Strict cd.ext_id
      (transl_extension_constructor e.exp_env None cd)
      (transl_exp body)
  | Texp_pack modl -> !transl_module Tcoerce_none None modl
  | Texp_assert {exp_desc = Texp_construct (_, {cstr_name = "false"}, _)} ->
    if !((Clflags.current ()).no_assert_false) then Lambda.lambda_assert_false
    else assert_failed e
  | Texp_assert cond ->
    if !((Clflags.current ()).noassert) then lambda_unit
    else
      let loc = branch_loc e.exp_loc in
      if_ ~loc:e.exp_loc ~then_loc:loc ~else_loc:loc (transl_exp cond)
        lambda_unit (assert_failed e)

and transl_list expr_list = List.map transl_exp expr_list

and transl_guard ~pat_loc guard rhs =
  let loc = branch_loc ~pat_loc rhs.exp_loc in
  let body = transl_exp rhs in
  match guard with
  | None -> Matching.unguarded ~loc body
  | Some cond ->
    Matching.guarded ~loc ~guard:(transl_exp cond) ~guard_loc:cond.exp_loc body

and transl_case {c_lhs; c_guard; c_rhs} =
  (c_lhs, transl_guard ~pat_loc:c_lhs.pat_loc c_guard c_rhs)

and transl_cases cases = List.map transl_case cases

(* Binds the callee, unless it is an identifier, and then every argument that
   is not stable to a temporary, in source order, and translates the
   application with the temporaries in their place. *)
and transl_apply_in_source_order (e : Typedtree.expression) funct args ~partial
    =
  let defs = ref [] in
  let bind (arg : Typedtree.expression) : Typedtree.expression =
    let id = Ident.create "arg" in
    defs := (id, transl_exp arg) :: !defs;
    {
      arg with
      exp_desc =
        Texp_ident
          ( Path.Pident id,
            mknoloc (Longident.Lident (Ident.name id)),
            {
              val_type = arg.exp_type;
              val_kind = Val_reg;
              val_loc = arg.exp_loc;
              val_attributes = [];
              val_throws = [];
            } );
      exp_extra = [];
      exp_attributes = [];
    }
  in
  let bind_unless_stable arg = if is_stable_arg arg then arg else bind arg in
  (* A field or method callee is called with its object as [this], so only
     the object is bound. *)
  let funct =
    match funct.exp_desc with
    | Texp_ident _ -> funct
    | Texp_field (obj, lid, label) ->
      {funct with exp_desc = Texp_field (bind_unless_stable obj, lid, label)}
    | Texp_object_get (obj, name) ->
      {funct with exp_desc = Texp_object_get (bind_unless_stable obj, name)}
    | _ -> bind funct
  in
  (* Only the payload of a [Some] is bound, so that an external still sees
     that an optional argument is present. *)
  let bind_arg (arg : Typedtree.expression) =
    match arg.exp_desc with
    | Texp_construct (lid, constr, [payload]) ->
      {arg with exp_desc = Texp_construct (lid, constr, [bind payload])}
    | _ -> bind arg
  in
  let to_bind =
    List.filter_map
      (function
        | _, Some (arg : Typedtree.expression) when not (is_stable_arg arg) ->
          Some arg
        | _ -> None)
      args
    |> List.stable_sort (fun (a : Typedtree.expression) b ->
        compare a.exp_loc.loc_start.pos_cnum b.exp_loc.loc_start.pos_cnum)
  in
  let bound = List.map (fun arg -> (arg, bind_arg arg)) to_bind in
  let args =
    List.map
      (fun (l, arg) ->
        match arg with
        | Some arg when not (is_stable_arg arg) ->
          (l, Some (List.assq arg bound))
        | _ -> (l, arg))
      args
  in
  let body =
    transl_exp0
      {
        e with
        exp_desc = Texp_apply {funct; args; partial; transformed_jsx = false};
      }
  in
  List.fold_left (fun body (id, lam) -> let_ Strict id lam body) body !defs

and transl_apply ?(uncurried_partial_application = None) lam sargs loc =
  let lapply ap_func ap_args = apply ap_func ap_args loc in
  (* A partial application creates a function. Its callee and arguments are
     bound outside that function, so they are evaluated once, where the
     application is, and an await in them stays in the enclosing function. *)
  let rec is_module_path (lam : Lambda.t) =
    match lam with
    | Lvar _ | Lglobal_module _ -> true
    | Lprim {primitive = Pfield (_, Fld_module _); args = [m]} ->
      is_module_path m
    | _ -> false
  in
  let protect defs name lam =
    match lam with
    (* A variable, a module's value or a constant that allocates nothing reads
       the same on each call, so it stays in place and keeps the function a
       known one that can be inlined. A closure or a constant block does not:
       each evaluation is a new one. Nor does an external value, which can be
       reassigned or be a getter. *)
    | Lconst c when not (Lambda.const_is_allocating c) -> lam
    | _ when is_module_path lam -> lam
    | _ ->
      let id = Ident.create name in
      defs := (id, lam) :: !defs;
      var id
  in
  let rec build_apply lam args = function
    | (None, optional) :: l ->
      let defs = ref [] in
      let protect = protect defs in
      let args, args' =
        if List.for_all (fun (_, opt) -> opt) args then ([], args)
        else (args, [])
      in
      let lam = if args = [] then lam else lapply lam (List.rev_map fst args) in
      let handle = protect "func" lam
      and l =
        List.map (fun (arg, opt) -> (Option.map (protect "arg") arg, opt)) l
      and id_arg = Ident.create "param" in
      let body =
        match build_apply handle ((var id_arg, optional) :: args') l with
        | Lfunction {params = ids; body = lam; attr; loc} ->
          function_ ~loc ~attr ~params:(id_arg :: ids) ~body:lam
        | lam ->
          function_ ~loc ~attr:default_function_attribute ~params:[id_arg]
            ~body:lam
      in
      bind_strict !defs body
    | (Some arg, optional) :: l -> build_apply lam ((arg, optional) :: args) l
    | [] -> lapply lam (List.rev_map fst args)
  in
  match uncurried_partial_application with
  | Some arity ->
    let extra_arity = arity - List.length sargs in
    let none_ids = ref [] in
    let defs = ref [] in
    let lam = protect defs "func" lam in
    let args =
      List.filter_map
        (function
          | _, Some e -> Some (protect defs "arg" (transl_exp e))
          | _, None ->
            let id_arg = Ident.create "none" in
            none_ids := id_arg :: !none_ids;
            Some (var id_arg))
        sargs
    in
    let extra_ids =
      Array.init extra_arity (fun _ -> Ident.create "extra") |> Array.to_list
    in
    let extra_args = List.map (fun id -> var id) extra_ids in
    let ap_args = args @ extra_args in
    let l0 = apply lam ap_args loc in
    bind_strict !defs
      (function_ ~loc ~attr:default_function_attribute
         ~params:(List.rev_append !none_ids extra_ids)
         ~body:l0)
  | _ ->
    (build_apply lam []
       (List.map
          (fun (l, x) ->
            let optional = Btype.is_optional l in
            ( Option.map
                (fun e ->
                  if optional then transl_exp e else transl_marked_argument e)
                x,
              optional ))
          sargs)
      : Lambda.t)

(* An argument of type [option<t>], where [t] cannot be [undefined], is
   marked as such, so that the body of a function inlined here unwraps it
   without [Primitive_option.valFromOption], as a [switch] written here
   would. [Some(x)], constants and conversions from [null] are known
   already, and marking them would hide what they are. *)
and transl_marked_argument (e : expression) =
  let lam = transl_exp e in
  match lam with
  | Lconst _
  | Lprim
      {
        primitive =
          Psome | Psome_not_nest | Pnull_to_opt | Pnull_undefined_to_opt;
      } ->
    lam
  | _ ->
    if option_cannot_be_nested e.exp_env e.exp_type then
      Lambda.prim ~primitive:Pnot_nested_option ~args:[lam] e.exp_loc
    else lam

and transl_function loc (params : function_param list) body =
  match params with
  | [] -> assert false
  | [{fp_param; fp_pat; fp_partial}] ->
    ( [fp_param],
      Matching.for_function loc None (var fp_param)
        [(fp_pat, Matching.unguarded (transl_exp body))]
        fp_partial,
      is_base_type body.exp_env body.exp_type Predef.path_unit )
  | {fp_param; fp_pat; fp_partial} :: rest ->
    let lparams, lbody, return_unit = transl_function loc rest body in
    ( fp_param :: lparams,
      Matching.for_function loc None (var fp_param)
        [(fp_pat, Matching.unguarded lbody)]
        fp_partial,
      return_unit )

and transl_let rec_flag pat_expr_list body =
  match rec_flag with
  | Nonrecursive ->
    let rec transl = function
      | [] -> body
      | {vb_pat = pat; vb_expr = expr; vb_attributes = attr; vb_loc} :: rem ->
        let lam =
          Builtin_attributes.replay_warning_scope attr (fun () ->
              Translattribute.add_inline_attribute (transl_exp expr) vb_loc attr)
        in
        Matching.for_let pat.pat_loc lam pat (transl rem)
    in
    transl pat_expr_list
  | Recursive ->
    let transl_case {vb_expr = expr; vb_attributes; vb_loc; vb_pat = pat} =
      let id =
        match pat.pat_desc with
        | Tpat_var (id, _) -> id
        | Tpat_alias ({pat_desc = Tpat_any}, id, _) -> id
        | _ -> assert false
        (* Illegal_letrec_pat
           Only variables are allowed as left-hand side of `let rec'
        *)
      in
      let lam =
        Builtin_attributes.replay_warning_scope vb_attributes (fun () ->
            Translattribute.add_inline_attribute (transl_exp expr) vb_loc
              vb_attributes)
      in
      (id, lam)
    in
    Lambda_scc.bind_rec (List.map transl_case pat_expr_list) body

(* See [jsx_call]. The arguments of [Pjsx] are in the order the call
   evaluates them, except that the children come after the other props, as in
   JSX, whatever the order of the fields in the props type (#9104). *)
and transl_jsx_element loc
    ({jsx_name; jsx_ffi; jsx_multi; jsx_fragment; jsx_tag; jsx_props; jsx_key} :
      jsx_call) =
  let init_id = Ident.create "init" in
  let init, spread, defs, fields, children =
    match jsx_props with
    | Jsx_props_spread props -> (None, Some (transl_exp props), [], [], None)
    | Jsx_props_record {fields; init; copy_fields; children} ->
      (* An optional prop that is statically [undefined] can be left out,
         unless it overrides a prop of the spread *)
      let has_spread = Option.is_some init && not copy_fields in
      let field (lbl : label_description) value =
        (lbl.lbl_runtime_name, lbl.lbl_optional && not has_spread, value)
      in
      let written (lbl : label_description) value =
        if lbl.lbl_name = "children" && Option.is_some children then None
        else Some (transl_exp value)
      in
      let defs, fields =
        match init with
        | Some _ when copy_fields ->
          (* the props the literal leaves out are copied from [init] *)
          let read (lbl : label_description) =
            prim
              ~primitive:
                (Pfield (lbl.lbl_pos, Lambda.fld_record lbl.lbl_runtime_name))
              ~args:[var init_id]
              loc
          in
          let values, defs = copied_fields fields ~transl:written ~read in
          (defs, List.map (fun (lbl, value) -> field lbl value) values)
        | _ ->
          ( [],
            Array.to_list fields
            |> List.filter_map (fun (lbl, _, value) ->
                Option.map (field lbl) (written lbl value)) )
      in
      let children = Option.map transl_list children in
      let init, spread =
        match init with
        | None -> (None, None)
        | Some init when copy_fields -> (Some (transl_exp init), None)
        | Some init -> (None, Some (transl_exp init))
      in
      (init, spread, defs, fields, children)
  in
  let lam =
    prim
      ~primitive:
        (Pjsx
           {
             jsx_name;
             jsx_ffi;
             jsx_multi;
             jsx_fragment;
             jsx_spread = Option.is_some spread;
             jsx_props =
               List.map (fun (name, optional, _) -> (name, optional)) fields;
             jsx_children = Option.map List.length children;
             jsx_key = Option.is_some jsx_key;
           })
      ~args:
        ((transl_exp jsx_tag :: Option.to_list spread)
        @ List.map (fun (_, _, value) -> value) fields
        @ Option.value children ~default:[]
        @ Option.to_list (Option.map transl_exp jsx_key))
      loc
  in
  match init with
  | None -> lam
  | Some init -> let_ Strict init_id init (bind_strict defs lam)

and transl_record loc env fields repres opt_init_expr =
  (* The runtime shape of the record: each field's runtime name, and whether
     it is optional. *)
  let lbl_all = all_labels fields in
  let field_shape () =
    (* Filled in place: [Array.map] over more than 256 labels would force a
       minor collection. *)
    let shape = Array.make (Array.length lbl_all) ("", false) in
    Array.iteri
      (fun i (lbl : Types.label_description) ->
        shape.(i) <- (lbl.lbl_runtime_name, lbl.lbl_optional))
      lbl_all;
    shape
  in
  let field_names () =
    lbl_all
    |> Array.map (fun (lbl : Types.label_description) -> lbl.lbl_runtime_name)
  in
  match (opt_init_expr, repres, fields) with
  | _ -> (
    if record_copies_fields fields ~init:opt_init_expr then
      (* Allocate new record with given fields (and remaining fields
         taken from init_expr if any *)
      let init_id = Ident.create "init" in
      let ll, defs =
        match opt_init_expr with
        | None ->
          ( List.map
              (fun (_, value) ->
                match value with
                | Some expr -> transl_exp expr
                (* an optional field the literal leaves out *)
                | None -> const const_shape_none)
              (fields_by_position fields),
            [] )
        | Some _ ->
          let read lbl =
            let access =
              match repres with
              | Record_regular | Record_array ->
                Pfield (lbl.lbl_pos, Lambda.fld_record lbl.lbl_runtime_name)
              | Record_inlined _ ->
                Pfield
                  (lbl.lbl_pos, Lambda.fld_record_inline lbl.lbl_runtime_name)
              | Record_unboxed _ -> assert false
              | Record_extension ->
                Pfield
                  ( lbl.lbl_pos + 1,
                    Lambda.fld_record_extension lbl.lbl_runtime_name )
            in
            prim ~primitive:access ~args:[var init_id] loc
          in
          let values, defs =
            copied_fields fields
              ~transl:(fun _ expr -> Some (transl_exp expr))
              ~read
          in
          (List.map snd values, defs)
      in
      let mut =
        if Array.exists (fun lbl -> lbl.lbl_mut = Mutable) lbl_all then Mutable
        else Immutable
      in
      let lam =
        try
          if mut = Mutable then raise Not_constant;
          let cl = List.map extract_constant ll in
          match repres with
          | Record_regular | Record_array ->
            const
              (Const_block
                 ( Lambda.blk_record (field_shape ()) mut
                     ~array:(repres = Record_array),
                   cl ))
          | Record_inlined {name; representation} ->
            let runtime =
              match Variant_runtime.representation representation with
              | Block runtime -> runtime
              | Constant _ -> assert false
            in
            let num_nonconsts =
              Variant_runtime.num_blocks
                (Variant_runtime.get_layout representation.variant)
            in
            const
              (Const_block
                 ( Lambda.blk_record_inlined (field_shape ()) name num_nonconsts
                     ~runtime mut,
                   cl ))
          | Record_unboxed _ ->
            const
              (match cl with
              | [v] -> v
              | _ -> assert false)
          | Record_extension -> raise Not_constant
        with Not_constant -> (
          match repres with
          | Record_regular | Record_array ->
            prim
              ~primitive:
                (Pmakeblock
                   (Lambda.blk_record (field_shape ()) mut
                      ~array:(repres = Record_array)))
              ~args:ll loc
          | Record_inlined {name; representation} ->
            let runtime =
              match Variant_runtime.representation representation with
              | Block runtime -> runtime
              | Constant _ -> assert false
            in
            let num_nonconsts =
              Variant_runtime.num_blocks
                (Variant_runtime.get_layout representation.variant)
            in
            prim
              ~primitive:
                (Pmakeblock
                   (Lambda.blk_record_inlined (field_shape ()) name
                      num_nonconsts ~runtime mut))
              ~args:ll loc
          | Record_unboxed _ -> (
            match ll with
            | [v] -> v
            | _ -> assert false)
          | Record_extension ->
            let path =
              let label = lbl_all.(0) in
              match label.lbl_res.desc with
              | Tconstr (p, _, _) -> p
              | _ -> assert false
            in
            let slot = Transl_path.transl_extension_path env path in
            prim
              ~primitive:
                (Pmakeblock (Lambda.blk_record_ext (field_names ()) mut))
              ~args:(slot :: ll) loc)
      in
      match opt_init_expr with
      | None -> lam
      | Some init_expr ->
        let_ Strict init_id (transl_exp init_expr) (bind_strict defs lam)
    else
      (* Take a shallow copy of the init record, then mutate the fields
         of the copy *)
      let copy_id = Ident.create "newrecord" in
      let set_field (lbl, _lid, expr) =
        let upd =
          match repres with
          | Record_regular ->
            Psetfield (lbl.lbl_pos, Lambda.fld_record_set lbl.lbl_runtime_name)
          | Record_inlined _ ->
            Psetfield
              (lbl.lbl_pos, Lambda.fld_record_inline_set lbl.lbl_runtime_name)
          | Record_unboxed _ -> assert false
          (* [record_copies_fields] holds for an array record *)
          | Record_array -> assert false
          | Record_extension ->
            Psetfield
              ( lbl.lbl_pos + 1,
                Lambda.fld_record_extension_set lbl.lbl_runtime_name )
        in
        prim ~primitive:upd ~args:[var copy_id; transl_exp expr] loc
      in
      match opt_init_expr with
      | None -> assert false
      | Some init_expr ->
        let_ Strict copy_id
          (prim ~primitive:Pduprecord ~args:[transl_exp init_expr] loc)
          (Array.fold_right seq (Array.map set_field fields) (var copy_id)))

and transl_match e arg pat_expr_list exn_pat_expr_list partial =
  let id = Typecore.name_pattern "exn" exn_pat_expr_list
  and cases = transl_cases pat_expr_list
  and exn_cases = transl_cases exn_pat_expr_list in
  let static_catch body val_ids handler =
    let static_exception_id = Lambda_exits.next_negative_raise_count () in
    let exn_handler = Matching.for_trywith e.exp_loc (var id) exn_cases in
    let id, exn_handler = pack_trywith_exn id exn_handler in
    staticcatch
      (try_ (staticraise static_exception_id body) id exn_handler)
      (static_exception_id, val_ids)
      handler
  in
  match (arg, exn_cases) with
  | {exp_desc = Texp_tuple argl}, [] ->
    Matching.for_multiple_match e.exp_loc (transl_list argl) cases partial
  | {exp_desc = Texp_tuple argl}, _ :: _ ->
    let val_ids = List.map (fun _ -> Typecore.name_pattern "val" []) argl in
    let lvars = List.map (fun id -> var id) val_ids in
    static_catch (transl_list argl) val_ids
      (Matching.for_multiple_match e.exp_loc lvars cases partial)
  | arg, [] ->
    Matching.for_function e.exp_loc None (transl_exp arg) cases partial
  | arg, _ :: _ ->
    let val_id = Typecore.name_pattern "val" pat_expr_list in
    static_catch
      [transl_exp arg]
      [val_id]
      (Matching.for_function e.exp_loc None (var val_id) cases partial)

open Format

let report_error ppf = function
  | Unknown_builtin_primitive prim_name ->
    fprintf ppf "Unknown builtin primitive \"%s\"" prim_name

let () =
  Loc_report.register_error_of_exn (function
    | Error (loc, err) ->
      Some (Loc_report.error_of_printer loc report_error err)
    | _ -> None)
