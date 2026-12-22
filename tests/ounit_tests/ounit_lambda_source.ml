(* Raw Lambda translated from ReScript source, for the tests of that
   translation. *)

(* The raw Lambda of [source], translated as the implementation of the module
   [module_name]. *)
let implementation ~module_name source =
  let parsed =
    Res_driver.parse_implementation_from_source
      ~display_filename:(module_name ^ ".res") ~source
  in
  OUnit.assert_bool "source parses" (not parsed.invalid);
  let typed, signature, env =
    Typemod.type_structure (Env.initial_safe_string ()) parsed.parsetree
  in
  (Translmod.transl_implementation module_name env signature
     (typed, Typedtree.Tcoerce_none))
    .lambda

(* The raw Lambda bound to [name] in [source], translated as the
   implementation of [module_name]. The traversal visits a [let] before its
   body, so the first match is the outermost one; it stops there. *)
let binding ~module_name ~name source =
  let found = ref None in
  let rec find (lam : Lambda.t) =
    match (!found, lam) with
    | Some _, _ -> ()
    | None, Llet (_, id, arg, _) when Ident.name id = name -> found := Some arg
    | None, _ -> Lambda_traverse.iter find lam
  in
  find (implementation ~module_name source);
  match !found with
  | Some lam -> lam
  | None -> OUnit.assert_failure ("no binding for " ^ name)
