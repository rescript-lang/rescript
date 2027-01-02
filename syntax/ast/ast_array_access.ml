open Parsetree

let to_call ?(module_name = "Stdlib_Array") ?(function_attrs = []) e =
  let call ~brackets_loc name args =
    let funct =
      Ast_helper.Exp.ident ~loc:brackets_loc ~attrs:function_attrs
        (Location.mkloc
           (Longident.Ldot (Longident.Lident module_name, name))
           brackets_loc)
    in
    Ast_helper.Exp.apply ~loc:e.pexp_loc ~attrs:e.pexp_attributes funct
      (List.map (fun arg -> (Asttypes.Nolabel, arg)) args)
  in
  match e.pexp_desc with
  | Pexp_array_get {array; index; brackets_loc} ->
    call ~brackets_loc "get" [array; index]
  | Pexp_array_set {array; index; value; brackets_loc} ->
    call ~brackets_loc "set" [array; index; value]
  | _ -> e
