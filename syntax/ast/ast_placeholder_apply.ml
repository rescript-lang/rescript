open Parsetree

let ident ~loc name =
  Ast_helper.Exp.ident ~loc (Location.mkloc (Longident.Lident name) loc)

let args_with_placeholder name args =
  List.map
    (fun (label, arg) ->
      match arg with
      | Parg_value value -> (label, value)
      | Parg_placeholder loc -> (label, ident ~loc name))
    args

let to_call e =
  match e.pexp_desc with
  | Pexp_placeholder_apply {funct; args; partial} ->
    Ast_helper.Exp.apply ~loc:e.pexp_loc ~attrs:e.pexp_attributes ~partial funct
      (args_with_placeholder "_" args)
  | _ -> e

let uses_name name exprs =
  let exception Found in
  let expr (self : Ast_iterator.iterator) e =
    match e.pexp_desc with
    | Pexp_ident {txt = Lident used} when used = name -> raise_notrace Found
    | _ -> Ast_iterator.default_iterator.expr self e
  in
  let iterator = {Ast_iterator.default_iterator with expr} in
  try
    List.iter (iterator.expr iterator) exprs;
    false
  with Found -> true

let values args =
  List.filter_map
    (function
      | _, Parg_value value -> Some value
      | _, Parg_placeholder _ -> None)
    args

let to_function ?(function_attrs = []) e =
  match e.pexp_desc with
  | Pexp_placeholder_apply {funct; args; partial} ->
    let exprs = funct :: values args in
    let rec unused_name suffix =
      let name = "__x" ^ suffix in
      if uses_name name exprs then unused_name (suffix ^ "_") else name
    in
    let name = unused_name "" in
    let name_loc =
      match
        List.find_map
          (function
            | _, Parg_placeholder loc -> Some loc
            | _, Parg_value _ -> None)
          args
      with
      | Some loc -> loc
      | None -> e.pexp_loc
    in
    let pattern =
      Ast_helper.Pat.var ~loc:Location.none (Location.mkloc name name_loc)
    in
    Ast_helper.Exp.fun_ ~loc:e.pexp_loc
      ~attrs:(function_attrs @ e.pexp_attributes)
      [Ast_helper.Exp.fun_param Nolabel pattern]
      (Ast_helper.Exp.apply ~loc:e.pexp_loc ~partial funct
         (args_with_placeholder name args))
  | _ -> e

let of_function e =
  match e.pexp_desc with
  | Pexp_fun
      {
        newtypes = [];
        params =
          [
            {
              p_attrs = [];
              p_lbl = Nolabel;
              p_default = None;
              p_pat = {ppat_desc = Ppat_var {txt = name}; ppat_attributes = []};
            };
          ];
        body =
          {
            pexp_desc =
              Pexp_apply {funct; args; partial; transformed_jsx = false};
            pexp_attributes = [];
          };
        async = false;
      } ->
    let args =
      List.map
        (fun (label, arg) ->
          match arg with
          | {pexp_desc = Pexp_ident {txt = Lident used}; pexp_attributes = []}
            when used = name ->
            (label, Parg_placeholder arg.pexp_loc)
          | _ -> (label, Parg_value arg))
        args
    in
    let values = values args in
    if
      List.compare_lengths values args < 0
      && not (uses_name name (funct :: values))
    then
      Some
        (Ast_helper.Exp.placeholder_apply ~loc:e.pexp_loc
           ~attrs:e.pexp_attributes ~partial funct args)
    else None
  | _ -> None
