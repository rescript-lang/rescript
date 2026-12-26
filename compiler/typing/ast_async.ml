let rec dig_async_payload_from_function (expr : Parsetree.expression) =
  match expr.pexp_desc with
  | Pexp_fun {async} -> async
  | Pexp_braces {expr} -> dig_async_payload_from_function expr
  | _ -> false
