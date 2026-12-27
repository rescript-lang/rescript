val to_call :
  ?module_name:string ->
  ?function_attrs:Parsetree.attributes ->
  Parsetree.expression ->
  Parsetree.expression
(** The call that an array access stands for: [Stdlib_Array.get(arr, i)] for
    [arr[i]] and [Stdlib_Array.set(arr, i, v)] for [arr[i] = v]. The function's
    location is that of the brackets. Any other expression is returned as it
    is.

    [Stdlib_Array] is the compilation unit behind the standard library's
    [Array]. The type checker looks it up without the modules in scope, so
    neither Belt's [Array] after [open Belt] nor a local module of either name
    changes the meaning of [arr[i]]. [Stdlib_Array] and the modules it depends
    on can't use [arr[i]] themselves.

    Only the v0 AST passes another [module_name], see [Ast_mapper_to0]. *)
