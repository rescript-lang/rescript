val to_call :
  ?function_attrs:Parsetree.attributes ->
  Parsetree.expression ->
  Parsetree.expression
(** The call that an array access stands for: [Array.get(arr, i)] for [arr[i]]
    and [Array.set(arr, i, v)] for [arr[i] = v], where [Array] is whatever
    module of that name is in scope. The function's location is that of the
    brackets. Any other expression is returned as it is. *)
