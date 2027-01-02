val to_call : Parsetree.expression -> Parsetree.expression
(** The call as written, with an identifier [_] for each placeholder. For code
    that looks at the parts of a call and not at what it evaluates to. Any other
    expression is returned as it is. *)

val to_function :
  ?function_attrs:Parsetree.attributes ->
  Parsetree.expression ->
  Parsetree.expression
(** The function that a call with placeholders stands for: [__x => f(__x, y)]
    for [f(_, y)]. The parameter has another name if the call already uses
    [__x]. Any other expression is returned as it is. *)

val of_function : Parsetree.expression -> Parsetree.expression option
(** The inverse of [to_function], whatever the name of the parameter. [None] if
    the expression isn't a function of that form. *)
