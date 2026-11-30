// Inlined by inline_arg_order_cross_module_test.res
@inline
let minus3 = (_x: int, a: int, b: int) => b - a

@inline
let callNext = (next: unit => int => int, x: int) => next()(x)
