// The class of Class_types.res, declared again in a file beside it: one
// class, which a variant cannot have twice
@module("./shapes.js") @instanceOf("Circle")
type circle

@unboxed
type value =
  | A(Class_types.circle)
  | B(circle)
