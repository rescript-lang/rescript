// The file of Shapes.res by its path from this directory: the same class
@module("../geo/shapes.js") @instanceOf("Circle")
type circle

@unboxed
type value =
  | A(Shapes.circle)
  | B(circle)
