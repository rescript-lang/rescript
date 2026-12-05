type circle = Shapes.circle

@module("./shapes.js") @instanceOf("Circle")
type restated = Shapes.circle

module Alias = Shapes

module Included: {
  @module("./shapes.js") @instanceOf("Shape")
  type shape = Shapes.shape

  @module("./shapes.js") @instanceOf("Circle")
  type circle = Shapes.circle
}
