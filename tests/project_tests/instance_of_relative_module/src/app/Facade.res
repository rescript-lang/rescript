// Other names for the classes of Shapes.res, in another directory

type circle = Shapes.circle

// An annotation that repeats the abbreviated type's names its class: the
// path is still the one from Shapes.res
@module("./shapes.js") @instanceOf("Circle")
type restated = Shapes.circle

module Alias = Shapes

module Included = {
  include Shapes
}
