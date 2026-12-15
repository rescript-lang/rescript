type circle = Shapes.circle

@module("../shapes/shapes.js") @instanceOf("Circle")
type restated = Shapes.circle

@module("./shapes.js") @instanceOf("Circle")
type copied = Shapes.circle

@module("./shapes.js") @instanceOf({name: "Circle", extends: ["Shape"]})
type copiedStated = Shapes.statedCircle

let statedToCircle: copiedStated => Shapes.circle

@module("../shapes/shapes.js") @instanceOf("Shape")
type hidden

let hide: Shapes.shape => hidden

module type S = {
  @module("../shapes/shapes.js") @instanceOf("Shape")
  type t

  let make: unit => t
}

module Sealed: S

module Alias = Shapes

module Included: {
  @module("../shapes/shapes.js") @instanceOf("Shape")
  type shape = Shapes.shape

  @module("../shapes/shapes.js") @instanceOf("Circle")
  type circle = Shapes.circle
}
