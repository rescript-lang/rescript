// Other names for the classes of Shapes.res, in another directory

type circle = Shapes.circle

// An annotation that repeats the abbreviated type's: the path from this file
// to the file of Shapes.res names the same class
@module("../shapes/shapes.js") @instanceOf("Circle")
type restated = Shapes.circle

// The annotation as Shapes.res writes it, which an interface that is printed
// for a module with `include Shapes` has: on a public abbreviation it names
// the abbreviated type's class
@module("./shapes.js") @instanceOf("Circle")
type copied = Shapes.circle

// The same with superclasses stated in the annotation: they are found where
// the class is, so they too name the classes of Shapes.res
@module("./shapes.js") @instanceOf({name: "Circle", extends: ["Shape"]})
type copiedStated = Shapes.statedCircle

let statedToCircle = (circle: copiedStated) => (circle :> Shapes.circle)

// A type of Shapes.res behind the abstract type of the interface, which
// states the class again
type hidden = Shapes.shape

let hide = shape => shape

// The same behind the abstract type of a signature
module type S = {
  @module("../shapes/shapes.js") @instanceOf("Shape")
  type t

  let make: unit => t
}

module Sealed: S = {
  type t = Shapes.shape

  let make = Shapes.makeShape
}

module Alias = Shapes

module Included = {
  include Shapes
}
