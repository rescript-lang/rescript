// Classes of a JavaScript file beside this one

@module("./shapes.js") @instanceOf("Shape")
type shape

@module("./shapes.js") @instanceOf("Circle")
type circle = private shape

// The class of circle again, with its superclass stated in the annotation
@module("./shapes.js") @instanceOf({name: "Circle", extends: ["Shape"]})
type statedCircle

@module("./shapes.js") @scope("scoped") @instanceOf("Square")
type square = private shape

// The module's default export
@module("./shapes.js") @instanceOf("default")
type polygon = private shape

// A class of a package and a global class, which are the same from every file
@module("node:events") @instanceOf("EventEmitter")
type emitter

@instanceOf("Date")
type date

@new @module("./shapes.js") external makeShape: unit => shape = "Shape"
@new @module("./shapes.js") external makeCircle: unit => circle = "Circle"

@new @module("./shapes.js") @scope("scoped")
external makeSquare: unit => square = "Square"

@new @module("./shapes.js") external makePolygon: unit => polygon = "default"
@new @module("node:events") external makeEmitter: unit => emitter = "EventEmitter"
@new external makeDate: unit => date = "Date"

@unboxed
type circleOrPlain =
  | Circle(circle)
  | Plain({"plain": bool})

// Inlined into the modules that call it
@inline
let isCircle = value =>
  switch value {
  | Circle(_) => true
  | Plain(_) => false
  }
