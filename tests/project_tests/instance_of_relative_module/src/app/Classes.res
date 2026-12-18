// In a directory next to those of Shapes.res and Other.res, in another
// package than Dep.res

@unboxed
type value =
  // A subclass is checked before its superclass
  | Circle(Shapes.circle)
  | Square(Shapes.square)
  | Polygon(Shapes.polygon)
  | Shape(Shapes.shape)
  // Another class: the same path from another file
  | OtherCircle(Other.circle)
  | Hexagon(ShapesDep.Dep.hexagon)
  | Emitter(Shapes.emitter)
  | Date(Shapes.date)
  | Plain({"plain": bool})

let kind = value =>
  switch value {
  | Circle(_) => "circle"
  | Square(_) => "square"
  | Polygon(_) => "polygon"
  | Shape(_) => "shape"
  | OtherCircle(_) => "other circle"
  | Hexagon(_) => "hexagon"
  | Emitter(_) => "emitter"
  | Date(_) => "date"
  | Plain(_) => "plain"
  }

let kinds = [
  kind(Circle(Shapes.makeCircle())),
  kind(Square(Shapes.makeSquare())),
  kind(Polygon(Shapes.makePolygon())),
  kind(Shape(Shapes.makeShape())),
  kind(OtherCircle(Other.makeCircle())),
  kind(Hexagon(ShapesDep.Dep.makeHexagon())),
  kind(Emitter(Shapes.makeEmitter())),
  kind(Date(Shapes.makeDate())),
  kind(Plain({"plain": true})),
]
