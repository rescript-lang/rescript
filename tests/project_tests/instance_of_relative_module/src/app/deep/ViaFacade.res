// Classes of Shapes.res under the names of Facade.res, which is in another
// directory than both

@unboxed type abbreviated = Circle(Facade.circle) | Plain({"plain": bool})
@unboxed type restated = Circle(Facade.restated) | Plain({"plain": bool})
@unboxed type aliased = Circle(Facade.Alias.circle) | Plain({"plain": bool})

@unboxed
type included =
  | Circle(Facade.Included.circle)
  | Shape(Facade.Included.shape)
  | Plain({"plain": bool})

let abbreviated = (value: abbreviated) =>
  switch value {
  | Circle(_) => "circle"
  | Plain(_) => "plain"
  }

let restated = (value: restated) =>
  switch value {
  | Circle(_) => "circle"
  | Plain(_) => "plain"
  }

let aliased = (value: aliased) =>
  switch value {
  | Circle(_) => "circle"
  | Plain(_) => "plain"
  }

let included = (value: included) =>
  switch value {
  | Circle(_) => "circle"
  | Shape(_) => "shape"
  | Plain(_) => "plain"
  }

let circle = Shapes.makeCircle()

let kinds = [
  abbreviated(Circle(circle)),
  restated(Circle(circle)),
  aliased(Circle(circle)),
  included(Circle(circle)),
  included(Shape(Shapes.makeShape())),
  included(Plain({"plain": true})),
]
