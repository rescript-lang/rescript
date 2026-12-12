// In a source directory configured as "src/../extra": the checks import
// from its outputs as from those of any other directory

@unboxed
type value =
  | Circle(Shapes.circle)
  | Hexagon(ShapesDep.Dep.hexagon)
  | Plain({"plain": bool})

let kind = value =>
  switch value {
  | Circle(_) => "circle"
  | Hexagon(_) => "hexagon"
  | Plain(_) => "plain"
  }

let kinds = [
  kind(Circle(Shapes.makeCircle())),
  kind(Hexagon(ShapesDep.Dep.makeHexagon())),
  kind(Plain({"plain": true})),
]
