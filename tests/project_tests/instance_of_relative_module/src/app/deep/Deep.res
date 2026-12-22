// Two directories below the parent of that of Shapes.res

@unboxed
type value =
  | Circle(Shapes.circle)
  | Plain({"plain": bool})

let kind = value =>
  switch value {
  | Circle(_) => "circle"
  | Plain(_) => "plain"
  }

let kinds = [kind(Circle(Shapes.makeCircle())), kind(Plain({"plain": true}))]
