// A class of Mover.res, which the test moves to another directory

@unboxed
type value =
  | Circle(Mover.circle)
  | Plain({"plain": bool})

let kind = value =>
  switch value {
  | Circle(_) => "circle"
  | Plain(_) => "plain"
  }

let kinds = [kind(Circle(Mover.makeCircle())), kind(Plain({"plain": true}))]
