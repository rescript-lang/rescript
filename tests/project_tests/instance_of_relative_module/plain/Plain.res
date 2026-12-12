// Compiled without a package, so the path stays as it is written

@module("./shapes.js") @instanceOf("Circle")
type circle

@unboxed
type value =
  | Circle(circle)
  | Plain({"plain": bool})

let kind = value =>
  switch value {
  | Circle(_) => "circle"
  | Plain(_) => "plain"
  }
