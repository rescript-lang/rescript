// Classes of one file that two modules of different directories name: the
// types of Shapes.res and Again.res with the class Circle are one class, so
// a variant has one of them, and the file is imported once

@unboxed
type value =
  | Square(Shapes.square)
  | Circle(Again.circle)
  | Plain({"plain": bool})

let kind = value =>
  switch value {
  | Square(_) => "square"
  | Circle(_) => "circle"
  | Plain(_) => "plain"
  }

let kinds = [
  kind(Square(Shapes.makeSquare())),
  kind(Circle(Again.makeCircle())),
  kind(Plain({"plain": true})),
]
