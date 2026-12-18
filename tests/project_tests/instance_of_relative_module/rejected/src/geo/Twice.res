// Two types of one class cannot be told apart
@unboxed
type value =
  | A(Shapes.circle)
  | B(Shapes2.circle)
