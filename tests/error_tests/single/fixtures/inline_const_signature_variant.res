module type S = {
  type t = A | B
  @inline(1) let x: t
}
