module type S = {
  let s: int
}
module N: S
module M: S
// A is an alias to N in the implementation, so A.s is N.s.
module A: {
  let s: int
//    ^ref
}
