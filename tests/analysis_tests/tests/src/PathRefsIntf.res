module type S = {
  let s: int
}
module N = {
  let s = 1
  //  ^ref
}
module M = {
  let s = 2
}
module A = N
