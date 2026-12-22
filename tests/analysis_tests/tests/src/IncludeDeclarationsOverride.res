// An override makes the type checker constrain the module to its signature
// without the shadowed member. The copies keep the link to their origin.
module Base = {
  type t = A | B
  type r = {f: int}
  let bv = 1
  let other = 2
}
module Over = {
  include Base
  let other = 3
}
let a = Over.A
//           ^ref
let f = (x: Over.r) => x.f
//                       ^ref
let b = Over.bv + Base.bv
//           ^ref
let o = Over.other
//           ^ref
let r = Over.A
//           ^ren Q

// The same for members included from another file.
module OverLib = {
  include IncludeDeclarationsLib.MakeMore({
    type t = int
  })
  let made = 2
}
let lv = {OverLib.lf: 1}
//                ^ref
