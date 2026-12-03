module Base = {
  type t = A | B
  type r = {f: int}
  let bv = 1
}
include Base
let k = Base.A
let k2 = A
