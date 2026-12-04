module Base = {
  let bv = 1
  //  ^ref
}
include Base
let u = bv
//      ^ref
