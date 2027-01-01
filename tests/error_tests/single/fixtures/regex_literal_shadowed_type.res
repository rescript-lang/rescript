// A local module takes the place of the one that has the type of regular
// expressions
module Stdlib_RegExp = {
  type t<'a> = array<'a>
}

let x = /ab/g
let y: array<int> = x
