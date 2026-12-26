// A signature has no expressions: open, exception and external are always
// keywords here, and the items after an error are kept.
exception /
let a: int
open 1
let b: int
external = 2
let c: int
// Escaped, the word is a name, which starts no item
\"open"
let d: int
module type S = {
  \"external"
  let e: int
}
