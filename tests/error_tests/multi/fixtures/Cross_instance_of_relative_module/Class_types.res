// The class of a JavaScript file beside this one
module type S = {
  @module("./shapes.js") @instanceOf("Circle")
  type t
}
