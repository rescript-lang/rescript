// The path of Signature.res leads to another file from this directory
module M: Signature.S = {
  @module("./shapes.js") @instanceOf("Circle")
  type t
}
