// The same path, written in another file: a class is the class of the file
// that declares its type, so this is another one
module M: Class_types.S = {
  @module("./shapes.js") @instanceOf("Circle")
  type t
}
