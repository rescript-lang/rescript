module A = {
  @module("./shapes.js") @instanceOf("Circle") type circle
}

module B = {
  @module("./shapes.js") @instanceOf("Circle") type circle
}

// In two files of different directories, these would be two classes
let toB = (circle: A.circle) => (circle :> B.circle)
