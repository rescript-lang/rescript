module A = {
  @module("./shapes.js") @instanceOf("Circle") type circle
}

module B = {
  @module("./shapes.js") @instanceOf("Circle") type circle
  let area = (_: circle) => 0.
}

// Without `:>`, the type clash says why the coercion would fail too
let area = (circle: A.circle) => B.area(circle)
