// Names the shapes.js beside it, so another file when the test moves it to
// the directory of Shapes.res

@module("./shapes.js") @instanceOf("Circle")
type circle

@new @module("./shapes.js") external makeCircle: unit => circle = "Circle"
