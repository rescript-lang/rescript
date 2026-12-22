// The path of Shapes.res, which names another file from here

@module("./shapes.js") @instanceOf("Circle")
type circle

@new @module("./shapes.js") external makeCircle: unit => circle = "Circle"
