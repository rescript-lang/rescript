// The file of Shapes.res, named from another directory

@module("../shapes/shapes.js") @instanceOf("Circle")
type circle

@new @module("../shapes/shapes.js") external makeCircle: unit => circle = "Circle"
