// A class of a JavaScript file beside this one

@module("./shapes.js") @instanceOf("Circle")
type circle

@new @module("./shapes.js") external makeCircle: unit => circle = "Circle"
