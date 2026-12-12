// The path of Shapes.res leads to another file from this directory: another
// class, which Shapes.circle does not state
@module("./shapes.js") @instanceOf("Circle")
type circle

let toCircle = (circle: Shapes.circle) => (circle :> circle)
