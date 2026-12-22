// The class of Shapes.circle by its path from this directory: a private
// abbreviation that restates its class names no class, so nothing coerces
// into it by class
@module("../geo/shapes.js") @instanceOf("Circle")
type restated = private Shapes.circle

let toRestated = (circle: Shapes.circle) => (circle :> restated)
