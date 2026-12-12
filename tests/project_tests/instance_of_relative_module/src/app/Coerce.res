// Shapes.res and Again.res name one file, each by its path from its own
// directory: one class, so a declaration of it coerces to the other
let toAgain = (circle: Shapes.circle) => (circle :> Again.circle)
