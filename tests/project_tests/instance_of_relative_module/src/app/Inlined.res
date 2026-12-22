// The check of a function of Shapes.res, inlined into a module of another
// directory

let kinds = [Shapes.isCircle(Circle(Shapes.makeCircle())), Shapes.isCircle(Plain({"plain": true}))]
