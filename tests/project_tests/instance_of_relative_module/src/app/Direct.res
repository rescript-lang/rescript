// A check of a class of a package that this one does not depend on, in a
// variant of a package that does

let kind = (value: ShapesFacade.value) =>
  switch value {
  | Triangle(_) => "triangle"
  | Plain(_) => "plain"
  }

let kinds = [kind(ShapesFacade.triangle()), kind(Plain({"plain": true}))]
