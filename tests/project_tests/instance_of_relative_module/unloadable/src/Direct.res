// A check of a class of a package that this one does not depend on: the
// file of the class cannot be found from here

let kind = (value: ShapesFacade.value) =>
  switch value {
  | Triangle(_) => "triangle"
  | Plain(_) => "plain"
  }
