module W = {
  @instanceOf("Element") type element
}

type shape = {secret: int}

module Mine = {
  @instanceOf("Element") type el = private shape
}

// Not every element is a shape: only Mine makes values of Mine.el
let read = (x: W.element) => ((x :> Mine.el) :> shape).secret
