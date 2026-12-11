module Dom = {
  @instanceOf("Element") type element
  @instanceOf("HTMLInputElement") type input = private element
}

module View = {
  @instanceOf("Element") type element
  let each = (f: element => unit, element: element) => f(element)
}

// The callback is called with elements, which are not all inputs
let focusInputs = (element: View.element) => View.each((input: Dom.input) => ignore(input), element)
