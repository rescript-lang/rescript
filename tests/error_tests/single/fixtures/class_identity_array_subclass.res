module Dom = {
  @instanceOf("Element") type element
  @instanceOf("HTMLInputElement") type input = private element
}

module View = {
  @instanceOf("Element") type element
  let mountAll = (_: array<element>) => ()
}

// An array written at an argument takes another declaration of its element
// class, but a subclass only with `:>`
let mountInput = (input: Dom.input) => View.mountAll([input])
