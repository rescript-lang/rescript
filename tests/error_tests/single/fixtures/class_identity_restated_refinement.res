module W = {
  @instanceOf("Element") type element
  @get external isConnected: element => bool = "isConnected"
}

module V: {
  @instanceOf("Element") type checked = private W.element
  let check: W.element => option<checked>
} = {
  @instanceOf("Element") type checked = W.element
  let check = el => W.isConnected(el) ? Some(el) : None
}

// V.checked restates the class of W.element, so only V.check makes its values
let bypass = (x: W.element) => (x :> V.checked)
