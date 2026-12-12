module WebAPI = {
  @instanceOf("Node") type node
  @instanceOf("Element") type element = private node
  let focusFirst = (_: option<element>) => ()
}

module ReactDOM = {
  @instanceOf("Element") type element
}

// Class types inside the clashing types are explained too
let f = (el: option<ReactDOM.element>) => WebAPI.focusFirst(el)
