module WebAPI = {
  @instanceOf("Node") type node
  @instanceOf("Element") type element = private node
  let focus = (_: element) => ()
}

module ReactDOM = {
  @instanceOf("Element") type element
}

// Without `:>`, the type clash says why the coercion would fail too
let focus = (element: ReactDOM.element) => WebAPI.focus(element)
