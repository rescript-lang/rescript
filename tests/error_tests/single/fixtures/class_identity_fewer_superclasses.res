module WebAPI = {
  @instanceOf("Node") type node
  @instanceOf("Element") type element = private node
}

module ReactDOM = {
  @instanceOf("Element") type element
}

// ReactDOM.element does not state that an element is a node
let toWebAPI = (element: ReactDOM.element) => (element :> WebAPI.element)
