module WebAPI = {
  @instanceOf("Node") type node
  @instanceOf("Element") type element = private node
}

module ReactDOM = {
  @instanceOf("Element") type element
}

// The array could then hold a ReactDOM.element, which states fewer classes
let toReactDOM = (elements: array<WebAPI.element>) => (elements :> array<ReactDOM.element>)
