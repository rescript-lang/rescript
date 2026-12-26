// Two declarations of the DOM classes that contradict each other
module Dom = {
  @instanceOf("Node") type node
  @instanceOf("Element") type element = private node
}

module Wrong = {
  @instanceOf("Element") type element
  @instanceOf("Node") type node = private element
}

@unboxed type t = Node(Wrong.node) | Element(Dom.element)
