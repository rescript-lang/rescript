// `React.element` and `Node.document` share a type constructor, but only one
// of them is a JSX element
module Node = {
  type t<'kind>
  type document = t<[#document]>
}

module React = {
  type element = Node.t<[#element]>
}

@val external document: Node.document = "document"

let f = () => {
  document
  Console.log("done")
}
