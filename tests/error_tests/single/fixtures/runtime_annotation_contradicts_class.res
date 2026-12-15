// The message shows element's class together with its superclass, in the
// record form, although a chain declares them
@instanceOf("Node") type node
@instanceOf("Element") type element = private node

@typeOf("string")
type t = element
