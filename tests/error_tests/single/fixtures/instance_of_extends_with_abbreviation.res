@instanceOf("EventTarget") type eventTarget
@instanceOf("Node") type node = private eventTarget

// Over a class type, extends must list that type's class and then its
// superclasses: here ["Node", "EventTarget"]
@instanceOf({name: "Element", extends: ["Node"]})
type element = private node
