open Mocha
open Test_utils

%%raw(`
globalThis.ClassIdentityTarget = class ClassIdentityTarget {}
globalThis.ClassIdentityNode = class ClassIdentityNode extends globalThis.ClassIdentityTarget {}
globalThis.ClassIdentityElement = class ClassIdentityElement extends globalThis.ClassIdentityNode {
  focus() { this.focused = true }
}
globalThis.ClassIdentityInput = class ClassIdentityInput extends globalThis.ClassIdentityElement {}
globalThis.ClassIdentityEvent = class ClassIdentityEvent {}
`)

// Another package's declarations of the same classes
module View = {
  @instanceOf("ClassIdentityNode") type node
  @instanceOf("ClassIdentityElement") type element = private node
}

// A third package's declaration, which states no superclass
module Slice = {
  @instanceOf("ClassIdentityElement") type element
}

// A declaration that states its superclasses in its annotation, without
// declaring a type for each of them
module Stated = {
  @instanceOf({name: "ClassIdentityElement", extends: ["ClassIdentityNode"]})
  type element

  // A public abbreviation may repeat the annotation exactly; it is then the
  // same class, not a subclass. Generated interfaces for `module B = A`
  // contain such declarations.
  @instanceOf({name: "ClassIdentityElement", extends: ["ClassIdentityNode"]})
  type again = element

  // A private one with the same class and superclasses restates that class,
  // like `@instanceOf("ClassIdentityElement") type t = private element`
  @instanceOf({name: "ClassIdentityElement", extends: ["ClassIdentityNode"]})
  type refined = private element

  // A leaf class whose values have fields, over a private record or object
  // type
  type fields = {focused: bool}

  @instanceOf({
    name: "ClassIdentityInput",
    extends: ["ClassIdentityElement", "ClassIdentityNode"],
  })
  type input = private fields

  @instanceOf({
    name: "ClassIdentityInput",
    extends: ["ClassIdentityElement", "ClassIdentityNode"],
  })
  type inputObject = private {"focused": bool}

  @unboxed type nodeOrInput = Node(View.node) | Input(input)

  let isInput = value =>
    switch value {
    | Node(_) => false
    | Input(_) => true
    }

  // Over a class type, the record form may list exactly that type's class
  // and its superclasses. Here input is declared a subclass of View.element.
  @instanceOf({
    name: "ClassIdentityInput",
    extends: ["ClassIdentityElement", "ClassIdentityNode"],
  })
  type inputOverElement = private View.element

  @new external makeNode: unit => View.node = "ClassIdentityNode"

  // The stated superclass orders the cases: an element is checked first,
  // though its case comes second
  @unboxed type nodeOrElement = Node(View.node) | Element(element)

  let kind = value =>
    switch value {
    | Node(_) => "node"
    | Element(_) => "element"
    }
}

// A case's list of superclasses also orders the other cases: Input lists
// Element before Node, so an Element case is checked before a Node case,
// although neither declaration here states a superclass
module ListedOrder = {
  @instanceOf("ClassIdentityNode") type node
  @instanceOf("ClassIdentityElement") type element

  @instanceOf({
    name: "ClassIdentityInput",
    extends: ["ClassIdentityElement", "ClassIdentityNode"],
  })
  type input

  @new external makeElement: unit => element = "ClassIdentityElement"

  @unboxed type t = Node(node) | Input(input) | Element(element)

  let kind = value =>
    switch value {
    | Node(_) => "node"
    | Input(_) => "input"
    | Element(_) => "element"
    }
}

// Stated superclasses are trusted, so two classes can state each other. Then
// the classes of the cycle are checked before the superclasses they state.
module Cycle = {
  @instanceOf({name: "ClassIdentityNode", extends: ["ClassIdentityElement"]})
  type node

  @unboxed type nodeOrElement = Node(node) | Element(Stated.element)

  let kind = value =>
    switch value {
    | Node(_) => "node"
    | Element(_) => "element"
    }

  // Element and Input state each other, and both state Node and Target.
  // Both must be checked before Node and Target.
  @instanceOf("ClassIdentityTarget") type target

  @instanceOf({name: "ClassIdentityNode", extends: ["ClassIdentityTarget"]})
  type targetNode

  @instanceOf({
    name: "ClassIdentityElement",
    extends: ["ClassIdentityInput", "ClassIdentityNode", "ClassIdentityTarget"],
  })
  type element

  @instanceOf({
    name: "ClassIdentityInput",
    extends: ["ClassIdentityElement", "ClassIdentityNode", "ClassIdentityTarget"],
  })
  type input

  @unboxed
  type withSuperclasses =
    | Target(target)
    | Node(targetNode)
    | Element(element)
    | Input(input)

  let kindWithSuperclasses = value =>
    switch value {
    | Target(_) => "target"
    | Node(_) => "node"
    | Element(_) => "element"
    | Input(_) => "input"
    }
}

// Two packages' declarations of the classes that a module exports
module Three = {
  @module("three") @instanceOf("Object3D") type object3D
  @module("three") @instanceOf("Mesh") type mesh = private object3D
}

module Scene = {
  @module("three") @instanceOf("Object3D") type object3D
  @module("three") @instanceOf("Mesh") type mesh = private object3D
  @module("three") @instanceOf("SkinnedMesh") type skinnedMesh = private mesh
}

// The classes of a relative module, which only their own declarations reach
module Shapes = {
  @module("./class_identity_shapes.js") @instanceOf("Shape") type shape

  @module("./class_identity_shapes.js") @instanceOf("Circle")
  type circle = private shape
}

// These are only type checked: a coercion compiles to its operand
let toThree = (mesh: Scene.skinnedMesh) => (mesh :> Three.mesh)
let toObject3D = (mesh: Scene.skinnedMesh) => (mesh :> Three.object3D)
let toScene = (meshes: array<Three.mesh>) => (meshes :> array<Scene.mesh>)
let toShape = (circle: Shapes.circle) => (circle :> Shapes.shape)

// Superclasses stated in the annotation are found where the class is
module StatedScene = {
  @module("three") @instanceOf({name: "SkinnedMesh", extends: ["Mesh", "Object3D"]})
  type skinnedMesh
}

let statedToThree = (mesh: StatedScene.skinnedMesh) => (mesh :> Three.mesh)
let statedToScene = (mesh: Scene.skinnedMesh) => (mesh :> StatedScene.skinnedMesh)

let input = Class_identity_dom.makeInput()

// Whether two values of any types are the same JavaScript value
let same = (a: 'a, b: 'b) => a === Obj.magic(b)

describe(__MODULE__, () => {
  test("a class type coerces to another declaration of its class", () => {
    let element = (input :> Class_identity_dom.element)
    ok(__LOC__, same(element :> View.element, input))
    ok(__LOC__, same(input :> View.element, input))
    ok(__LOC__, same(input :> View.node, input))
  })

  test("a class type coerces to a declaration that states fewer classes", () => {
    let element = (input :> View.element)
    ok(__LOC__, same(element :> Slice.element, input))
    ok(__LOC__, same(input :> Slice.element, input))
  })

  test("a class type coerces to and from a declaration that states its superclasses", () => {
    let element = (input :> Stated.element)
    ok(__LOC__, same(element, input))
    ok(__LOC__, same(element :> View.element, input))
    ok(__LOC__, same(element :> View.node, input))
  })

  test("a class with stated superclasses can abbreviate a private record or object type", () => {
    Class_identity_dom.focus(input :> Class_identity_dom.element)
    let stated: Stated.input = Obj.magic(input)
    ok(__LOC__, (stated :> Stated.fields).focused)
    ok(__LOC__, same(stated :> View.element, input))
    let object: Stated.inputObject = Obj.magic(input)
    ok(__LOC__, (object :> {"focused": bool})["focused"])
    ok(__LOC__, Stated.isInput(Obj.magic(input)))
    ok(__LOC__, !Stated.isInput(Node(Stated.makeNode())))
  })

  test("the record form can list the abbreviated class type's class and superclasses", () => {
    let overElement: Stated.inputOverElement = Obj.magic(input)
    ok(__LOC__, same(overElement :> View.element, input))
    ok(__LOC__, same(overElement :> Class_identity_dom.input, input))
  })

  test("a stated superclass orders the cases of an untagged variant", () => {
    eq(__LOC__, "element", Stated.kind(Obj.magic(input)))
    eq(__LOC__, "node", Stated.kind(Node(Stated.makeNode())))
  })

  test("a case's superclasses order the other cases", () => {
    eq(__LOC__, "input", ListedOrder.kind(Obj.magic(input)))
    eq(__LOC__, "element", ListedOrder.kind(Element(ListedOrder.makeElement())))
  })

  test(
    "classes that state each other as superclasses are checked before their other superclasses",
    () => {
      eq(__LOC__, "node", Cycle.kind(Obj.magic(input)))
      eq(__LOC__, "element", Cycle.kindWithSuperclasses(Obj.magic(input)))
    },
  )

  test("two declarations of a class are equal inside other types", () => {
    let elements = [input :> Class_identity_dom.element]
    let viewElements = (elements :> array<View.element>)
    eq(__LOC__, 1, Array.length(viewElements))
    let cell = ref(Some(input :> View.element))
    let domCell = (cell :> ref<option<Class_identity_dom.element>>)
    ok(__LOC__, same(domCell, cell))
  })
})
