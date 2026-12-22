open Mocha
open Test_utils

%%raw(`
globalThis.ClassIdentityNode = class ClassIdentityNode {}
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

  test("two declarations of a class are equal inside other types", () => {
    let elements = [input :> Class_identity_dom.element]
    let viewElements = (elements :> array<View.element>)
    eq(__LOC__, 1, Array.length(viewElements))
    let cell = ref(Some(input :> View.element))
    let domCell = (cell :> ref<option<Class_identity_dom.element>>)
    ok(__LOC__, same(domCell, cell))
  })
})
