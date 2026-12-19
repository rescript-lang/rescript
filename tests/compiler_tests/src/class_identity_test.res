open Mocha
open Test_utils

%%raw(`
globalThis.ClassIdentityNode = class ClassIdentityNode {}
globalThis.ClassIdentityElement = class ClassIdentityElement extends globalThis.ClassIdentityNode {
  focus() { this.focused = true }
}
globalThis.ClassIdentityInput = class ClassIdentityInput extends globalThis.ClassIdentityElement {}
globalThis.ClassIdentityEvent = class ClassIdentityEvent {}
globalThis.ClassIdentityBase = class ClassIdentityBase {}
globalThis.ClassIdentityMiddle = class ClassIdentityMiddle extends globalThis.ClassIdentityBase {}
globalThis.ClassIdentityAlpha = class ClassIdentityAlpha extends globalThis.ClassIdentityMiddle {}
globalThis.ClassIdentityBeta = class ClassIdentityBeta extends globalThis.ClassIdentityMiddle {}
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

// Two packages' chains of the same classes, which an untagged variant
// combines: one says Middle extends Base, the other only that Beta extends
// Middle. Beta is still checked before Base, although Middle has no case.
module Chains = {
  module One = {
    @instanceOf("ClassIdentityBase") type base
    @instanceOf("ClassIdentityMiddle") type middle = private base
    @instanceOf("ClassIdentityAlpha") type alpha = private middle
  }

  module Other = {
    @instanceOf("ClassIdentityMiddle") type middle
    @instanceOf("ClassIdentityBeta") type beta = private middle

    @new external makeBeta: unit => beta = "ClassIdentityBeta"
  }

  @unboxed type t = Base(One.base) | Alpha(One.alpha) | Beta(Other.beta)

  let kind = value =>
    switch value {
    | Base(_) => "base"
    | Alpha(_) => "alpha"
    | Beta(_) => "beta"
    }
}

// Two declarations that contradict each other: one says Element extends
// Node, the other Node extends Element. Their classes are then each other's
// subclass, and the first in declaration order is checked first.
module Contradicting = {
  module One = {
    @instanceOf("ClassIdentityNode") type node
    @instanceOf("ClassIdentityElement") type element = private node
  }

  module Other = {
    @instanceOf("ClassIdentityElement") type element
    @instanceOf("ClassIdentityNode") type node = private element
  }

  @unboxed type t = Node(Other.node) | Element(One.element)

  let kind = value =>
    switch value {
    | Node(_) => "node"
    | Element(_) => "element"
    }
}

// A contradicting pair among other cases: Middle and Alpha state each other,
// Beta is a real subclass of Middle, Base is a superclass of both, and Event
// is unrelated. Beta is checked before the pair, the pair in declaration
// order, and Base after it.
module CycleAmongOthers = {
  module Honest = {
    @instanceOf("ClassIdentityBase") type base
    @instanceOf("ClassIdentityMiddle") type middle = private base
    @instanceOf("ClassIdentityAlpha") type alpha = private middle
    @instanceOf("ClassIdentityBeta") type beta = private middle

    @new external makeBase: unit => base = "ClassIdentityBase"
    @new external makeAlpha: unit => alpha = "ClassIdentityAlpha"
    @new external makeBeta: unit => beta = "ClassIdentityBeta"
  }

  module Contradicting = {
    @instanceOf("ClassIdentityAlpha") type alpha
    @instanceOf("ClassIdentityMiddle") type middle = private alpha
  }

  @unboxed
  type t =
    | Middle(Contradicting.middle)
    | Alpha(Honest.alpha)
    | Event(Class_identity_dom.event)
    | Base(Honest.base)
    | Beta(Honest.beta)

  let kind = value =>
    switch value {
    | Middle(_) => "middle"
    | Alpha(_) => "alpha"
    | Event(_) => "event"
    | Base(_) => "base"
    | Beta(_) => "beta"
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

  test("the chains of all cases order the class checks", () => {
    eq(__LOC__, "beta", Chains.kind(Beta(Chains.Other.makeBeta())))
  })

  test("contradicting chains are checked in declaration order", () => {
    eq(__LOC__, "node", Contradicting.kind(Obj.magic(input)))
  })

  test("a contradicting pair goes after its real subclasses and before its superclasses", () => {
    open CycleAmongOthers
    eq(__LOC__, "beta", kind(Beta(Honest.makeBeta())))
    eq(__LOC__, "middle", kind(Alpha(Honest.makeAlpha())))
    eq(__LOC__, "base", kind(Base(Honest.makeBase())))
    eq(__LOC__, "event", kind(Event(Class_identity_dom.makeEvent())))
  })
})
