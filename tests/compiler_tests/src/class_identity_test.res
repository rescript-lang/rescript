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

// Declarations that contradict each other about Base and Middle. At most one
// of the two is a case, so the order of the cases is still clear: Alpha and
// Beta are subclasses of Base by either declaration.
module ContradictingElsewhere = {
  module Wrong = {
    @instanceOf("ClassIdentityMiddle") type middle
    @instanceOf("ClassIdentityBase") type base = private middle
    @instanceOf("ClassIdentityBeta") type beta = private base

    @new external makeBeta: unit => beta = "ClassIdentityBeta"
  }

  @unboxed type noCase = Alpha(Chains.One.alpha) | Beta(Wrong.beta)

  let noCaseKind = value =>
    switch value {
    | Alpha(_) => "alpha"
    | Beta(_) => "beta"
    }

  @unboxed
  type oneCase = Base(Chains.One.base) | Alpha(Chains.One.alpha) | Beta(Wrong.beta)

  let oneCaseKind = value =>
    switch value {
    | Base(_) => "base"
    | Alpha(_) => "alpha"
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

  test("a contradiction that involves at most one case is accepted", () => {
    open ContradictingElsewhere
    eq(__LOC__, "beta", noCaseKind(Beta(Wrong.makeBeta())))
    eq(__LOC__, "beta", oneCaseKind(Beta(Wrong.makeBeta())))
  })
})
