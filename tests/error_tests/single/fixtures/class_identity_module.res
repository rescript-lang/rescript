module Three = {
  @module("three") @instanceOf("Object3D") type object3D
  @module("three") @instanceOf("Mesh") type mesh = private object3D
}

module Scene = {
  @instanceOf("Mesh") type mesh
}

// The global Mesh is not the Mesh that "three" exports
let toThree = (mesh: Scene.mesh) => (mesh :> Three.mesh)
