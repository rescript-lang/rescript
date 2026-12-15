// Mesh comes from "three" but its superclass is a global. The record form
// cannot say that, so the message names only the class.
@instanceOf("EventTarget") type target
@module("three") @instanceOf("Mesh") type mesh = private target

@typeOf("string")
type t = mesh
