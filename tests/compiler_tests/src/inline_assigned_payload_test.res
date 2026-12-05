// A [Some], a tuple or a module field made from a variable that is assigned
// later must keep the value the variable had when it was made.
open Mocha
open Test_utils

module Lib = Inline_assigned_payload_lib

@inline(never)
let someBeforeAssign = () => Lib.someBeforeAssign(3, "a", "b")

@inline(never)
let tupleBeforeAssign = () => Lib.tupleBeforeAssign(3, "a", "b")

@inline(never)
let nullableBeforeAssign = () => Lib.nullableBeforeAssign(3, Nullable.make("a"), Nullable.null)

@inline(never)
let moduleFieldBeforeAssign = () => Lib.moduleFieldBeforeAssign(3, module(Lib.A), module(Lib.B))

@inline(never)
let getBeforeAssign = () => Lib.getBeforeAssign(3, module(Lib.A), module(Lib.B))

// With parameters as arguments, the bodies are inlined while compiling to
// JavaScript.
@inline(never)
let someLate = (n, q) => Lib.someBeforeAssign(n, q, "b")

describe(__MODULE__, () => {
  test("the payload of a Some, made before its variable is assigned", () => {
    eq(__LOC__, Some(("a", "b")), someBeforeAssign())
  })

  test("the field of a tuple, made before its variable is assigned", () => {
    eq(__LOC__, ("a", "b"), tupleBeforeAssign())
  })

  test("a nullable converted to an option before its variable is assigned", () => {
    eq(__LOC__, "a", nullableBeforeAssign())
  })

  test("a module field, read before its variable is assigned", () => {
    eq(__LOC__, ("a", "b"), moduleFieldBeforeAssign())
  })

  test("a module field bound to a variable before its variable is assigned", () => {
    eq(__LOC__, ("a", "b"), getBeforeAssign())
  })

  test("the payload of a Some, inlined while compiling to JavaScript", () => {
    eq(__LOC__, Some(("a", "b")), someLate(3, "a"))
  })
})
