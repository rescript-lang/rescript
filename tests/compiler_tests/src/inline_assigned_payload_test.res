// A [Some] or a tuple made from a variable that is assigned later must keep
// the value the variable had when it was made.
open Mocha
open Test_utils

let someBeforeAssign = () => Inline_assigned_payload_lib.someBeforeAssign(3, "a", "b")

let tupleBeforeAssign = () => Inline_assigned_payload_lib.tupleBeforeAssign(3, "a", "b")

let nullableBeforeAssign = () =>
  Inline_assigned_payload_lib.nullableBeforeAssign(3, Nullable.make("a"), Nullable.null)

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
})
