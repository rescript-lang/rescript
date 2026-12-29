open Mocha
open Test_utils

external raw: 'a => 'b = "%identity"
@inline(never) let id = x => x

// Only the JavaScript names of two fields must differ. These types are close to
// a collision but don't have one.
type renamedAway = {@as("x") \"Foo": int, @as("Foo") y: int}

type swapped = {@as("b") a: int}
type swappedSpread = {...swapped, @as("a") b: int}

// Only thrown values get an `Error` field, and only exceptions are thrown.
type extensible = ..
type extensible += X({@as("Error") y: int, @as("TAG") z: int})

exception E({error: int, @as("TAG") tag: int})

describe(__MODULE__, () => {
  test("a field can take the name another field was renamed from", () => {
    eq(__LOC__, raw(id({\"Foo": 1, y: 2})), {"x": 1, "Foo": 2})
    eq(__LOC__, raw(id({a: 1, b: 2})), {"b": 1, "a": 2})
  })

  test("extensible variants and exceptions only reserve their own fields", () => {
    switch id(X({y: 1, z: 2})) {
    | X({y, z}) => eq(__LOC__, (y, z), (1, 2))
    | _ => assert(false)
    }
    switch throw(id(E({error: 1, tag: 2}))) {
    | exception E({error, tag}) => eq(__LOC__, (error, tag), (1, 2))
    | _ => assert(false)
    }
  })
})
