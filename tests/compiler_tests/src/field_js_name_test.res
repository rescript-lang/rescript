open Mocha
open Test_utils

external raw: 'a => 'b = "%identity"
@inline(never) let id = x => x

// Only the JavaScript names of two fields must differ. These types are close to
// a collision but don't have one.
type renamedAway = {@as("x") \"Foo": int, @as("Foo") y: int}

// An @as or @tag string keeps its quotes in JavaScript. Only a quoted
// identifier loses them.
type quotedAs = {@as("\\\"Foo\"") a: int, @as("Foo") b: int}
@tag("\\\"Kind\"") type quotedTag = QuotedTag({\"Kind": int})

type swapped = {@as("b") a: int, @as("a") b: string}
type partlySwapped = {@as("d") c: int, @as("c") e: string}
type swappedInline = Swapped({@as("b") a: int, @as("a") b: string})

type renamed = {@as("g") f: int}
type swappedSpread = {...renamed, @as("f") g: int}

// The tag is named like the second argument, but no case has two.
@tag("_1") type tagLikeArgument = OneArgument(int) | Record({x: int})

// Only thrown values get an `Error` field, and only exceptions are thrown.
type extensible = ..
type extensible += X({@as("Error") y: int, @as("TAG") z: int})
type extensibleAlias = extensible = ..
type extensibleAlias += Y({@as("Error") y: int})

exception E({error: int, @as("TAG") tag: int})

describe(__MODULE__, () => {
  test("a field can take the name another field was renamed from", () => {
    eq(__LOC__, raw(id({\"Foo": 1, y: 2})), {"x": 1, "Foo": 2})
    eq(__LOC__, raw(id({a: 1, b: "x"})), {"b": 1, "a": "x"})
    eq(__LOC__, raw(id({c: 1, e: "x"})), {"d": 1, "c": "x"})
    eq(__LOC__, raw(id(Swapped({a: 1, b: "x"}))), {"TAG": "Swapped", "b": 1, "a": "x"})
    eq(__LOC__, raw(id({f: 1, g: 2})), {"g": 1, "f": 2})
  })

  test("an @as or @tag string keeps its quotes", () => {
    eq(__LOC__, raw(id(({a: 1, b: 2}: quotedAs))), {"\\\"Foo\"": 1, "Foo": 2})
    eq(__LOC__, raw(id(QuotedTag({\"Kind": 1}))), {"\\\"Kind\"": "QuotedTag", "Kind": 1})
  })

  test("fields with swapped names are read, updated and matched correctly", () => {
    let swapped = id({a: 1, b: "x"})
    eq(__LOC__, (swapped.a, swapped.b), (1, "x"))
    eq(__LOC__, raw({...swapped, a: 5}), {"b": 5, "a": "x"})
    switch id(Swapped({a: 1, b: "x"})) {
    | Swapped({a, b}) => eq(__LOC__, (a, b), (1, "x"))
    }
  })

  test("the tag can have the name of an argument that no case has", () => {
    eq(__LOC__, raw(id(OneArgument(1))), {"_1": "OneArgument", "_0": 1})
    eq(__LOC__, raw(id(Record({x: 1}))), {"_1": "Record", "x": 1})
  })

  test("extensible variants and exceptions only reserve their own fields", () => {
    switch id(X({y: 1, z: 2})) {
    | X({y, z}) => eq(__LOC__, (y, z), (1, 2))
    | _ => assert(false)
    }
    switch id(Y({y: 1})) {
    | Y({y}) => eq(__LOC__, y, 1)
    | _ => assert(false)
    }
    switch throw(id(E({error: 1, tag: 2}))) {
    | exception E({error, tag}) => eq(__LOC__, (error, tag), (1, 2))
    | _ => assert(false)
    }
  })
})
