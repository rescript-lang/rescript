// A function whose raw code reads names stays a function: inlined, the names
// would be missing or belong to other variables.
open Mocha
open Test_utils

module Lib = Inline_raw_code_lib

let x = Math.Int.abs(-100)

@warning("-113") @inline
let readsParameterHere = (y: int): int => %raw(`y + 2`)

let y = Math.Int.abs(-1000)

// Used once, in a tail call.
let localHelper = (z: int) => {
  let addFive = (w: int): int => %raw(`w + 5`)
  addFive(z)
}

// Called where it is defined.
let calledInPlace = (z: int) => {
  ((w: int): int => %raw(`w + 6`))(z) + 1
}

module type Arg = {
  let v: int
}

module ReadsArgument = (X: Arg) => {
  let v: int = %raw(`X.v`)
}

module Applied = ReadsArgument({
  let v = Math.Int.abs(-7)
})

describe(__MODULE__, () => {
  test("raw code calling a function of another module", () => eq(__LOC__, Lib.callsHelper(), 42))
  test("raw code reading a parameter, in another module", () => {
    eq(__LOC__, Lib.readsParameter(1), 2)
    eq(__LOC__, x, 100)
  })
  test("raw function and object reading a parameter", () => {
    eq(__LOC__, Lib.returnsClosure(1)(2), 3)
    eq(__LOC__, Lib.computedKey("a"), dict{"a": 1})
  })
  test("raw code reading a shadowed undefined", () => {
    eq(__LOC__, Inline_raw_undefined_lib.readsUndefined(), 42)
    eq(__LOC__, Inline_raw_undefined_lib.readsEscapedUndefined(), 42)
    eq(__LOC__, Inline_raw_undefined_lib.undefinedText(), "undefined")
    eq(__LOC__, Inline_raw_undefined_lib.readsNestedUndefined(), [1, 42])
  })
  test("raw code reading a parameter, in the same module", () => {
    eq(__LOC__, readsParameterHere(1), 3)
    eq(__LOC__, y, 1000)
  })
  test("raw code in a local function", () => {
    eq(__LOC__, localHelper(1), 6)
    eq(__LOC__, calledInPlace(1), 8)
  })
  test("raw code reading a functor's argument", () => eq(__LOC__, Applied.v, 7))
  test("a raw literal", () => eq(__LOC__, Lib.literal(), 3))
})
