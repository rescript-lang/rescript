// https://github.com/rescript-lang/rescript/issues/9684
// An external whose type is a named function type is the JavaScript function
// itself when it is used as a value, also when the function returns unit.

open Mocha
open Test_utils

type callback = (array<int>, int) => unit
type done = unit
type callbackToAlias = (array<int>, int) => done

%%raw(`
globalThis.externalAliasPush = (arr, x) => arr.push(x);
globalThis.externalAliasUnit = 1;
`)

@val external push: callback = "externalAliasPush"
@val external pushToAlias: callbackToAlias = "externalAliasPush"
@val external unitValue: unit = "externalAliasUnit"

type thunk = unit => unit
@module("./relative_external_fixture.js") external relative: thunk = "receiverTag"

let exported = push
let apply = (f: callback, arr) => f(arr, 3)
let record = {"push": push}

describe(__MODULE__, () => {
  test("a local alias calls the function", () => {
    let arr = []
    let alias = push
    alias(arr, 1)
    let aliasToAlias = pushToAlias
    aliasToAlias(arr, 2)
    eq(__LOC__, arr, [1, 2])
  })

  test("the function can be passed, stored and partially applied", () => {
    let arr = []
    exported(arr, 1)
    record["push"](arr, 2)
    apply(push, arr)
    let partial = push(arr, ...)
    partial(4)
    eq(__LOC__, arr, [1, 2, 3, 4])
  })

  test("a direct call still returns unit", () => {
    let result = push([], 1)
    eq(__LOC__, result, ())
  })

  test("a value of type unit is still replaced with unit", () => {
    eq(__LOC__, unitValue, ())
  })

  test("a relative external is exported as the function", () => {
    let alias = relative
    eq(__LOC__, typeof(alias), #function)
  })
})
