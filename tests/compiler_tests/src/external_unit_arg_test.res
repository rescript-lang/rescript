@@config({flags: ["-bs-jsx", "4"]})

open Mocha
open Test_utils

// A unit value passed to an external is an argument that JavaScript sees:
// `dst->Array.push(())` must push an element. An external's own `unit`
// parameter is not passed.

%%raw(`
globalThis.unitArgCount = function () {
  return arguments.length
}
globalThis.UnitArgBox = class {
  constructor() {
    this.count = arguments.length
  }
}
`)

@scope("globalThis") @val external count: 'a => int = "unitArgCount"
@scope("globalThis") @val external countUnit: unit => int = "unitArgCount"

type box = {count: int}

@scope("globalThis") @new external makeBox: 'a => box = "UnitArgBox"

@send @variadic external pushMany: (array<unit>, array<unit>) => int = "push"

// Runs `f` with `console.log` replaced, and returns how many arguments each
// call of `console.log` got
let countLogArgs: (unit => unit) => array<int> = %raw(`f => {
  const log = console.log
  const counts = []
  console.log = function () {
    counts.push(arguments.length)
  }
  try {
    f()
  } finally {
    console.log = log
  }
  return counts
}`)

@module("mocha")
external testAsync: (string, unit => promise<unit>) => unit = "test"

@get external elementType: React.element => string = "type"

// The JS inliner puts `()` in place of `x` after the call is built, which
// must still pass it: `dst.push(undefined)`
let pushVia = (dst: array<unit>) => {
  let push = x => dst->Array.push(x)
  push()
}

// A function parameter is a ReScript function, called as `g()`
let callParam = (g: unit => int) => g()

let countArgs: unit => int = %raw(`function () {
  return arguments.length
}`)

// An external whose type does not spell out its parameters is called as a
// ReScript function value, so `countAlias()` passes nothing. The branches
// call the same JS function, but print differently, so both stay.
type countFn = unit => int
@scope("globalThis") @val external countAlias: countFn = "unitArgCount"

let pick = c => c ? count() : countAlias()

// The same, where the JS inliner puts `()` in place of `x` only after the
// two calls were compared: they must not be merged then either
let pickLater = c => {
  let choose = x => c ? count(x) : countAlias(x)
  choose()
}

// `import(...)` and the JSX call print as before
let loadLength = () => import(List.length)

let element = () => <div />

describe(__MODULE__, () => {
  test("Array.push with a unit value pushes an element", () => {
    let dst: array<unit> = []
    dst->Array.push()
    eq(__LOC__, dst->Array.length, 1)
  })

  test("Array.unshift with a unit value adds an element", () => {
    let dst: array<unit> = []
    dst->Array.unshift()
    eq(__LOC__, dst->Array.length, 1)
  })

  test("a unit element of a variadic array is passed", () => {
    let dst: array<unit> = []
    eq(__LOC__, pushMany(dst, [()]), 1)
    eq(__LOC__, dst->Array.length, 1)
  })

  test("Console.log with a unit value logs undefined", () => {
    eq(__LOC__, countLogArgs(() => Console.log()), [1])
  })

  test("a unit value given to an 'a parameter of @val is passed", () => {
    eq(__LOC__, count(), 1)
  })

  test("a unit value given to an 'a parameter of @new is passed", () => {
    eq(__LOC__, makeBox().count, 1)
  })

  test("a unit parameter of the external itself is not passed", () => {
    eq(__LOC__, countUnit(), 0)
  })

  test("a unit value inlined into an external call is passed", () => {
    let dst: array<unit> = []
    pushVia(dst)
    eq(__LOC__, dst->Array.length, 1)
  })

  test("a unit value given to a function parameter is not passed", () => {
    eq(__LOC__, callParam(countArgs), 0)
  })

  test("branches that differ only in passing a unit both stay", () => {
    eq(__LOC__, pick(true), 1)
    eq(__LOC__, pick(false), 0)
    eq(__LOC__, pickLater(true), 1)
    eq(__LOC__, pickLater(false), 0)
  })

  testAsync("import loads the function", async () => {
    let length = await loadLength()
    eq(__LOC__, length(list{1, 2}), 2)
  })

  test("a JSX element calls the JSX runtime", () => {
    eq(__LOC__, elementType(element()), "div")
  })
})
