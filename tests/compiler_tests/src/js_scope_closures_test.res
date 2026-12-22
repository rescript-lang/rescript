// Free variables and unused parameters of closures inside loops and catch
// handlers. `Js_shake` keeps a private toplevel binding only if it is a free
// variable of a function that is kept, and the printer leaves out
// `let self = this` only when the `@this` parameter is unused.
open Mocha
open Test_utils

// Each table is private and read only by closures in one kind of block.
%%private(let forTable = [10, 20, 30])
%%private(let whileTable = [100, 200, 300])
%%private(let catchTable = [1000, 2000])

let forClosures = () => {
  let fs = []
  for i in 0 to 2 {
    fs->Array.push(() => forTable->Array.getUnsafe(i) + i)
  }
  fs->Array.map(f => f())
}

let whileClosures = () => {
  let fs = []
  let i = ref(0)
  while i.contents <= 2 {
    let j = i.contents
    fs->Array.push(() => whileTable->Array.getUnsafe(j) + j)
    i := i.contents + 1
  }
  fs->Array.map(f => f())
}

exception Boom(int)
exception Other

// The closures capture the exception variable or its payload.
let catchClosure = (f: unit => int) => {
  let g = try {
    let v = f()
    () => v
  } catch {
  | Boom(n) => () => catchTable->Array.getUnsafe(n)
  | e =>
    () =>
      switch e {
      | Not_found => -1
      | _ => -2
      }
  }
  g()
}

type counter = {"count": int}

// `self` is used only in a closure inside a loop: `let self = this` stays
let countInLoop =
  @this (self: counter, n: int) => {
    let fs = []
    for i in 1 to n {
      fs->Array.push(() => self["count"] + i)
    }
    fs->Array.map(f => f())
  }

// `self` is used only in a catch handler: `let self = this` stays
let countInCatch =
  @this (self: counter, f: unit => int) =>
    try f() catch {
    | _ => self["count"]
    }

// `self` is unused: no `let self = this`
let ignoreSelf =
  @this (_self: counter, n: int) => {
    let sum = ref(0)
    for i in 1 to n {
      sum := sum.contents + i
    }
    sum.contents
  }

// `f.call(self, arg)`
@send external callWith: (@this (counter, 'a) => 'b, counter, 'a) => 'b = "call"

describe(__MODULE__, () => {
  test("closures in loops read private toplevel bindings", () => {
    eq(__LOC__, forClosures(), [10, 21, 32])
    eq(__LOC__, whileClosures(), [100, 201, 302])
  })
  test("closures in catch handlers read the exception and private bindings", () => {
    eq(__LOC__, catchClosure(() => 5), 5)
    eq(__LOC__, catchClosure(() => throw(Boom(1))), 2000)
    eq(__LOC__, catchClosure(() => throw(Not_found)), -1)
    eq(__LOC__, catchClosure(() => throw(Other)), -2)
  })
  test("this used only in loops and catch handlers", () => {
    let c = {"count": 7}
    eq(__LOC__, countInLoop->callWith(c, 3), [8, 9, 10])
    eq(__LOC__, countInCatch->callWith(c, () => throw(Other)), 7)
    eq(__LOC__, countInCatch->callWith(c, () => 1), 1)
    eq(__LOC__, ignoreSelf->callWith(c, 4), 10)
  })
})
