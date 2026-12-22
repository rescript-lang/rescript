open Mocha
open Test_utils

// The effects of a sequence argument of an external call must run before
// JavaScript reads the external function, class, method or `@scope` path.
// Otherwise `ext({install(); 2})` calls the `ext` that `install` replaces.

%%raw(`
globalThis.argEffectsExt = x => x + 1
globalThis.argEffectsLength = a => a.length + 1
globalThis.argEffectsKeys = o => Object.keys(o).length + 1
globalThis.argEffectsExt2 = (x, y) => x + y + 1
globalThis.argEffectsStr = s => s + "-old"
globalThis.ArgEffectsBox = class {
  constructor(x) {
    this.v = x + 1
  }
}
`)

@scope("globalThis") @val external ext: int => int = "argEffectsExt"
@scope("globalThis") @val external ext2: (int, int) => int = "argEffectsExt2"

@scope("globalThis") @val
external extOpt: (~x: int=?, unit) => int = "argEffectsExt"

type box = {v: int}

@scope("globalThis") @new external makeBox: int => box = "ArgEffectsBox"

// Each install replaces the function or class with one that adds 100 instead
// of 1.
let install: unit => unit = %raw(`() => {
  globalThis.argEffectsExt = x => x + 100
  globalThis.argEffectsLength = a => a.length + 100
  globalThis.argEffectsKeys = o => Object.keys(o).length + 100
  globalThis.argEffectsExt2 = (x, y) => x + y + 100
  globalThis.argEffectsStr = s => s + "-new"
  globalThis.ArgEffectsBox = class {
    constructor(x) {
      this.v = x + 100
    }
  }
}`)

let reset: unit => unit = %raw(`() => {
  globalThis.argEffectsExt = x => x + 1
  globalThis.argEffectsLength = a => a.length + 1
  globalThis.argEffectsKeys = o => Object.keys(o).length + 1
  globalThis.argEffectsExt2 = (x, y) => x + y + 1
  globalThis.argEffectsStr = s => s + "-old"
  globalThis.ArgEffectsBox = class {
    constructor(x) {
      this.v = x + 1
    }
  }
}`)

type obj

let o: obj = %raw(`{
  run: (x, y) => x + y + 1,
  sub: { val: 0, k: 10 },
}`)

@send external run: (obj, int, int) => int = "run"
@scope("sub") @set external setSubVal: (obj, int) => unit = "val"
@scope("sub") @get_index external getSubKey: (obj, string) => int = ""
@scope("sub") @set_index external setSubKey: (obj, string, int) => unit = ""

let resetObj: unit => unit = %raw(`() => {
  o.run = (x, y) => x + y + 1
  o.sub = { val: 0, k: 10 }
}`)

let replaceRun: unit => unit = %raw(`() => {
  o.run = (x, y) => x + y + 100
}`)

// Replaces the object that the `@scope("sub")` externals read
let swapSub: unit => unit = %raw(`() => {
  o.sub = { val: 0, k: 20 }
}`)

let getSubVal: obj => int = %raw(`obj => obj.sub.val`)
let getSubK: obj => int = %raw(`obj => obj.sub.k`)

let log = []

let first = () => {
  log->Array.push("first")
  1
}

let second = () => {
  log->Array.push("second")
  install()
}

// An `if` that fits an expression is a conditional, bound to a temporary
// before the call
let installOrZero = (c: bool) =>
  ext(
    if c {
      install()
      2
    } else {
      0
    },
  )

@scope("globalThis") @val external extBool: bool => int = "argEffectsExt"

// A `&&` with effects in its right operand is bound to a temporary too
let installAnd = (c: bool) =>
  extBool(
    c && {
      install()
      true
    },
  )

let counter = ref(0)

let bump = () => {
  counter := counter.contents + 1
  counter.contents
}

// An effect in the test only runs first anyway, so the test stays in the
// call: `ext(bump() === 1 ? 2 : 0)`
let bumpOrZero = () => ext(bump() == 1 ? 2 : 0)

// The first argument reads `counter` before the second one changes it
let readThenBump = () =>
  ext2(
    counter.contents,
    {
      counter := 10
      install()
      2
    },
  )

// The pure argument `x` stays in the call: `install(); return ext2(x, 2)`
let pureFirst = x =>
  ext2(
    x,
    {
      install()
      2
    },
  )

@scope("globalThis") @val external extStr: string => string = "argEffectsStr"

// The block is the left operand of `++`, so it runs first in the argument:
// `install(); return extStr(s + "!")`
let installAppend = s =>
  extStr(
    {
      install()
      s
    } ++ "!",
  )

// The same for a negation, which is `0 - x` in the JS tree:
// `install(); return ext(-x | 0)`
let installNeg = x =>
  ext(
    -{
      install()
      x
    },
  )

// The same for the operand of `!`: `install(); return extBool(!b)`
let installNot = b =>
  extBool(
    !{
      install()
      b
    },
  )

type point = {x: int}

let point = {x: 2}

// The block is the object of a field access: `install(); return ext(point.x)`
let installField = () =>
  ext(
    {
      install()
      point
    }.x,
  )

let numbers = [2]

// The same for an index: `install(); return ext(numbers[0])`
let installIndex = () =>
  ext(
    {
      install()
      numbers
    }->Array.getUnsafe(0),
  )

// The callee of a call in the argument is evaluated first:
// `install(); return ext(f(1))`
let installCallee = (f: int => int) =>
  ext(
    {
      install()
      f
    }(1),
  )

type methods = {m: int => int}

// Adds 1 when called detached, and 50 when called on an object
let checksThis: int => int = %raw(`function (x) {
  return this === undefined ? x + 1 : x + 50
}`)

// A callee that is a block ending in a field access is bound to a
// temporary, so that the call keeps `this` undefined:
// `let tmp = (install(), o.m); return ext(tmp(1))`
let installMethod = (o: methods) =>
  ext(
    {
      install()
      o.m
    }(1),
  )

let rawMethodObj: unit = %raw(`
  globalThis.argEffectsObj = {
    marker: true,
    m(x) {
      return this && this.marker ? x + 50 : x
    },
  }
`)

// The same for raw code that reads a method: it is bound too, so `m` still
// runs with `this` undefined:
// `let tmp = (install(), globalThis.argEffectsObj.m); return ext(tmp(1))`
let installRawMethod = () =>
  ext(
    {
      install()
      (%raw("globalThis.argEffectsObj.m"): int => int)
    }(1),
  )

// The same for a field of another module, which the JS tree has as a
// qualified variable: `let tmp = (install(), Lib.m); return extStr(tmp())`
let installModuleMethod = () =>
  extStr(
    {
      install()
      External_arg_effects_order_lib.m
    }(),
  )

@send external pushLength: (array<int>, int) => int = "push"

// A block in the receiver of a method call is lifted, and the method is
// still called on the receiver: `install(); return ext(dst.push(1))`
let installReceiver = (dst: array<int>) =>
  ext(
    {
      install()
      dst
    }->pushLength(1),
  )

@scope("globalThis") @val
external extLength: array<option<int>> => int = "argEffectsLength"

// Constants before a block cannot be changed by its effects, so the block
// is lifted past them: `install(); return extLength([undefined, 2])` and
// `install(); return extStr("a" + "b")`
let installAfterConstant = () =>
  extLength([
    None,
    {
      install()
      Some(2)
    },
  ])

// `Some(1)` is a constant too: `install(); return extLength([1, 2])`
let installAfterConstantSome = () =>
  extLength([
    Some(1),
    {
      install()
      Some(2)
    },
  ])

@scope("globalThis") @val
external extKeys: dict<int> => int = "argEffectsKeys"

// The same for an object literal: `install(); return extKeys({a: 1, b: 2})`
let installAfterConstantEntry = () =>
  extKeys(
    dict{
      "a": 1,
      "b": {
        install()
        2
      },
    },
  )

// `Dict.has(d, "k")` is `"k" in d`, whose constant key comes first:
// `install(); return extBool("k" in d)`
let installHas = (d: dict<int>) =>
  extBool(
    Dict.has(
      {
        install()
        d
      },
      "k",
    ),
  )

let installAfterConstantString = () =>
  extStr(
    "a" ++ {
      install()
      "b"
    },
  )

@val external missingGlobal: int = "argEffectsMissingGlobal"

// `typeof x` gives "undefined" for a global that does not exist, while
// `typeof (install(), x)` throws, as reading it does. So the operand is
// bound: `let tmp = (install(), argEffectsMissingGlobal); return
// extStr(typeof tmp)`
let installTypeofMissing = () =>
  extStr(
    Type.typeof({
      install()
      missingGlobal
    }) :> string,
  )

// The same for raw code, which can print as a name too
let installTypeofMissingRaw = () =>
  extStr(
    Type.typeof({
      install()
      (%raw(`argEffectsMissingGlobal`): int)
    }) :> string,
  )

// The same through `Some`, which prints as its payload here
let installTypeofMissingSome = () =>
  extStr(
    Type.typeof(
      Some({
        install()
        missingGlobal
      }),
    ) :> string,
  )

// The first element of an array literal is evaluated first:
// `install(); return ext([2, x][0])`
let installElement = x =>
  ext(
    [
      {
        install()
        2
      },
      x,
    ]->Array.getUnsafe(0),
  )

// What is left of the argument is unit, which the external gets as
// `undefined`: `src.pop(); dst.push(undefined)`, so `dst` gets an element
let popIntoPush = (src: array<int>, dst: array<unit>) => dst->Array.push(ignore(Array.pop(src)))

describe(__MODULE__, () => {
  test("@val and @new run a sequence argument before reading the callee", () => {
    reset()
    eq(
      __LOC__,
      ext({
        install()
        2
      }),
      102,
    )

    reset()
    eq(
      __LOC__,
      extOpt(
        ~x={
          install()
          2
        },
        (),
      ),
      102,
    )

    reset()
    eq(
      __LOC__,
      ext(
        {
          install()
          2
        } + 1,
      ),
      103,
    )

    reset()
    eq(
      __LOC__,
      makeBox({
        install()
        2
      }).v,
      102,
    )
  })

  test("@val runs a conditional argument before reading the callee", () => {
    reset()
    eq(__LOC__, installOrZero(true), 102)

    reset()
    eq(__LOC__, installOrZero(false), 1)
  })

  test("@val runs a && argument before reading the callee", () => {
    reset()
    eq(__LOC__, installAnd(true), 101)

    reset()
    eq(__LOC__, installAnd(false), 1)
  })

  test("an argument to the left of an effect is read before it", () => {
    reset()
    counter := 0
    eq(__LOC__, readThenBump(), 102)
    eq(__LOC__, counter.contents, 10)
  })

  test("an effect in the test of a conditional argument runs in the call", () => {
    reset()
    counter := 0
    eq(__LOC__, bumpOrZero(), 3)
  })

  test("@send runs a sequence argument before reading the method", () => {
    resetObj()
    eq(
      __LOC__,
      o->run(
        1,
        {
          replaceRun()
          2
        },
      ),
      103,
    )
  })

  test("@scope externals run a sequence argument before reading the scope", () => {
    resetObj()
    eq(
      __LOC__,
      getSubKey(
        o,
        {
          swapSub()
          "k"
        },
      ),
      20,
    )

    resetObj()
    eq(
      __LOC__,
      (
        setSubKey(
          o,
          "k",
          {
            swapSub()
            99
          },
        ),
        getSubK(o),
      ),
      ((), 99),
    )

    resetObj()
    eq(
      __LOC__,
      (
        setSubVal(
          o,
          {
            swapSub()
            7
          },
        ),
        getSubVal(o),
      ),
      ((), 7),
    )
  })

  test("effects in two arguments keep their order", () => {
    reset()
    eq(
      __LOC__,
      ext2(
        first(),
        {
          second()
          2
        },
      ),
      103,
    )
    eq(__LOC__, log, ["first", "second"])
  })

  test("a pure argument before a sequence argument stays in place", () => {
    reset()
    eq(__LOC__, pureFirst(1), 103)
  })

  test("@val runs a block before reading the callee when ++, ! or - starts with it", () => {
    reset()
    eq(__LOC__, installAppend("a"), "a!-new")

    reset()
    eq(__LOC__, installNot(false), 101)

    reset()
    eq(__LOC__, installNeg(2), 98)
  })

  test("@val runs a block first when a field or index access starts with it", () => {
    reset()
    eq(__LOC__, installField(), 102)

    reset()
    eq(__LOC__, installIndex(), 102)
  })

  test("@val runs a block first when a call or array literal starts with it", () => {
    reset()
    eq(__LOC__, installCallee(x => x + 1), 102)

    reset()
    eq(__LOC__, installMethod({m: checksThis}), 102)

    reset()
    eq(__LOC__, installModuleMethod(), "[object Undefined]-new")

    reset()
    eq(__LOC__, installRawMethod(), 101)

    reset()
    eq(__LOC__, installReceiver([]), 101)

    reset()
    eq(__LOC__, installElement(3), 102)
  })

  test("@val runs a block first when only constants come before it", () => {
    reset()
    eq(__LOC__, installAfterConstant(), 102)

    reset()
    eq(__LOC__, installAfterConstantSome(), 102)

    reset()
    eq(__LOC__, installAfterConstantEntry(), 102)

    reset()
    eq(__LOC__, installAfterConstantString(), "ab-new")

    reset()
    eq(__LOC__, installHas(dict{"k": 1}), 101)
  })

  test("typeof of a block ending in a missing global still throws", () => {
    reset()
    let throws = f =>
      switch f() {
      | _ => false
      | exception _ => true
      }
    eq(__LOC__, throws(installTypeofMissing), true)

    reset()
    eq(__LOC__, throws(installTypeofMissingSome), true)

    reset()
    eq(__LOC__, throws(installTypeofMissingRaw), true)
  })

  test("a unit value left of a sequence argument is still passed", () => {
    let src = [1]
    let dst: array<unit> = []
    popIntoPush(src, dst)
    eq(__LOC__, (src->Array.length, dst->Array.length), (0, 1))
  })
})
