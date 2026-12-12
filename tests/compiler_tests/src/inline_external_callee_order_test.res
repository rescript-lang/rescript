open Mocha
open Test_utils

// An inlined wrapper around an external call must not let JavaScript read the
// external function, constructor, method, or `@scope` path before an effectful
// argument runs (#9334).

%%raw(`globalThis.inlineExtHook = x => x + 1`)

@scope("globalThis") @val external hook: int => int = "inlineExtHook"

let resetHook: unit => unit = %raw(`() => {
  globalThis.inlineExtHook = x => x + 1
}`)

let installHook: unit => int = %raw(`() => {
  globalThis.inlineExtHook = x => x + 100
  return 1
}`)

let callHook = x => hook(x)

type box = {v: int}

%%raw(`globalThis.InlineExtBox = class {
  constructor(x) {
    this.v = x + 1
  }
}`)

@scope("globalThis") @new external makeBox: int => box = "InlineExtBox"

let resetBox: unit => unit = %raw(`() => {
  globalThis.InlineExtBox = class {
    constructor(x) {
      this.v = x + 1
    }
  }
}`)

let installBox: unit => int = %raw(`() => {
  globalThis.InlineExtBox = class {
    constructor(x) {
      this.v = x + 100
    }
  }
  return 1
}`)

let callNew = x => makeBox(x)

type obj

let o: obj = %raw(`{
  run: x => x + 1,
  run0: () => 42,
  sub: { val: 0, k: 10 },
}`)

@send external run: (obj, int) => int = "run"
@send external run0: obj => int = "run0"
@scope("sub") @set external setSubVal: (obj, int) => unit = "val"
@scope("sub") @get_index external getSubKey: (obj, string) => int = ""
@scope("sub") @set_index external setSubKey: (obj, string, int) => unit = ""

let resetObj: unit => unit = %raw(`() => {
  o.run = x => x + 1
  o.sub = { val: 0, k: 10 }
}`)

let replaceRun: unit => int = %raw(`() => {
  o.run = x => x + 100
  return 1
}`)

let swapSubForVal: unit => int = %raw(`() => {
  o.sub = { val: 0, k: 20 }
  return 7
}`)

let swapSubForKey: unit => string = %raw(`() => {
  o.sub = { val: 0, k: 20 }
  return "k"
}`)

let getSubVal: obj => int = %raw(`obj => obj.sub.val`)
let getSubK: obj => int = %raw(`obj => obj.sub.k`)

let callRun = (target, x) => target->run(x)
let callRunFree = x => o->run(x)
let callRunSwapped = (x, target) => target->run(x)
let callRun0 = target => target->run0
let callSetSubVal = (target, v) => target->setSubVal(v)
let callGetSubKey = (target, k) => target->getSubKey(k)

@inline
let callSetSubKey = (target, k, v) => target->setSubKey(k, v)

let makeObj = () => {
  resetObj()
  o
}

// Pure arguments after the callee/method read still inline without bindings.
let pureVal = x => callHook(x)
let pureSendArg = x => callRun(makeObj(), x)
let pureSendZeroArg = () => callRun0(makeObj())

describe(__MODULE__, () => {
  test("inlined @val wrapper evaluates argument before reading callee", () => {
    resetHook()
    eq(__LOC__, callHook(installHook()), 101)
  })

  test("inlined @new wrapper evaluates argument before reading class", () => {
    resetBox()
    eq(__LOC__, callNew(installBox()).v, 101)
  })

  test("inlined @send wrappers evaluate argument before reading method", () => {
    resetObj()
    eq(__LOC__, callRun(o, replaceRun()), 101)

    resetObj()
    eq(__LOC__, callRunFree(replaceRun()), 101)

    resetObj()
    eq(__LOC__, callRunSwapped(replaceRun(), o), 101)
  })

  test(
    "inlined @scope @set/@get_index/@set_index wrappers evaluate arguments before reading scope",
    () => {
      resetObj()
      callSetSubVal(o, swapSubForVal())
      eq(__LOC__, getSubVal(o), 7)

      resetObj()
      eq(__LOC__, callGetSubKey(o, swapSubForKey()), 20)

      resetObj()
      callSetSubKey(o, swapSubForKey(), 99)
      eq(__LOC__, getSubK(o), 99)
    },
  )

  test("pure arguments still inline cleanly", () => {
    resetHook()
    eq(__LOC__, pureVal(5), 6)
    eq(__LOC__, pureSendArg(5), 6)
    eq(__LOC__, pureSendZeroArg(), 42)
  })
})
