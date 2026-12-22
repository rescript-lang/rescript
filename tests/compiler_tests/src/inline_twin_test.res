// Differential test for cross-module inlining. Inline_twin_lib defines each
// helper twice with the same body: `xI` is @inline and `xN` @inline(never).
// Modules I and N below are the same code, except that I calls the `xI`
// helpers, which the alias pass inlines, and N calls the `xN` ones. Each test
// expects both to return the same, so a difference is a miscompile of the
// inlined copy. Edit a case in I, then copy it to N with the suffixes changed.
// Cases are @inline(never), so that the tests run them as compiled, and take
// their inputs as parameters, so that the optimizer can't fold them away.
open Mocha
open Test_utils

module Lib = Inline_twin_lib

@unboxed type u = | @as(undefined) U | I(int)

module I = {
  // 1. A ref of the case, read in an argument before a callback that the
  // helper calls first assigns it.

  @inline(never)
  let genSomeAfter = (p, q: 'a, q2: 'a) => {
    let r = ref(q)
    (Lib.afterGI(p, Some(r.contents), () => r := q2), r.contents)
  }

  // 2. Options, at payload types that can be undefined and types that can't.

  @inline(never)
  let someNested = (x: option<int>) => (Lib.someI(x), Option.isSome(Lib.someI(x)))

  @inline(never)
  let someNullable = (x: Nullable.t<int>) => (Lib.someI(x), Option.isSome(Lib.someI(x)))

  @inline(never)
  let someUnboxed = (x: u) => (Lib.someI(x), Option.isSome(Lib.someI(x)))

  @inline(never)
  let someGen = (x: 'a) => (Lib.someI(x), Option.isSome(Lib.someI(x)))

  @inline(never)
  let mapToOpt = (x: 'a, f: 'a => option<'a>) => Lib.mapI(Some(x), f)

  @inline(never)
  let someSome = (x: 'a) => Lib.someI(Lib.someI(x))->Lib.mapI(v => v)->Lib.getOrI(None)

  @inline(never)
  let flatMapNested = (x: option<option<int>>, f) => Some(x)->Lib.flatMapI(f)->Lib.getOrI(Some(-1))

  // 3. Arguments with side effects, evaluated once and left to right.

  @inline(never)
  let effects = (x: int, f, g) => {
    let log = []
    let eff = (tag, v) => {
      log->Array.push(tag)
      v
    }
    let a = Lib.bothI(eff("a", x), eff("b", x + 1), f)
    let b = Lib.subI(eff("c", x), eff("d", 2 * x))
    let c = Lib.subI(x, eff("e", 3))
    let d = Lib.sndI(eff("f", x), g)
    let o = Lib.mapI(Some(eff("g", x)), f)
    (a, b, c, d, o, log)
  }
}

// The same as I, calling the @inline(never) twins.
module N = {
  // 1. A ref of the case, read in an argument before a callback that the
  // helper calls first assigns it.

  @inline(never)
  let genSomeAfter = (p, q: 'a, q2: 'a) => {
    let r = ref(q)
    (Lib.afterGN(p, Some(r.contents), () => r := q2), r.contents)
  }

  // 2. Options, at payload types that can be undefined and types that can't.

  @inline(never)
  let someNested = (x: option<int>) => (Lib.someN(x), Option.isSome(Lib.someN(x)))

  @inline(never)
  let someNullable = (x: Nullable.t<int>) => (Lib.someN(x), Option.isSome(Lib.someN(x)))

  @inline(never)
  let someUnboxed = (x: u) => (Lib.someN(x), Option.isSome(Lib.someN(x)))

  @inline(never)
  let someGen = (x: 'a) => (Lib.someN(x), Option.isSome(Lib.someN(x)))

  @inline(never)
  let mapToOpt = (x: 'a, f: 'a => option<'a>) => Lib.mapN(Some(x), f)

  @inline(never)
  let someSome = (x: 'a) => Lib.someN(Lib.someN(x))->Lib.mapN(v => v)->Lib.getOrN(None)

  @inline(never)
  let flatMapNested = (x: option<option<int>>, f) => Some(x)->Lib.flatMapN(f)->Lib.getOrN(Some(-1))

  // 3. Arguments with side effects, evaluated once and left to right.

  @inline(never)
  let effects = (x: int, f, g) => {
    let log = []
    let eff = (tag, v) => {
      log->Array.push(tag)
      v
    }
    let a = Lib.bothN(eff("a", x), eff("b", x + 1), f)
    let b = Lib.subN(eff("c", x), eff("d", 2 * x))
    let c = Lib.subN(x, eff("e", 3))
    let d = Lib.sndN(eff("f", x), g)
    let o = Lib.mapN(Some(eff("g", x)), f)
    (a, b, c, d, o, log)
  }
}

module type Cases = module type of I

// Runs a case of I and the same case of N.
let twin = (name, run: module(Cases) => 'a) =>
  test(name, () => eq(name, run(module(I)), run(module(N))))

describe(__MODULE__, () => {
  twin("genSomeAfter string", (module(C)) => C.genSomeAfter(1, "a", "b"))
  twin("genSomeAfter option", (module(C)) => C.genSomeAfter(1, None, Some(2)))

  twin("someNested None", (module(C)) => C.someNested(None))
  twin("someNested Some", (module(C)) => C.someNested(Some(2)))
  twin("someNullable null", (module(C)) => C.someNullable(Nullable.null))
  twin("someNullable undefined", (module(C)) => C.someNullable(Nullable.undefined))
  twin("someNullable value", (module(C)) => C.someNullable(Nullable.make(1)))
  twin("someUnboxed U", (module(C)) => C.someUnboxed(U))
  twin("someUnboxed I", (module(C)) => C.someUnboxed(I(2)))
  twin("someGen int", (module(C)) => C.someGen(1))
  twin("someGen None", (module(C)) => C.someGen(None))
  twin("someGen unit", (module(C)) => C.someGen())
  twin("someGen Some(None)", (module(C)) => C.someGen(Some(None)))
  twin("mapToOpt int", (module(C)) => C.mapToOpt(1, v => Some(v)))
  twin("mapToOpt None", (module(C)) => C.mapToOpt(None, v => Some(v)))
  twin("mapToOpt unit", (module(C)) => C.mapToOpt((), v => Some(v)))
  twin("someSome None", (module(C)) => C.someSome(None))
  twin("someSome int", (module(C)) => C.someSome(3))
  twin("flatMapNested None", (module(C)) => C.flatMapNested(None, v => v))
  twin("flatMapNested Some(None)", (module(C)) => C.flatMapNested(Some(None), v => v))
  twin("flatMapNested Some", (module(C)) => C.flatMapNested(Some(Some(2)), v => v))

  twin("effects", (module(C)) => C.effects(1, v => v * 2, "g"))
})
