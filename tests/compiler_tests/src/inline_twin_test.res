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

exception Negative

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

  // 4. Chains of option helpers, whose tests fold into the branches of the
  // first helper. Each callback logs, so that the tests see which ran, and
  // in which order.

  @inline(never)
  let chains = (x: option<int>, g: int => option<int>, p: int => bool) => {
    let log = []
    let tap = (tag, v) => {
      log->Array.push(tag)
      v
    }
    let a = x->Lib.mapI(v => tap("a", v * 2))->Lib.getOrI(tap("a default", -1))
    let b =
      x
      ->Lib.flatMapI(v => tap("b", g(v)))
      ->Lib.mapI(v => tap("b map", v + 1))
      ->Lib.getOrI(0)
    let c = x->Lib.filterI(v => tap("c", p(v)))->Lib.mapI(v => tap("c map", v))->Lib.isSomeI
    let d =
      x
      ->Lib.mapI(v => tap("d", v - 1))
      ->Lib.flatMapI(g)
      ->Lib.mapOrI(-2, v => tap("d mapOr", v * 3))
    let e = x->Lib.mapI(v => tap("e", v))->Lib.orElseI(tap("e other", Some(7)))->Lib.getOrI(0)
    (a, b, c, d, e, log)
  }

  // Nested options: a Some(None) stays a Some.
  @inline(never)
  let nestedChains = (x: option<option<int>>, g: option<int> => option<option<int>>) => {
    let a = x->Lib.mapI(o => o)->Lib.getOrI(Some(-1))
    let b = x->Lib.flatMapI(g)->Lib.isSomeI
    let c = x->Lib.flatMapI(g)->Lib.mapI(o => o->Lib.isSomeI)->Lib.getOrI(false)
    let d = x->Lib.mapI(o => Some(o))->Lib.flatMapI(o => o)->Lib.orElseI(Some(Some(0)))
    (a, b, c, d)
  }

  // Payloads of any type, options too. [orElse] returns the option itself.
  @inline(never)
  let genChains = (x: option<'a>, f: 'a => 'b, other: option<'b>) => (
    x->Lib.mapI(f)->Lib.orElseI(other),
    x->Lib.mapI(f)->Lib.isSomeI,
  )

  // A None branch reached from two places, too large to copy.
  @inline(never)
  let largeNone = (x: option<int>, g: int => option<int>) =>
    switch x->Lib.flatMapI(g) {
    | Some(v) => v
    | None =>
      let a = [1, 2, 3]
      a->Array.push(4)
      a->Array.reduce(0, (s, v) => s + v)
    }

  // A callback that throws.
  @inline(never)
  let throws = (x: option<int>) =>
    try x->Lib.mapI(v => v > 0 ? v : throw(Negative))->Lib.getOrI(0) catch {
    | Negative => -1
    }

  // The option itself, a Some in one branch, may be None in another.
  @inline(never)
  let someElsewhere = (o: option<int>, flag) => {
    let a = o->Lib.mapI(x => x)->Lib.getOrI(0)
    let b = (flag ? o : None)->Lib.isSomeI
    (a, b)
  }

  // [Dict.has(d, k)] evaluates [k] before [d]: the payload may not move
  // into [d]'s place, after the read of [r].
  @inline(never)
  let dictHas = (x: option<int>, mk: unit => dict<int>, r: ref<string>) =>
    x
    ->Lib.mapI(_ => {
      r := "zz"
      mk()
    })
    ->Lib.mapOrI(false, dd => Dict.has(dd, r.contents))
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

  // 4. Chains of option helpers, whose tests fold into the branches of the
  // first helper. Each callback logs, so that the tests see which ran, and
  // in which order.

  @inline(never)
  let chains = (x: option<int>, g: int => option<int>, p: int => bool) => {
    let log = []
    let tap = (tag, v) => {
      log->Array.push(tag)
      v
    }
    let a = x->Lib.mapN(v => tap("a", v * 2))->Lib.getOrN(tap("a default", -1))
    let b =
      x
      ->Lib.flatMapN(v => tap("b", g(v)))
      ->Lib.mapN(v => tap("b map", v + 1))
      ->Lib.getOrN(0)
    let c = x->Lib.filterN(v => tap("c", p(v)))->Lib.mapN(v => tap("c map", v))->Lib.isSomeN
    let d =
      x
      ->Lib.mapN(v => tap("d", v - 1))
      ->Lib.flatMapN(g)
      ->Lib.mapOrN(-2, v => tap("d mapOr", v * 3))
    let e = x->Lib.mapN(v => tap("e", v))->Lib.orElseN(tap("e other", Some(7)))->Lib.getOrN(0)
    (a, b, c, d, e, log)
  }

  // Nested options: a Some(None) stays a Some.
  @inline(never)
  let nestedChains = (x: option<option<int>>, g: option<int> => option<option<int>>) => {
    let a = x->Lib.mapN(o => o)->Lib.getOrN(Some(-1))
    let b = x->Lib.flatMapN(g)->Lib.isSomeN
    let c = x->Lib.flatMapN(g)->Lib.mapN(o => o->Lib.isSomeN)->Lib.getOrN(false)
    let d = x->Lib.mapN(o => Some(o))->Lib.flatMapN(o => o)->Lib.orElseN(Some(Some(0)))
    (a, b, c, d)
  }

  // Payloads of any type, options too. [orElse] returns the option itself.
  @inline(never)
  let genChains = (x: option<'a>, f: 'a => 'b, other: option<'b>) => (
    x->Lib.mapN(f)->Lib.orElseN(other),
    x->Lib.mapN(f)->Lib.isSomeN,
  )

  // A None branch reached from two places, too large to copy.
  @inline(never)
  let largeNone = (x: option<int>, g: int => option<int>) =>
    switch x->Lib.flatMapN(g) {
    | Some(v) => v
    | None =>
      let a = [1, 2, 3]
      a->Array.push(4)
      a->Array.reduce(0, (s, v) => s + v)
    }

  // A callback that throws.
  @inline(never)
  let throws = (x: option<int>) =>
    try x->Lib.mapN(v => v > 0 ? v : throw(Negative))->Lib.getOrN(0) catch {
    | Negative => -1
    }

  // The option itself, a Some in one branch, may be None in another.
  @inline(never)
  let someElsewhere = (o: option<int>, flag) => {
    let a = o->Lib.mapN(x => x)->Lib.getOrN(0)
    let b = (flag ? o : None)->Lib.isSomeN
    (a, b)
  }

  // [Dict.has(d, k)] evaluates [k] before [d]: the payload may not move
  // into [d]'s place, after the read of [r].
  @inline(never)
  let dictHas = (x: option<int>, mk: unit => dict<int>, r: ref<string>) =>
    x
    ->Lib.mapN(_ => {
      r := "zz"
      mk()
    })
    ->Lib.mapOrN(false, dd => Dict.has(dd, r.contents))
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

  twin("chains None", (module(C)) => C.chains(None, v => Some(v), _ => true))
  twin("chains Some", (module(C)) => C.chains(Some(2), v => Some(v + 10), v => v > 1))
  twin("chains Some, g None, p false", (module(C)) => C.chains(Some(2), _ => None, _ => false))
  twin("nestedChains None", (module(C)) => C.nestedChains(None, o => Some(o)))
  twin("nestedChains Some(None)", (module(C)) => C.nestedChains(Some(None), o => Some(o)))
  twin("nestedChains Some(Some)", (module(C)) => C.nestedChains(Some(Some(1)), o => Some(o)))
  twin("nestedChains g None", (module(C)) => C.nestedChains(Some(Some(1)), _ => None))
  twin("genChains None", (module(C)) => C.genChains(None, v => Some(v), Some(Some(5))))
  twin("genChains Some(None)", (module(C)) =>
    C.genChains(Some(0), v => v > 0 ? Some(v) : None, Some(Some(5)))
  )
  twin("genChains Some(Some)", (module(C)) =>
    C.genChains(Some(1), v => v > 0 ? Some(v) : None, None)
  )
  twin("genChains unit", (module(C)) => C.genChains(Some(1), _ => (), None))
  twin("largeNone None", (module(C)) => C.largeNone(None, v => Some(v)))
  twin("largeNone g None", (module(C)) => C.largeNone(Some(1), _ => None))
  twin("largeNone Some", (module(C)) => C.largeNone(Some(1), v => Some(v)))
  twin("throws None", (module(C)) => C.throws(None))
  twin("throws Some", (module(C)) => C.throws(Some(1)))
  twin("throws Some negative", (module(C)) => C.throws(Some(-1)))
  twin("someElsewhere None", (module(C)) => C.someElsewhere(None, true))
  twin("someElsewhere Some", (module(C)) => C.someElsewhere(Some(3), true))
  twin("dictHas", (module(C)) => C.dictHas(Some(1), () => dict{"k": 1}, ref("k")))
})
