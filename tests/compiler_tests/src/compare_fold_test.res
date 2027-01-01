open Mocha
open Test_utils

/***
`compare(a, b) <op> 0` is folded to `a <op> b` only where JS operators agree
with `compare` (int, bool, string, bigint, constant variants); structural comparison of records,
tuples, arrays, options and NaN floats keeps calling the runtime.
*/

@inline(never) let id = x => x

type point = {x: int}

type letter = A | B | C
type rank = | @as(1) Low | @as(2) High
type level = | @as(null) Off | @as(0) Dim | @as(2) Bright
type presence = | @as(undefined) Missing | @as(1) Present
type mixed = | @as("a") Text | @as(1) Number
type mixedPoly = [#a | #1]
@unboxed type wrapped = Wrapped(mixed)
type numeric = | @as(null) Nothing | @as(-1) Negative | @as(true) Yes | @as(5n) Big

module Hidden: {
  @immediate type t
  let missing: t
  let present: t
} = {
  type t = presence
  let missing = Missing
  let present = Present
}

@unboxed type wrappedHidden = WrappedHidden(Hidden.t)

describe(__MODULE__, () => {
  test("records", () => {
    let a = id({x: 1})
    let b = id({x: 1})
    let c = id({x: 2})
    eq(__LOC__, compare(a, b) == 0, true)
    eq(__LOC__, compare(a, c) < 0, true)
    eq(__LOC__, compare(c, a) > 0, true)
  })

  test("tuples, arrays and options", () => {
    eq(__LOC__, compare(id((1, 2)), id((1, 2))) == 0, true)
    eq(__LOC__, compare(id([10]), id([9])) < 0, false)
    eq(__LOC__, compare(id(None), id(Some(1))) < 0, true)
  })

  test("NaN", () => {
    let nan = id(Float.Constants.nan)
    eq(__LOC__, compare(nan, id(1.0)) < 0, true)
    eq(__LOC__, compare(nan, nan) == 0, true)
  })

  test("primitives that fold", () => {
    eq(__LOC__, compare(id(1), id(2)) < 0, true)
    eq(__LOC__, compare(id("b"), id("a")) > 0, true)
    eq(__LOC__, compare(id(true), id(true)) == 0, true)
    eq(__LOC__, compare(id(2n), id(1n)) >= 0, true)
    eq(__LOC__, compare(id(1), id(1)) != 0, false)
    eq(__LOC__, compare(id(1), id(2)) <= 0, true)
  })

  test("constant variants, which fold", () => {
    eq(__LOC__, compare(id(A), id(C)) < 0, true)
    eq(__LOC__, compare(id(B), id(B)) == 0, true)
    eq(__LOC__, compare(id(High), id(Low)) > 0, true)
    eq(__LOC__, compare(id(Low), id(High)) >= 0, false)
  })

  /* `undefined < 1` and `undefined > 1` are both false in JavaScript, and so
   are `"a" < 1` and `"a" > 1`, and `null < 0` and `null > 0`. */
  test("constant variants that JS operators don't order, which don't fold", () => {
    eq(__LOC__, compare(id(Missing), id(Present)) < 0, true)
    eq(__LOC__, compare(id(Present), id(Missing)) > 0, true)
    eq(__LOC__, 0 > compare(id(Missing), id(Present)), true)
    eq(__LOC__, 0 < compare(id(Present), id(Missing)), true)
    eq(__LOC__, id(Missing) < id(Present), true)
    eq(__LOC__, id(Present) >= id(Missing), true)
    eq(__LOC__, max(id(Missing), id(Present)), Present)
    eq(__LOC__, min(id(Present), id(Missing)), Missing)
    eq(__LOC__, id(Missing) == id(Missing), true)
    eq(__LOC__, compare(id(Off), id(Dim)) < 0, true)
    eq(__LOC__, compare(id(Bright), id(Off)) > 0, true)
    eq(__LOC__, compare(id(Off), id(Off)) == 0, true)
    eq(__LOC__, compare(id(Text), id(Number)) > 0, true)
    eq(__LOC__, compare(id(Number), id(Text)) < 0, true)
    eq(__LOC__, id((#a: mixedPoly)) > id((#1: mixedPoly)), true)
    eq(__LOC__, id((#1: mixedPoly)) < id((#a: mixedPoly)), true)
    eq(__LOC__, id(Wrapped(Text)) > id(Wrapped(Number)), true)
    eq(__LOC__, 0 > compare(id(Hidden.missing), id(Hidden.present)), true)
    eq(__LOC__, 0 < compare(id(Hidden.present), id(Hidden.missing)), true)
    eq(__LOC__, id(WrappedHidden(Hidden.missing)) < id(WrappedHidden(Hidden.present)), true)
    eq(
      __LOC__,
      [Text, Number, Text]->Array.toSorted((a, b) => compare(a, b)->Ordering.fromInt),
      [Number, Text, Text],
    )
  })

  test("constant variants that JS operators order by their numeric values", () => {
    eq(__LOC__, id(Negative) < id(Nothing), true)
    eq(__LOC__, compare(id(Nothing), id(Yes)) < 0, true)
    eq(__LOC__, 0 > compare(id(Yes), id(Big)), true)
    eq(__LOC__, max(id(Big), id(Negative)), Big)
  })

  test("negative int constants", () => {
    eq(__LOC__, compare(-1, -1) == 0, true)
    eq(__LOC__, compare(-5, 3) > 0, false)
    eq(__LOC__, compare(-5, 3) < 0, true)
    eq(__LOC__, compare(3, -5) > 0, true)
    let k = -1
    eq(__LOC__, compare(k, 0) <= 0, true)
    eq(__LOC__, compare(-1, id(-1)) == 0, true)
  })

  test("floats that are not NaN", () => {
    eq(__LOC__, compare(id(1.5), id(2.5)) < 0, true)
    eq(__LOC__, compare(id(2.5), id(2.5)) == 0, true)
    eq(__LOC__, compare(id(-0.5), id(-1.5)) > 0, true)
  })

  test("zero on the left, which folds to the reversed operator", () => {
    eq(__LOC__, 0 > compare(id(1), id(2)), true)
    eq(__LOC__, 0 < compare(id(1), id(2)), false)
    eq(__LOC__, 0 >= compare(id("b"), id("a")), false)
    eq(__LOC__, 0 <= compare(id(2n), id(2n)), true)
    eq(__LOC__, 0 == compare(id(true), id(true)), true)
    eq(__LOC__, 0 != compare(id(A), id(C)), true)
  })

  test("zero on the left of a runtime call", () => {
    let nan = id(Float.Constants.nan)
    eq(__LOC__, 0 > compare(nan, id(1.0)), true)
    eq(__LOC__, 0 == compare(nan, nan), true)
    eq(__LOC__, 0 > compare(id({x: 1}), id({x: 2})), true)
  })
})
