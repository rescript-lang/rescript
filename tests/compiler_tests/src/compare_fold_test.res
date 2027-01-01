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
type level = | @as(null) Off | @as(1) Dim | @as(2) Bright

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
    eq(__LOC__, compare(id(Off), id(Dim)) < 0, true)
    eq(__LOC__, compare(id(Bright), id(Off)) > 0, true)
    eq(__LOC__, compare(id(Off), id(Off)) == 0, true)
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
