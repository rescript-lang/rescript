// Bindings that shadow a JS global where `external_shadow_test.res` has no
// case: a catch parameter, and a record rest field nested in an expression or
// a function. The shadow pass must still run on these programs and read the
// global through `globalThis`. In a function the printer would rename the
// binding instead, so only the generated code would change; in a toplevel
// expression, reading the binding would give the wrong value.
open Mocha
open Test_utils

%%raw(`
globalThis.raw_shadowH = 90;
globalThis.shadowI = 100;
`)

module G = {
  // the catch parameter of a handler binding `shadowH` is `raw_shadowH`
  @val external rawShadowH: int = "raw_shadowH"
  @val external shadowI: int = "shadowI"
}

let throwing: unit => int = %raw(`() => { throw new Error("boom") }`)

let caughtH = try throwing() catch {
| JsExn(shadowH) => G.rawShadowH + (shadowH->JsExn.message->Option.isSome ? 1 : 0)
}

let catchH = (f: unit => int) =>
  try f() catch {
  | JsExn(shadowH) => G.rawShadowH + (shadowH->JsExn.message->Option.isSome ? 1 : 0)
  }

type withI = {shadowI: int, other: int}
type onlyOther = {other: int}

let makeI: unit => withI = %raw(`() => ({shadowI: 2, other: 3})`)

let restI = switch makeI() {
| {shadowI: 0} => 0
| {shadowI, ...onlyOther as rest} => shadowI * 1000 + rest.other * 10 + G.shadowI
}

let nestedRestI = (x: withI) => {
  let read = () => {
    let {shadowI, ...onlyOther as rest} = x
    shadowI * 1000 + rest.other * 10 + G.shadowI
  }
  read()
}

describe(__MODULE__, () => {
  test("a global shadowed by a catch parameter", () => {
    eq(__LOC__, caughtH, 91)
    eq(__LOC__, catchH(() => 1), 1)
    eq(__LOC__, catchH(throwing), 91)
  })
  test("a global shadowed by a nested record rest field", () => {
    eq(__LOC__, restI, 2130)
    eq(__LOC__, nestedRestI({shadowI: 2, other: 3}), 2130)
  })
})
