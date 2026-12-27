open Mocha
open Test_utils

// The inlined body would name this function instead of the global.
%%raw(`function parseFloat(_text) { return 100 }`)

@val external parseFloat: string => float = "parseFloat"

describe(__MODULE__, () => {
  test("calling an @inline function that calls a global this module shadows", () => {
    eq(__LOC__, parseFloat("1.5"), 100.)
    eq(__LOC__, Inline_raw_declared_lib.callsGlobal("1.5"), 1.5)
  })
})
