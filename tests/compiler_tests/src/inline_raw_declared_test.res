open Mocha
open Test_utils

module Lib = Inline_raw_declared_lib

describe(__MODULE__, () => {
  test("calling what another module's raw code declares", () => {
    eq(__LOC__, Lib.callsHelper(21), 42)
    eq(__LOC__, Lib.callsScoped(2), 6)
    eq(__LOC__, Lib.callsPath(2), 8)
    eq(__LOC__, Lib.readsConstant(), 7)
    eq(__LOC__, Lib.makesInstance(5), 5)
  })
  test("calling a global is inlined", () => eq(__LOC__, Lib.callsGlobal("1.5"), 1.5))
})
