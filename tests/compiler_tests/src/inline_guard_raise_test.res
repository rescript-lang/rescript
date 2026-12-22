open Mocha
open Test_utils

let result = Inline_guard_raise_lib.addOne(1)

describe(__MODULE__, () => {
  test("top-level guarded @inline function inlines across modules", () => {
    eq(__LOC__, result, 2)
  })
})
