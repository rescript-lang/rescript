// Inlining another module's function renames its local variables, including
// the exception a handler binds.
open Mocha
open Test_utils

let caught = () => (
  Inline_assign_cross_module_lib.orDefault(() => 1, 0),
  Inline_assign_cross_module_lib.orDefault(() => JsError.throwWithMessage("boom"), 2),
)

describe(__MODULE__, () => {
  test("a function with a try handler, inlined twice in a function", () => {
    eq(__LOC__, (1, 2), caught())
  })
})
