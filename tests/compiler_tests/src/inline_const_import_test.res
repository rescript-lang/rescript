// Using only `@inline` constants of a module with side effects imports the
// module, so its top-level code runs. Each use becomes a literal. The other
// ways to use such a constant each have their own inline_const_import_*.res,
// whose output shows whether that use alone imports the library.
open Mocha
open Test_utils

let int = Inline_const_import_lib.int
let string = Inline_const_import_lib.string

// A pure module isn't imported for its `@inline` constants
let pure = Inline_const_import_pure_lib.value

@scope("globalThis") @val external loaded: Nullable.t<bool> = "inlineConstImportLibLoaded"

describe(__MODULE__, () => {
  test("the module of a used @inline constant is loaded", () => {
    eq(__LOC__, loaded, Nullable.make(true))
    eq(__LOC__, (int, string, pure), (1, "s", 2))
  })
})
