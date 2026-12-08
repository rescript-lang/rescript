// Using only `@inline` constants of a module with side effects imports the
// module, so its top-level code runs. Each use becomes a literal.
open Mocha
open Test_utils

module Alias = Inline_const_import_lib

let int = Inline_const_import_lib.int
let string = Inline_const_import_lib.string
let viaAlias = Alias.float

let viaOpen = {
  open Inline_const_import_lib
  int + 1
}

// A pure module isn't imported for its `@inline` constants
let pure = Inline_const_import_pure_lib.value

@scope("globalThis") @val external loaded: Nullable.t<bool> = "inlineConstImportLibLoaded"

describe(__MODULE__, () => {
  test("the module of a used @inline constant is loaded", () => {
    eq(__LOC__, loaded, Nullable.make(true))
    eq(__LOC__, (int, string, viaAlias, viaOpen, pure), (1, "s", 1.5, 2, 2))
  })
})
