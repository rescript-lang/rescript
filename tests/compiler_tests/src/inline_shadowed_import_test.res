// A JS global with the name of a module that is imported, though every use of
// it is inlined, is still read as the global, not as the import.
open Mocha
open Test_utils

%%raw(`globalThis.Inline_shadowed_import_lib = 70`)

@val external libGlobal: int = "Inline_shadowed_import_lib"

let doubled = Inline_shadowed_import_lib.double(2)

describe(__MODULE__, () => {
  test("a global named like an import whose uses are all inlined", () => {
    eq(__LOC__, doubled, 4)
    eq(__LOC__, libGlobal, 70)
  })
})
