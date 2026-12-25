open Mocha
open Test_utils

/***
A name the compiler makes up, such as a loop's temporary or a suffixed
binding, avoids every word of the raw code in the module's output, the raw
code inlined from other modules included.
*/

// The end is raw code inlined from Raw_code_names_lib that reads a global
// `n_finish`, which does not exist. The loop's temporary must not take that
// name, or `typeof n_finish` would read it before it is initialized.
let inlinedRawFinish = () => {
  let s = ref(0)
  for n in 1 to Raw_code_names_lib.optionalFinish() {
    s := s.contents + n
  }
  s.contents
}

// The inner `x` would be printed `x$1`. Raw code that spells `x$1` relies
// on a generated name: the binding is printed `x$2` instead, and the raw code
// does not see it.
let rawSpellsSuffixed = x => {
  let inner = () => {
    let x = x + 1
    (%raw(`typeof x$1`): string) ++ Int.toString(x)
  }
  inner()
}

describe(__MODULE__, () => {
  test("loop end inlined from another module's raw code", () => {
    eq(__LOC__, inlinedRawFinish(), 0)
  })
  test("raw code spelling a suffixed name does not see the binding", () => {
    eq(__LOC__, rawSpellsSuffixed(1), "undefined2")
  })
})
