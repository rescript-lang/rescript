// A `let rec` whose recursive call the optimizer removes is no longer
// recursive. `deep_flatten` then moves it out of its `let rec` group, so the
// alias pass can inline it: `y` is the constant 3 and the module has no side
// effect.
open Mocha
open Test_utils

let debug = false

let rec f = x =>
  if debug {
    f(x - 1)
  } else {
    x + 1
  }

let y = f(2)

describe(__MODULE__, () => {
  test("a let rec that is no longer recursive is inlined", () => eq(__LOC__, y, 3))
})
