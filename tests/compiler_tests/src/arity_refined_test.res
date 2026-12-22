// `f` calls `g`, which is defined after it, so the first collection of facts
// doesn't know the arity of `g`'s result yet. Collecting again finds that `f`
// takes its arguments one at a time, and so does `h = f(1)`: `k3` passes `h`
// to `map` as it is, rather than wrapping it in a function.
open Mocha
open Test_utils

let calls = ref(0)

let rec f = x => {
  calls := calls.contents + 1
  calls := calls.contents + 1
  calls := calls.contents + 1
  if x > 5 {
    g(x)
  } else {
    g(x + 1)
  }
}
and g = x => {
  calls := calls.contents + 1
  calls := calls.contents + 1
  calls := calls.contents + 1
  y => x > 100 ? f(x - 1)(y) : x + y
}

let k2 = (a, arr: array<int>) => arr->Array.map(y => f(a)(y))
let h = f(1)
let k3 = arr => arr->Array.map(y => h(y))

describe(__MODULE__, () => {
  test("a function defined before the one it calls", () => {
    eq(__LOC__, k2(1, [1, 2]), [3, 4])
    eq(__LOC__, k3([1, 2]), [3, 4])
  })
})
