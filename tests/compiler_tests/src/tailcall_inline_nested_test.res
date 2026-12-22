// `b` is inlined into `a` in JavaScript, and `c` into `b`. Inlining `c` binds
// its parameter `k` to a function, so the body of `b` that `a` gets declares
// `k`. That declaration must stay a declaration: it was once turned into an
// expression statement, and calling `k` failed with a ReferenceError.
open Mocha
open Test_utils

let steps = ref(0)

let main = z => {
  let c = (k, y) => {
    steps := steps.contents + y
    steps := steps.contents + y + 1
    steps := steps.contents + y + 2
    k(y)
  }
  let rec a = n => {
    steps := steps.contents + n
    steps := steps.contents + n + 1
    steps := steps.contents + n + 2
    if n > 10 {
      b(n)
    } else {
      0
    }
  }
  and b = n => {
    steps := steps.contents + n
    steps := steps.contents + n + 1
    steps := steps.contents + n + 2
    if n > 100 {
      a(n - 100)
    } else {
      c(x => x + n, n)
    }
  }
  a(z) + a(z + 1)
}

describe(__MODULE__, () => {
  test("a function inlined into one that is inlined in turn", () => eq(__LOC__, main(20), 82))
})
