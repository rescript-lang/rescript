// The arity of `f`, which returns itself through an unboxed type, grows each
// time the facts are collected, so the collections after the inlining rounds
// only stop at their cap. The chain of functors below, applied one level at a
// time, gets one level inlined in each round, so the inlining rounds stop at
// their cap too. This checks that the file still compiles, also with
// `-check-lam`, and that the code stays right.
open Mocha
open Test_utils

@unboxed type rec t = T(int => t)

let calls = ref(0)

let rec f = x => {
  calls := calls.contents + x
  calls := calls.contents + 1
  calls := calls.contents + 1
  T(y => f(x + y))
}

let T(g) = f(1)
let T(h) = g(2)
let T(_) = h(3)

module Make = (A: {}) => {
  let v = 1

  module Next = (B: {}) => {
    let v = 2

    module Next = (B: {}) => {
      let v = 3

      module Next = (B: {}) => {
        let v = 4

        module Next = (B: {}) => {
          let v = 5

          module Next = (B: {}) => {
            let v = 6

            module Next = (B: {}) => {
              let v = 7

              module Next = (B: {}) => {
                let v = 8

                module Next = (B: {}) => {
                  let v = 9
                }
              }
            }
          }
        }
      }
    }
  }
}

module M1 = Make()
module M2 = M1.Next()
module M3 = M2.Next()
module M4 = M3.Next()
module M5 = M4.Next()
module M6 = M5.Next()
module M7 = M6.Next()
module M8 = M7.Next()
module M9 = M8.Next()

describe(__MODULE__, () => {
  test("a function whose arity grows each round", () => eq(__LOC__, calls.contents, 16))
  test("a chain of functors deeper than the rounds", () => eq(__LOC__, M9.v, 9))
})
