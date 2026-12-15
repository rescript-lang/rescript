@@config({flags: ["-enable-experimental", "LetUnwrap"]})

open Mocha
open Test_utils

let rec countdown = n =>
  if n <= 0 {
    0
  } else {
    @tailcall
    countdown(n - 1)
  }

let rec consume = n => {
  let? Some(next) = n > 0 ? Some(n - 1) : None
  @tailcall
  consume(next)
}

// Inlining advance must expose the marked call as a self-call, while the
// captured ref is lowered to a mutable local.
let countWithRef = n => {
  let total = ref(0)
  let rec loop = left =>
    if left <= 0 {
      total.contents
    } else {
      @inline
      let advance = () => {
        total := total.contents + 2
        @tailcall
        loop(left - 1)
      }
      advance()
    }
  loop(n)
}

describe(__MODULE__, () => {
  test("annotated self-calls stay stack-safe", () => {
    eq(__LOC__, 0, countdown(100000))
    eq(__LOC__, None, consume(100000))
  })
  test("an annotated self-call survives inlining around a ref", () => {
    eq(__LOC__, 200000, countWithRef(100000))
  })
})
