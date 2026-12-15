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

describe(__MODULE__, () => {
  test("annotated self-calls stay stack-safe", () => {
    eq(__LOC__, 0, countdown(100000))
    eq(__LOC__, None, consume(100000))
  })
})
