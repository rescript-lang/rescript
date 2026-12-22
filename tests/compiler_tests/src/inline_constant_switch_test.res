open Mocha
open Test_utils

// Inlining both functions leaves a switch on a char constant. Cases with the
// same action share one body, so the result comes from the last case of a
// group.

@inline
let classify = x =>
  switch x {
  | 'a' => "a"
  | 98 => "b"
  | 'c' .. 'e' => "c-e"
  | 102 | 'g' => "f-g"
  | _ => "other"
  }

@inline
let check = (actual, expected) => eq(__LOC__, actual, expected)

describe(__MODULE__, () => {
  test("an inlined switch on a char constant", () => {
    check(classify('a'), "a")
    check(classify('b'), "b")
    check(classify('c'), "c-e")
    check(classify('d'), "c-e")
    check(classify('e'), "c-e")
    check(classify('f'), "f-g")
    check(classify('g'), "f-g")
    check(classify('z'), "other")
  })
})
