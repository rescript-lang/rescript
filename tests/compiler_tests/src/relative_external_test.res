open Mocha
open Test_utils

@module("./relative_external_fixture.js") @scope("counter")
external value: int = "value"

@module("./relative_external_fixture.js")
external receiverTag: taggedTemplate<int, bool> = "receiverTag"

let read = () => (value, value)

describe("same-file relative externals", () => {
  test("ordinary reads keep the captured value", () => {
    eq(__LOC__, read(), (1, 1))
    eq(__LOC__, read(), (1, 1))
  })
  test("a relative external tag does not gain a receiver", () => {
    ok(__LOC__, receiverTag`value: ${1}`)
  })
})
