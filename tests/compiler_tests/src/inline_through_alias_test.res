// A call through a variable bound to another module's @inline function is
// inlined like a call of the function itself.
open Mocha
open Test_utils

let getOr = Option.getOr
let {map} = module(Option)

let viaLet = (opt: option<int>) => getOr(opt, 0)
let viaDestructured = (opt: option<int>) => opt->map(x => x + 1)

let viaLocal = (opt: option<int>) => {
  let getOr = Option.getOr
  getOr(opt, 1)
}

// The arguments still run in order.
let inOrder = () => {
  let log = []
  let getOr = Option.getOr
  let v = getOr(
    {
      log->Array.push("opt")
      Some(2)
    },
    {
      log->Array.push("default")
      0
    },
  )
  (v, log)
}

describe(__MODULE__, () => {
  test("let f = M.f", () => {
    eq(__LOC__, viaLet(Some(2)), 2)
    eq(__LOC__, viaLet(None), 0)
  })

  test("let {f} = module(M)", () => {
    eq(__LOC__, viaDestructured(Some(2)), Some(3))
    eq(__LOC__, viaDestructured(None), None)
  })

  test("a local let f = M.f", () => {
    eq(__LOC__, viaLocal(Some(2)), 2)
    eq(__LOC__, viaLocal(None), 1)
  })

  test("arguments in order", () => {
    eq(__LOC__, inOrder(), (2, ["opt", "default"]))
  })
})
