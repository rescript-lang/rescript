open Mocha
open Test_utils

describe(__MODULE__, () => {
  test("reads and writes elements", () => {
    let xs = [[1, 2], [3]]
    eq(__LOC__, xs[0], Some([1, 2]))
    eq(__LOC__, xs[2], None)
    xs[2] = [4]
    eq(__LOC__, xs, [[1, 2], [3], [4]])
  })

  test("ignores an Array module in scope", () => {
    module Array = {
      let get = (_, i) => i * 10
      let set = (xs, i, v) => xs->Array.setUnsafe(i, v + 1)
    }
    let xs = [1]
    eq(__LOC__, xs[3], None)
    eq(__LOC__, Array.get(xs, 3), 30)
    xs[0] = 5
    eq(__LOC__, xs, [5])
    Array.set(xs, 0, 5)
    eq(__LOC__, xs, [6])
  })

  test("ignores a local module named Stdlib_Array", () => {
    module Stdlib_Array = {
      let get = (_, _) => "wrong"
      let set = (_, _, _) => ()
    }
    let xs = [1]
    let first = xs[0]
    xs[0] = 3
    eq(__LOC__, first, Some(1))
    eq(__LOC__, xs, [3])
    eq(__LOC__, Stdlib_Array.get(xs, 0), "wrong")
  })

  test("doesn't need the Array module in scope to have get and set", () => {
    module Array = {}
    let xs = [1]
    xs[1] = 2
    eq(__LOC__, xs[1], Some(2))
  })
})
