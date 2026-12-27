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

  test("calls an element with a piped argument", () => {
    module Array = {
      let get = Array.getUnsafe
    }
    let fns = [x => x + 1, x => x * 2]
    eq(__LOC__, 5->fns[1], 10)
  })

  test("uses the Array module in scope", () => {
    module Array = {
      let get = (_, i) => i * 10
      let set = (xs, i, v) => xs->Array.setUnsafe(i, v + 1)
    }
    let xs = [1]
    eq(__LOC__, xs[3], 30)
    xs[0] = 5
    eq(__LOC__, xs, [6])
  })
})
