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
})
