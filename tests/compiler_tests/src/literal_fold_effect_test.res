open Mocha
open Test_utils

/***
`typeof` and `isNullable` of an array literal, or of the `.length` of a
call, fold to a constant only when the operand runs no code, so the calls in
it still run.
*/

let count = ref(0)

@inline(never)
let tick = () => {
  count := count.contents + 1
  1
}

@inline(never)
let tickArray = () => {
  count := count.contents + 1
  [1]
}

let typeofLiteral = () => Type.typeof([tick()])

let typeofSpread = (base: array<int>) => Type.typeof([...base, tick()])

let typeofLength = () => Type.typeof(Array.length(tickArray()))

let isNullableLiteral = () => Nullable.isNullable(Nullable.make([tick()]))

let isNullableSpread = (base: array<int>) => Nullable.isNullable(Nullable.make([...base, tick()]))

let isNullableBlock = () => Nullable.isNullable(Nullable.make((tick(), 2)))

// Literals that run no code still fold
let typeofPure = (x: int) => Type.typeof([x])

let isNullablePure = (x: int) => Nullable.isNullable(Nullable.make([x]))

describe(__MODULE__, () => {
  test("typeof", () => {
    count := 0
    eq(__LOC__, typeofLiteral(), #object)
    eq(__LOC__, typeofSpread([0]), #object)
    eq(__LOC__, typeofLength(), #number)
    eq(__LOC__, count.contents, 3)
  })

  test("isNullable", () => {
    count := 0
    eq(__LOC__, isNullableLiteral(), false)
    eq(__LOC__, isNullableSpread([0]), false)
    eq(__LOC__, isNullableBlock(), false)
    eq(__LOC__, count.contents, 3)
  })

  test("literals that run no code", () => {
    eq(__LOC__, typeofPure(1), #object)
    eq(__LOC__, isNullablePure(1), false)
  })
})
