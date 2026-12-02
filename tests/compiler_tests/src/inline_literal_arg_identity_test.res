open Mocha
open Test_utils

// An inlined function reads a literal argument as one value: the literal is
// built once, not at each use of the parameter.

type xy = {x: int, y: int}

@inline
let same = (b: xy) => b === b

@inline
let samePair = (p: (int, int)) => p === p

@inline
let sameOption = (o: option<xy>) => o === o

@inline
let sum = (b: xy) => b.x + b.y

describe(__MODULE__, () => {
  test("a record literal", () => ok(__LOC__, same({x: 1, y: 2})))
  test("a tuple literal", () => ok(__LOC__, samePair((1, 2))))
  test("an option of a record literal", () => ok(__LOC__, sameOption(Some({x: 1, y: 2}))))
  test("fields of a record literal", () => eq(__LOC__, sum({x: 1, y: 2}), 3))
})
