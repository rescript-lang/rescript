let x = (Numbers.ten: int)

let x = @attr (10: int)
let x = (@attr 10: int)

let x = (street["number"]: int)
let x = (streets[0]: int)

let x = (true ? 1 : 0: int)

let constraintAttribute = @foo (v: b)
let constraintAttributeArgument = f(@foo (v: b))
let constraintAttributeOperand = @foo (v: int) + 1
let constraintAttributeBraced = @foo {(v: b)}
let constrainedTuple = ((1, 2): (int, int))
let constrainedUnitQualified = ((): M.t)
let constrainedInArray = [(1, 2): (int, int)]
let constrainedInList = list{(1, 2): (int, int)}
let constrainedCoerced = ((1, 2): t :> u)
