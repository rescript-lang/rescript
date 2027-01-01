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

// The attribute is on the constraint, which is not printed as a return type.
let constraintAttributeInArrow = x => @attr (x: int)
let constraintAttributeInArrowBraced = x => {@attr (x: int)}
let constraintAttributeInArrowAsync = async x => @attr (x: int)
let constraintAttributeInCallback = foo(x => @attr (x: int))
let constraintAttributeInArrowComments = x => /* c1 */ @attr (x /* c2 */: int) // c3
let returnTypeAttributeOnBody = (x): int => @attr x
