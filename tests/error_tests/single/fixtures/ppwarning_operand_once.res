// The operands of an arithmetic operator are type checked once, so a
// @ppwarning on one is reported once, however deeply it is nested.
let int = 1 + (1 + (1 + (@ppwarning("int operand") 2)))
let float = 1.5 + (@ppwarning("float operand") 2.5)

// A left operand that takes the type of the right operand
let fromRight = x => (@ppwarning("left operand, float from the right") x) + 1.5

// Neither operand has a known type, so both are ints
let byDefault = (x, y) =>
  (@ppwarning("left operand, int by default") x) + (@ppwarning("right operand, int by default") y)
