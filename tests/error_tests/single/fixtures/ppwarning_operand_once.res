// The operands of an arithmetic operator are type checked once, so a
// @ppwarning on one is reported once, however deeply it is nested.
let int = 1 + (1 + (1 + (@ppwarning("int operand") 2)))
let float = 1.5 + (@ppwarning("float operand") 2.5)
let left = (@ppwarning("left operand") 1) + 2
