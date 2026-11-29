// Annotated @inline constants are inlined like unannotated ones.
type id = int

@inline let annotated: int = 7
@inline let aliased: id = 8
@inline let label: string = "label"
@inline let ratio: float = 1.5
@inline let letter: char = 97

// The literal fills in a type variable.
@inline let inferred: _ = 9
@inline let named: 'a = 10

let uses = (annotated, aliased, label, ratio, letter, inferred, named)

// An alias annotation leaves `int` itself alone, here and in the interface
// that inline_const_annotated_use.res reads.
let one = 1
let add = (a, b) => a + b
