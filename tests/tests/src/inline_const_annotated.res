// Annotated @inline constants are inlined like unannotated ones.
type id = int

@inline let annotated: int = 7
@inline let aliased: id = 8
@inline let label: string = "label"
@inline let ratio: float = 1.5

// The literal fills in a type variable.
@inline let inferred: _ = 9
@inline let named: 'a = 10

let uses = (annotated, aliased, label, ratio, inferred, named)
