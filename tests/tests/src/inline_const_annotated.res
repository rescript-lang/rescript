// Annotated @inline constants are inlined like unannotated ones.
type id = int

@inline let annotated: int = 7
@inline let aliased: id = 8
@inline let label: string = "label"
@inline let ratio: float = 1.5

let uses = (annotated, aliased, label, ratio)
