// Uses of inline_const_annotated.res from another module: its `int` values
// are still `int`, and its constants are inlined here too.
let two: int = Inline_const_annotated.add(Inline_const_annotated.one, 1)
let constants = (Inline_const_annotated.aliased, Inline_const_annotated.letter)
