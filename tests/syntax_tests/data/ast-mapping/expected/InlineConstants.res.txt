/** A documented constant. */
@deprecated("use limit") @inline
let oldLimit = 10

@inline let name = "x"
@inline let big = 12n
@inline let ratio = 1.5
@inline let enabled = true

// Not inline constants: annotated, or not a literal.
@inline let annotated: int = 3
@inline let double = x => x * 2

module type S = {
  @inline(10) let limit: int
  @inline("x") let name: string
}
