/** A documented constant. */
@deprecated("use limit") @inline
let oldLimit = 10

@inline let name = "x"
@inline let big = 12n
@inline let ratio = 1.5
@inline let enabled = true
@inline let annotated: int = 3

// Not an inline constant: the value is not a literal.
@inline let double = x => x * 2

module type S = {
  @inline(10) let limit: int
  @inline("x") let name: string
}
