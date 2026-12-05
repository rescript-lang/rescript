@genType @inline(42) let answer: int

// Hidden behind a plain value
@genType let hidden: int

module Nested: {
  @genType @inline(true) let flag: bool
  @genType let after: string
}
