// @inline constants are values of their module, so genType exports them
@genType @inline let answer = 42

@genType @inline let greeting = "hello"

@genType @inline let ratio = 1.5

module Nested = {
  @genType @inline let flag = true
  @genType let after = "after"
}
