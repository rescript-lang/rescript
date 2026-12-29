// Exported @inline functions that other modules cannot inline.
let rec helper = x => x > 10 ? x : helper(x + 1)
@inline let usesHelper = x => helper(x) + 1
@inline let asyncOne = async x => x
@inline let withDirective = @directive("'use memo'") x => x
@module("./h.js") external raw: int => int = "raw"
@inline let relative = x => raw(x)

@inline
let sumTo = n => {
  let total = ref(0)
  for i in 0 to n {
    total := total.contents + i
  }
  total.contents
}

// Silenced where it is bound: no warning.
@warning("-113") @inline let silenced = x => helper(x)

// @inline on the function, silenced on the binding or the function: no
// warning.
@warning("-113") let onFunction = {@inline x => helper(x)}
let onFunctionToo = {@warning("-113") @inline x => helper(x)}

// Silenced on a type-constrained function: no warning.
@inline let constrained = (@warning("-113") x => helper(x): int => int)

// Silenced in a nested module only: the top-level value of the same name
// still warns.
module Nested = {
  @warning("-113") @inline let shadowed = x => helper(x)
}

@inline let shadowed = x => helper(x) - 1

// A functor silenced where it is bound: no warning.
module type S = {
  let v: int
}

@warning("-113") @inline
module Silenced = (X: S) => {
  let w = helper(X.v)
}

// The same with the @inline on the functor, below a module type constraint.
@warning("-113")
module Constrained: (X: S) => {
  let w: int
} = (@inline X: S) => {
  let w = helper(X.v)
}

// Stored for other modules: no warning.
@inline let closed = x => x + 1
@inline let rawLiteral = (): int => %raw(`1`)

// An external that names a declaration of this module's raw code.
%%raw(`function rawHelper(x) { return x }`)
@val external rawHelper: int => int = "rawHelper"
@inline let usesRawHelper = x => rawHelper(x)

// Raw code can name a variable or a %%raw declaration of this module.
@inline let rawCode = (): int => %raw(`helper(1)`)
