// @inline constants are also fields of their module: uses get the literal,
// and the module exports the value like a `let`.

@inline let int = 3
@inline let str = "hello"
@inline let flag = true
@inline let big = 10n
@inline let float = 1.5
let after = "after"

let uses = (int, str, flag, big, float)

// Fields after a constant, also in nested modules
module Nested = {
  @inline let c = 1
  let v = "v"

  module Inner = {
    @inline let d = 2
  }

  let w = "w"
}

let nestedUses = (Nested.c, Nested.v, Nested.Inner.d, Nested.w)

// A signature can hide a constant behind a plain value
module Hidden: {
  let c: int
  let v: string
} = {
  @inline let c = 5
  let v = "v5"
}

let hiddenUses = (Hidden.c, Hidden.v)

// A signature can reorder and drop fields
module Reordered: {
  let v: string
  @inline(6) let c: int
} = {
  @inline let c = 6
  let skipped = 0
  let v = "v6"
}

module type S = {
  @inline(7) let c: int
  let v: string
}

module Impl = {
  @inline let c = 7
  let v = "v7"
}

// Functor bodies and arguments
module Make = (X: S) => {
  @inline let k = 8
  let both = (X.c, X.v)
}

module Applied = Make(Impl)

module Included = {
  include Impl
  let w = "w7"
}

module Alias = Impl

module type Plain = {
  let c: int
  let v: string
}

// First-class modules
let packed: module(Plain) = module(Impl)
let packedS: module(S) = module(Impl)

let unpackPlain = (m: module(Plain)) => {
  let module(P) = m
  (P.c, P.v)
}

let unpackS = (m: module(S)) => {
  let module(P) = m
  (P.c, P.v)
}

// Recursive modules
module rec Rec1: {
  @inline(9) let k: int
  let f: unit => int
} = {
  @inline let k = 9
  let f = () => Rec2.g()
}
and Rec2: {
  let g: unit => int
} = {
  let g = () => Rec1.k + 1
}
