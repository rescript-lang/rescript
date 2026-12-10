module type Ord = {
  type t
  let compare: (t, t) => int
}

module MakeSet = (O: Ord) => {
  type t = array<O.t>

  /** Adds an item. */
  let add = (s: t, x: O.t) => s->Array.concat([x])
}

/** Sets of integers. */
module IntSet = MakeSet({
  type t = int
  let compare = (a: int, b) => a - b
})

module Nested = {
  /** Sets of strings. */
  module StringSet = MakeSet({
    type t = string
    let compare = (a: string, b) => a < b ? -1 : a > b ? 1 : 0
  })
}

module IntOrd = {
  type t = int
  let compare = (a: int, b) => a - b
}

module MakePair = (A: Ord, B: Ord) => {
  type t = (A.t, B.t)
}

/** Pairs of integers, applied to both arguments at once. */
module IntPair = MakePair(IntOrd, IntOrd)

/** A partial application, still a functor. */
module IntFirst = MakePair(IntOrd)

/** Applies a functor from another file. */
module Remote = DocExtractionAppliedLib.Make(IntOrd)
