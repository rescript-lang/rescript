module type Ord = {
  type t
  let compare: (t, t) => int
}

module MakeBag = (O: Ord) => {
  type t = array<O.t>

  /** Inserts an item. */
  let insert = (b: t, x: O.t) => b->Array.concat([x])
}

module Helpers = {
  /** The size of a list. */
  let size = (l: list<int>) => List.length(l)
}

module Make = (O: Ord) => {
  type item = O.t

  /** A local alias in the functor body. */
  module Inner = Helpers

  /** A nested application in the functor body. */
  module S = MakeBag(O)
}
