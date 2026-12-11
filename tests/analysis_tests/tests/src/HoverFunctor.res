module type Ord = {
  type t
  let compare: (t, t) => int
}

module MakeSet = (O: Ord) => {
  //     ^hov
  type t = array<O.t>
  let add = (s: t, x: O.t) => s->Array.concat([x])
}

module Pair = (A: Ord, B: Ord) => {
  //   ^hov
  type t = (A.t, B.t)
}

module Inline = (X: {
  //     ^hov
  let x: int
}) => {
  let y = X.x
}

module IntOrd = {
  type t = int
  let compare = (a: int, b) => a - b
}

// An applied functor is a plain module
module IntSet = MakeSet(IntOrd)
//      ^hov

// A partially applied functor keeps its remaining parameter
module PairInt = Pair(IntOrd)
//      ^hov

module Counter = () => {
  //     ^hov
  let count = ref(0)
}

module type Primitive = {
  type t
}

module Gen = (P: Primitive, ()) => {
  //   ^hov
  type t = P.t
}

module GenFirst = ((), P: Primitive) => {
  //     ^hov
  type t = P.t
}

module Curried = (A: Ord) => (B: Ord) => {
  //     ^hov
  type t = (A.t, B.t)
}

module GenCurried = () => (P: Primitive) => {
  //     ^hov
  type t = P.t
}

module GenApplied = Gen(IntOrd)
//      ^hov

// A functor whose body is an application keeps its parameter
module Wrapped = (O: Ord) => MakeSet(O)
//      ^hov

module StrOrd = {
  type t = string
  let compare = (_: string, _: string) => 0
}

module MakePair = (A: Ord, B: Ord) => {
  type t = (A.t, B.t)
  let make = (a: A.t, b: B.t): t => (a, b)
}

// An application to all arguments at once is a plain module
module Both = MakePair(IntOrd, StrOrd)
//      ^hov

let both = Both.make(1, "a")
//              ^def

// Aliases of applications show the application
module BothAlias = Both
//      ^hov

let bothAlias = BothAlias.make(1, "a")
//                        ^def

let bothAliasModule = BothAlias.make(1, "a")
//                     ^def

module IntSetAlias = IntSet
//      ^hov

module PairIntAlias = PairInt
//      ^hov

module Triple = (A: Ord, B: Ord, C: Ord) => {
  type t = (A.t, B.t, C.t)
}

// A partial application to two arguments keeps the last parameter
module TwoOfThree = Triple(IntOrd, StrOrd)
//      ^hov

module type S = {
  type t
}

module Named = (A: Ord, B: Ord): S => {
  type t = (A.t, B.t)
}

// An application with a named module type is still a module
module NamedInt = Named(IntOrd)
//      ^hov

// A functor-typed parameter
module Higher = (F: (X: Ord) => S) => {
  //   ^hov
  module R = F(IntOrd)
}
