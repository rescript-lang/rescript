// Members of a functor application show the application's types, with the
// argument for the parameter, and still stand for the functor's body.
module type Ord = {
  type t
  let compare: (t, t) => int
}

module MakeSet = (O: Ord) => {
  type t = array<O.t>
  /** Adds an item. */
  let add = (s: t, x: O.t) => s->Array.concat([x])
  module Nested = {
    let first = (s: t): option<O.t> => s[0]
  }
}

module IntSet = MakeSet({
  type t = int
  let compare = (a: int, b) => a - b
})

let s = IntSet.add([], 1)
//             ^hov

let t: IntSet.t = []
//            ^hov

// IntSet.
//        ^com

// IntSet.Nested.
//               ^com

// let _ = IntSet.add(
//                    ^she

let s2 = IntSet.add([], 2)
//              ^def

let s3 = IntSet.add([], 3)
//              ^ref

let s4 = IntSet.add([], 4)
//              ^ren insert

let s5 = IntSet.add([], 5)
//        ^hov

// The argument is a path: the compiler names the types by `Make(IntOrd).t`.
module IntOrd = {
  type t = int
  let compare = (a: int, b) => a - b
}

module Make = (O: Ord) => {
  type box = {v: O.t, mutable n: int}
  type kind = Leaf | Node(O.t)
  let get = (b: box) => b.v
  let mk = (v): box => {v, n: 0}
}

module B = Make(IntOrd)

let b = B.mk(1)
let v = B.get(b)
//        ^hov

// Hover on code that is not compiled yet, read through completion.
// let unsaved = B.mk
//                 ^hov

// b->
//    ^com

// b.
//   ^com

let k = B.Leaf
//  ^hov

// switch k { |
//             ^com

let f = (x: B.box) => x
// f(
//   ^she

// An alias of the application, a module nested in it, and a functor of two
// parameters applied one at a time.
module Alias = IntSet
// Alias.
//       ^com

module Nested = IntSet.Nested
// Nested.
//        ^com

module MakePair = (A: Ord, C: Ord) => {
  let pair = (x: A.t, y: C.t) => (x, y)
}

module First = MakePair(IntOrd)
module Pair = First({
  type t = string
  let compare = (a: string, b) => a < b ? -1 : a > b ? 1 : 0
})
// Pair.
//      ^com

// An application inside a functor's body, seen through an application of
// that functor.
module MakeOuter = (O: Ord) => {
  module Inner = MakeSet(O)
}
module Outer = MakeOuter(IntOrd)
// Outer.Inner.
//             ^com

let localModule = () => {
  module Local = MakeSet(IntOrd)
  // Local.
  //       ^com
  Local.add([], 1)
}

// A type of a nested scope of this file in the type of an applied member.
module Lib = {
  type cfg = {name: string, size: int}
  module F = (O: Ord) => {
    let f = (_: O.t): cfg => {name: "", size: 1}
  }
  module M = F(IntOrd)
}
// Lib.M.f(1).
//            ^com

// A nested module of the body using a type of the body.
module MakeN = (O: Ord) => {
  type r = {item: O.t}
  module Nested = {
    let mk = (x: O.t): r => {item: x}
  }
}
module N = MakeN(IntOrd)
// N.Nested.mk(1).
//                ^com

let n = N.Nested.mk(1)
//               ^hov

// A generic record.
module Gen = (O: Ord) => {
  type t<'a> = {key: O.t, value: 'a}
  let make = (key: O.t, value: 'a): t<'a> => {key, value}
}
module G = Gen(IntOrd)
let g = G.make(1, "a")
// g.
//   ^com

// A result signature with a constraint.
module type S = {
  type elt
  type t
  let add: (t, elt) => t
}
module MakeC = (O: Ord): (S with type elt = O.t) => {
  type elt = O.t
  type t = array<O.t>
  let add = (s, x) => s->Array.concat([x])
}
module C = MakeC(IntOrd)
let ce: C.elt = 1
//        ^hov

let td = IntSet.add([], 1)
//  ^typ

// An application in a functor's body, of a functor declared elsewhere, to a
// module of the body that is named like a module next to that functor.
module Elsewhere = {
  module MakeOne = (O: Ord) => {
    type t = array<O.t>
    let one = (s: t): O.t => s->Array.getUnsafe(0)
  }
  module K = {
    type t = {wrong: bool}
    let compare = (_: t, _: t) => 0
  }
}
module MakeWrap = (O: Ord) => {
  module K = {
    type t = {k: O.t}
    let compare = (_: t, _: t) => 0
  }
  module Inner = Elsewhere.MakeOne(K)
}
module Wrap = MakeWrap(IntOrd)
// Wrap.Inner.one(s).
//                   ^com

module WrapInner = Wrap.Inner
// WrapInner.one(s).
//                  ^com

// The argument of the inner application names a type of the body.
module MakeDeep = (O: Ord) => {
  type r = {r3: O.t}
  module Deep = {
    module K = {
      type t = r
      let compare = (_: t, _: t) => 0
    }
    module Inner = Elsewhere.MakeOne(K)
  }
}
module D = MakeDeep(IntOrd)
// D.Deep.Inner.one(s).
//                     ^com

// Recursive modules, one of them an application.
module rec RA: {
  type t = array<RB.t>
  let one: t => RB.t
} = Elsewhere.MakeOne(RB)
and RB: {
  type t = Leaf | Node(RA.t)
  let compare: (t, t) => int
} = {
  type t = Leaf | Node(RA.t)
  let compare = (_, _) => 0
}
// RA.one(s).
//           ^com

// switch RA.one(s) { |
//                     ^com

// An application whose argument is an application: its types name the
// argument by a path like `WrapOrd(IntOrd).t`, which no source can write, so
// they show the body's types.
module WrapOrd = (O: Ord) => {
  type t = O.t
  let compare = O.compare
}
module Use = (X: Ord) => {
  type one = {first: X.t}
  let id = (x: X.t): X.t => x
  let one = (x: X.t): one => {first: x}
}
module UW = Use(WrapOrd(IntOrd))
let uw = UW.id
//          ^hov
// let unsavedUw = UW.id
//                    ^hov
// let _ = UW.id(
//               ^she
// UW.
//    ^com
// UW.one(1).
//           ^com

// Values suggested for an expected type of the application.
module MakeE = (O: Ord) => {
  type t
  let make = (_: O.t): t => %raw(`0`)
}
module E = MakeE(IntOrd)
type holder = {e: E.t}
// let h: holder = {e: }
//                    ^com

// A constructor of an application has the argument's types.
let node = B.Node(1)
//           ^hov
