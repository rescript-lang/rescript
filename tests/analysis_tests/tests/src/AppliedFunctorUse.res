// Applications of another file's functor, and another file's applications.
module StrSet = AppliedFunctor.MakeSet({
  type t = string
  let compare = (a: string, b) => a < b ? -1 : a > b ? 1 : 0
})

let t: StrSet.t = []
//            ^hov

// StrSet.
//        ^com

let s = StrSet.add([], "a")
//             ^def

let i = AppliedFunctor.IntSet.add([], 1)
//                            ^hov

// AppliedFunctor.IntSet.
//                       ^com

let i2 = AppliedFunctor.IntSet.add([], 2)
//                      ^hov

// AppliedFunctor.B.
//                  ^com

// The argument is a module of this file.
module FloatOrd = {
  type t = float
  let compare = (a: float, b) => a < b ? -1 : a > b ? 1 : 0
}

module FloatBox = AppliedFunctor.Make(FloatOrd)

let b = FloatBox.mk(1.)
let v = FloatBox.get(b)
//               ^hov

// b.
//   ^com

// Types of the other file's nested scopes and nested modules.
// AppliedFunctor.Lib.M.f(1).
//                           ^com

// AppliedFunctor.N.Nested.mk(1).
//                               ^com

// A type of this file named like a member of the application.
type box = {other: float}
// FloatBox.mk(1.).
//                 ^com

// An application of the other file's functor in a functor's body, to a
// module named like one of the other file.
module MakeWrap = (O: AppliedFunctor.Ord) => {
  module IntOrd = {
    type t = {mine: O.t}
    let compare = (_: t, _: t) => 0
  }
  module Inner = AppliedFunctor.Make(IntOrd)
}
module Wrap = MakeWrap(FloatOrd)
// Wrap.Inner.get(b).
//                   ^com

// The other file's functor applied to an application.
module UF = AppliedFunctor.Use(AppliedFunctor.WrapOrd(FloatOrd))
let uf = UF.id
//          ^hov
// let unsavedUf = UF.id
//                    ^hov
// let _ = UF.id(
//               ^she
// UF.one(1.).
//            ^com
