// The declared types a signature's @inline constant may have: its own, an
// alias of it, private or not, and an abstract type.
module type S = {
  type id = int
  type priv = private int
  type abstract
  @inline(1) let own: int
  @inline(2) let aliased: id
  @inline(3) let privateAlias: priv
  @inline(4) let hidden: abstract
  @inline(97) let letter: char
}

module M: S = {
  type id = int
  type priv = int
  type abstract = int
  @inline let own = 1
  @inline let aliased = 2
  @inline let privateAlias = 3
  @inline let hidden = 4
  @inline let letter = 97
}

let uses = (M.own, M.aliased, M.privateAlias :> int, M.letter)
let hidden = M.hidden

// An implementation may repeat the constant as the payload, as a signature
// writes it, behind a private type (as in rescript-nodejs).
module Encoding: {
  type t = private string
  @inline("ascii") let ascii: t
} = {
  type t = string
  @inline("ascii") let ascii = "ascii"
}

let encoding = (Encoding.ascii :> string)
