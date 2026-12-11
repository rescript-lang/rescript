// The directory of this file as a module, which is its index.js

@module(".") @instanceOf("Ring")
type ring

@new @module(".") external makeRing: unit => ring = "Ring"

@unboxed
type value =
  | Ring(ring)
  | Plain({"plain": bool})

let kind = value =>
  switch value {
  | Ring(_) => "ring"
  | Plain(_) => "plain"
  }

let kinds = [kind(Ring(makeRing())), kind(Plain({"plain": true}))]
