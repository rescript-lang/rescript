// Compiled as a file of a package root, so the path leads out of the package

@module("../outside.js") @instanceOf("Outside")
type outside

@unboxed
type value =
  | Outside(outside)
  | Plain({"plain": bool})

// Not inlined into a file that the class has no path from
@inline
let kind = value =>
  switch value {
  | Outside(_) => "outside"
  | Plain(_) => "plain"
  }
