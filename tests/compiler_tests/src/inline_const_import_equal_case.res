// The library's constant is the literal 1, like the last case. The match
// compiler reorders cases with equal actions, but these must not count as
// equal: the case that uses the library would become unreachable, and the
// library would no longer be imported.
type t = A | B(int)

let value = (x, isSpecial) =>
  switch x {
  | A if isSpecial() => 0
  | A | B(2) => Inline_const_import_lib.int
  | _ => 1
  }
