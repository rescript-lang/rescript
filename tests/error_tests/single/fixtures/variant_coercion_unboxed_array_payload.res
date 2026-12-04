@unboxed type t = Strings(array<string>) | @as("none") None
let g = (v: t) => (v :> string)
