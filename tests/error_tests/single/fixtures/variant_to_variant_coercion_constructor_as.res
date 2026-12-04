type t = A | @as("x") B
type u = B
let f = (v: u) => (v :> t)
