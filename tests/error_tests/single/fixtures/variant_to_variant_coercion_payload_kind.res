type t = A | B({x: int})
type u = B(int)
let f = (v: u) => (v :> t)
