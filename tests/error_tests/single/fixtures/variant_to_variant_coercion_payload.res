type t = A | B(int)
type u = B(string)
let f = (v: u) => (v :> t)
