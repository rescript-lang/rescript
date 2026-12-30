@@warning("@51")

let rec count = n =>
  if n <= 0 {
    0
  } else {
    1 + (@tailcall count(n - 1))
  }
