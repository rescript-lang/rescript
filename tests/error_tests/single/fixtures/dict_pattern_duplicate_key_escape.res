let f = (d: dict<int>) =>
  switch d {
  | dict{"A": 1, "\u0041": 2} => true
  | _ => false
  }
