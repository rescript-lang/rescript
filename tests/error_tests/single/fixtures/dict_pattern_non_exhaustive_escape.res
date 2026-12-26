let f = (d: dict<int>) =>
  switch d {
  | dict{"a\nb": 1, "\"q\"": 2} => true
  }
