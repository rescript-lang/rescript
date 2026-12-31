let f = (x: [#"a\nb" | #"\"q\"" | #C]) =>
  switch x {
  | #C => 1
  }
