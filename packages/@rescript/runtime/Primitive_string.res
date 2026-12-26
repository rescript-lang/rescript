let compare = (s1: string, s2: string): int =>
  if s1 == s2 {
    0
  } else if s1 < s2 {
    -1
  } else {
    1
  }

let min = (x: string, y: string): string =>
  if x < y {
    x
  } else {
    y
  }

let max = (x: string, y: string): string =>
  if x > y {
    x
  } else {
    y
  }

external length: string => int = "%string_length"
@send external codePointAt: (string, int) => option<int> = "codePointAt"

let getChar = (s, i) =>
  if i >= length(s) || i < 0 {
    throw(Invalid_argument("index out of bounds"))
  } else {
    s->codePointAt(i)
  }
