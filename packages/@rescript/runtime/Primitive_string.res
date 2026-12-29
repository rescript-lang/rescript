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
