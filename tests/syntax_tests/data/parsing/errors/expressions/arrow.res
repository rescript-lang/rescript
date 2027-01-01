Object.keys(providers).reduce((elements, providerId] => {
  let x = 1
  let b = 2
  x + b
})

let missingArrowBlock = (x): int {
  x + 1
}

let missingArrowAsync = async (x): int {
  x + 1
}

let missingArrowUnit = (): int {
  1
}

let missingArrowExpr = (x): int x + 1

let missingArrowThin = (x): int -> x + 1

let missingArrowNextLine = (x): int
  x + 1

let missingArrowNextLineParams = (
  x,
  y,
): result<
  int,
  string,
>
  Ok(x + y)

let missingArrowNextLineUnit = async (): int

  // the body
  await foo()

module Nested = {
  let missingArrowNextLine = (x): int
    x + 1
}
