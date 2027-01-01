external add: (int, int) => int = "%addint"
external sub: (int, int) => int = "%subint"
external ignore: 'a => unit = "%ignore"
@send external push: (array<'a>, 'a) => int = "push"
@send external map: (array<int>, int => int) => array<int> = "map"

let makeValues = (n: int, seed: int) => {
  let values = []
  for i in 0 to sub(n, 1) {
    push(values, add(i, seed))->ignore
  }
  values
}

let capture = (n: int, seed: int) => {
  let fn = x => add(x, seed)
  map(makeValues(n, seed), fn)
}
