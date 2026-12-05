// Inlined by inline_late_alias_test.res. Each call there passes a parameter of
// the caller.
@inline(never) let id = x => x

let c = id(3)

@inline
let apply = (x, f) => f(x)

@inline
let apply2 = (p: int, v, g) => g(v, p)

@inline
let unwrapG = (x: int, o: option<'a>) =>
  switch o {
  | Some(v) => Some((v, x))
  | None => None
  }

// [f] may assign the variable the option or the tuple was made from.
@inline
let weird = (p: int, o: option<int>, f) => {
  f()
  switch o {
  | Some(v) => v + p
  | None => p
  }
}

@inline
let weirdT = (p: int, t: (int, int), f) => {
  f()
  let (a, _) = t
  a + p
}

@inline
let weirdG = (p: int, o: option<'a>, f) => {
  f()
  switch o {
  | Some(v) => Some((v, p))
  | None => None
  }
}
