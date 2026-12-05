// Inlined by inline_assigned_payload_test.res. [f] assigns the caller's ref
// that an argument was made from: the argument must keep the value the ref
// had before the call.
module type S = {
  let x: string
}

module A = {
  let x = "a"
}

module B = {
  let x = "b"
}

@inline
let nullableAfter = (p: int, o: option<string>, f) => {
  f()
  switch o {
  | Some(v) => (v, p)
  | None => ("none", p)
  }
}

@inline
let fieldAfter = (p: int, t: (string, int), f) => {
  f()
  let (a, _) = t
  (a, p)
}

@inline
let valueAfter = (p: int, a: string, f) => {
  f()
  (a, p)
}
