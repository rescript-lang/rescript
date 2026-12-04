// Inlined by inline_assigned_payload_test.res. Each function is stored
// optimized, so [s] is a variable the loop assigns: the payload [o] or the
// field of [t] must keep the value [s] had before the loop.
@inline
let someBeforeAssign = (n: int, q: 'a, q2: 'a) => {
  let s = ref(q)
  let o = Some(s.contents)
  for _ in 0 to n {
    s := q2
  }
  switch o {
  | Some(v) => Some((v, s.contents))
  | None => None
  }
}

@inline
let tupleBeforeAssign = (n: int, q: 'a, q2: 'a) => {
  let s = ref(q)
  let t = (s.contents, 1)
  for _ in 0 to n {
    s := q2
  }
  let (a, _) = t
  (a, s.contents)
}

@inline
let nullableBeforeAssign = (n: int, q: Nullable.t<string>, q2: Nullable.t<string>) => {
  let s = ref(q)
  let o = Nullable.toOption(s.contents)
  for _ in 0 to n {
    s := q2
  }
  switch o {
  | Some(v) => v
  | None => "none"
  }
}
