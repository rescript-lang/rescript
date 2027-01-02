// Helpers for inline_twin_test.res. Each one is defined twice with the same
// body: `xI` is @inline, so other modules inline it, and `xN` is
// @inline(never), so they call it. Keep the two bodies identical, apart from
// the I or N suffix of the helpers they call. No helper may update a local
// ref: other modules would then call it instead of inlining it (warning 113).

// [f] runs before the other argument is read, and may assign the variable
// that argument was made from.
@inline
let afterGI = (p: int, o: option<'a>, f) => {
  f()
  switch o {
  | Some(v) => Some((v, p))
  | None => None
  }
}

@inline(never)
let afterGN = (p: int, o: option<'a>, f) => {
  f()
  switch o {
  | Some(v) => Some((v, p))
  | None => None
  }
}

@inline let someI = x => Some(x)
@inline(never) let someN = x => Some(x)

@inline
let mapI = (o, f) =>
  switch o {
  | Some(v) => Some(f(v))
  | None => None
  }

@inline(never)
let mapN = (o, f) =>
  switch o {
  | Some(v) => Some(f(v))
  | None => None
  }

@inline
let getOrI = (o, d) =>
  switch o {
  | Some(v) => v
  | None => d
  }

@inline(never)
let getOrN = (o, d) =>
  switch o {
  | Some(v) => v
  | None => d
  }

@inline
let flatMapI = (o, f) =>
  switch o {
  | Some(v) => f(v)
  | None => None
  }

@inline(never)
let flatMapN = (o, f) =>
  switch o {
  | Some(v) => f(v)
  | None => None
  }

@inline
let filterI = (o, p) =>
  switch o {
  | Some(v) as o if p(v) => o
  | _ => None
  }

@inline(never)
let filterN = (o, p) =>
  switch o {
  | Some(v) as o if p(v) => o
  | _ => None
  }

@inline
let mapOrI = (o, d, f) =>
  switch o {
  | Some(v) => f(v)
  | None => d
  }

@inline(never)
let mapOrN = (o, d, f) =>
  switch o {
  | Some(v) => f(v)
  | None => d
  }

@inline
let orElseI = (o, other) =>
  switch o {
  | Some(_) as o => o
  | None => other
  }

@inline(never)
let orElseN = (o, other) =>
  switch o {
  | Some(_) as o => o
  | None => other
  }

@inline
let isSomeI = o =>
  switch o {
  | Some(_) => true
  | None => false
  }

@inline(never)
let isSomeN = o =>
  switch o {
  | Some(_) => true
  | None => false
  }

@inline let bothI = (a, b, f) => (f(a), f(b))
@inline(never) let bothN = (a, b, f) => (f(a), f(b))

// Reads its parameters in the other order, or not at all.
@inline let subI = (a: int, b: int) => b - a
@inline(never) let subN = (a: int, b: int) => b - a
@inline let sndI = (_a, b) => b
@inline(never) let sndN = (_a, b) => b
