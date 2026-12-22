// An inlined function returns a Some without Primitive_option.some when the
// caller's type says the result's payload cannot be undefined.
open Mocha
open Test_utils

external magic: 'a => 'b = "%identity"

// Hides a value from the optimizer.
let hide: 'a => 'a = %raw(`x => x`)

// Returned without wrapping.
let mapNamed = (opt: option<int>, f: int => int) => opt->Option.map(f)
let mapLambda = (opt: option<int>) => opt->Option.map(x => x + 1)

@inline
let positive = (x: int) =>
  if x > 0 {
    Some(x)
  } else {
    None
  }

let localPositive = (x: int) => positive(x)

// Through a switch and a try.
@inline
let classify = (x: int) =>
  switch x {
  | 0 => None
  | 1 => Some("one")
  | _ => Some("many")
  }

let classifyInt = (x: int) => classify(x)

@inline
let checked = (x: int) =>
  try {
    if x < 0 {
      throw(Not_found)
    }
    Some(x * 2)
  } catch {
  | Not_found => None
  }

let checkedInt = (x: int) => checked(x)

// A generic wrapper around Option.map, inlined too.
let wrapMap = (opt, f) => opt->Option.map(f)
let viaWrapper = (opt: option<int>) => wrapMap(opt, x => x * 2)

// Type abbreviations of options.
type maybeInt = option<int>
type maybe<'a> = option<'a>
let mapAbbrev = (opt: option<int>): maybeInt => opt->Option.map(x => x + 1)
let mapGenericAbbrev = (opt: option<int>): maybe<int> => opt->Option.map(x => x + 1)

// Still wrapped: the payload can be undefined.
let mapNested = (opt: option<int>) =>
  opt->Option.map(x =>
    if x > 0 {
      Some(x)
    } else {
      None
    }
  )

let mapNullable = (opt: option<int>) =>
  opt->Option.map(x =>
    if x > 0 {
      Nullable.make(x)
    } else {
      Nullable.undefined
    }
  )

let mapGeneric = (opt: option<int>, f: int => 'a) => opt->Option.map(f)

// A cast of the call's result: the call's own type has a nested payload.
let castResult = (opt: option<int>): option<int> => magic(opt->Option.map((_): option<int> => None))

// A cast of the call to an argument's type: the call's own type has a nested
// payload.
let castArgument = (opt: option<int>) =>
  Option.isSome((magic(opt->Option.map((_): option<int> => None)): option<int>))

// A cast in an argument's type is no call's own type: the cast call keeps
// its wrapping.
let castInBlock = (opt: option<int>) =>
  Option.isSome({
    let y: option<int> = magic(opt->Option.map((_): option<int> => None))
    y
  })

// A cast argument that ends up as the result of an inlined function is not
// rewritten: only the function's own Somes and calls are.
let nestedSome = (a: int): option<option<int>> => Some(a > 0 ? Some(a) : None)
let keep = (o: option<int>, _b: bool): option<int> => o
let keepCast = (a: int) => keep(magic(nestedSome(a)), true)

let keepCastMap = (opt: option<int>): option<int> =>
  keep(magic(opt->Option.map((_): option<int> => None)), true)

let applyCast = (a: int): option<int> => ((o: option<int>) => o)(magic(nestedSome(a)))

// A cast of the called function counts like a cast inside it: the call's
// type comes from the function's type, which the cast changes. Here the
// call `g(a)` has type option<int>, so nestedPositive inlined there returns
// its payload without wrapping, as the same Some written at the call site
// would: at the cast type, a negative number gives None.
@inline
let nestedPositive = (a: int): option<option<int>> => Some(a > 0 ? Some(a) : None)

let callOpt = (g: int => option<int>, a: int) => g(a)
let callCast = (a: int) => callOpt(magic(nestedPositive), a)

// Called at their real type, so that the call itself is not marked.
let keepCastNested: int => option<option<int>> = magic(keepCast)
let keepCastMapNested: option<int> => option<option<int>> = magic(keepCastMap)
let applyCastNested: int => option<option<int>> = magic(applyCast)

// The mark on a call doesn't block other optimizations: each of these
// compiles without a temporary.
// A forwarding function's arguments go straight into its call.
let forward = (g, o: option<int>, d: int): option<int> => g(o, d)
let useForward = (g, next: unit => option<int>, count: unit => int) => forward(g, next(), count())

// `let x = e; f(x)` becomes `f(e)`.
let bindThenCall = (f: int => option<int>, count: unit => int) => {
  let x = count()
  f(x)
}

// A binding whose value is `let p = (a, b); f(p)` keeps the tuple in the call.
let residueTuple = (f: ((int, int)) => option<int>, a: int, b: int) => {
  let v = {
    let p = (a, b)
    f(p)
  }
  (v, v)
}

// Recursive functions stay loops.
let rec find = (xs: list<int>, p) =>
  switch xs {
  | list{} => None
  | list{x, ...rest} => p(x) ? Some(x) : find(rest, p)
  }

let rec countTo = (n: int, limit: int): option<int> => n >= limit ? Some(n) : countTo(n + 1, limit)
let findPositive = (xs: list<int>) => find(xs, x => x > 0)

describe(__MODULE__, () => {
  test("payload that cannot be undefined", () => {
    eq(__LOC__, mapNamed(Some(2), x => x * 3), Some(6))
    eq(__LOC__, mapNamed(None, x => x * 3), None)
    eq(__LOC__, mapLambda(Some(2)), Some(3))
    eq(__LOC__, mapLambda(None), None)
    eq(__LOC__, localPositive(2), Some(2))
    eq(__LOC__, localPositive(-2), None)
    eq(__LOC__, classifyInt(0), None)
    eq(__LOC__, classifyInt(1), Some("one"))
    eq(__LOC__, classifyInt(5), Some("many"))
    eq(__LOC__, checkedInt(3), Some(6))
    eq(__LOC__, checkedInt(-3), None)
    eq(__LOC__, viaWrapper(Some(2)), Some(4))
    eq(__LOC__, viaWrapper(None), None)
    eq(__LOC__, mapAbbrev(Some(2)), Some(3))
    eq(__LOC__, mapGenericAbbrev(Some(2)), Some(3))
    eq(__LOC__, mapGenericAbbrev(None), None)
  })
  test("payload that can be undefined", () => {
    eq(__LOC__, mapNested(Some(2)), Some(Some(2)))
    eq(__LOC__, mapNested(Some(-2)), Some(None))
    eq(__LOC__, mapNested(None), None)
    eq(
      __LOC__,
      switch mapNested(Some(-2)) {
      | Some(None) => "Some(None)"
      | Some(Some(_)) => "Some(Some)"
      | None => "None"
      },
      "Some(None)",
    )
    eq(__LOC__, mapNullable(Some(-2))->Option.isSome, true)
    eq(__LOC__, mapNullable(Some(2)), Some(Nullable.make(2)))
    eq(__LOC__, mapGeneric(Some(1), _ => None)->Option.isSome, true)
  })
  test("casts", () => {
    eq(__LOC__, castResult(Some(1))->Option.isSome, true)
    eq(__LOC__, castResult(None), None)
    eq(__LOC__, castArgument(Some(1)), true)
    eq(__LOC__, castArgument(None), false)
    eq(__LOC__, castInBlock(hide(Some(1))), true)
    eq(__LOC__, castInBlock(hide(None)), false)
    eq(__LOC__, keepCastNested(hide(-1)), Some(None))
    eq(__LOC__, keepCastNested(hide(1)), Some(Some(1)))
    eq(__LOC__, keepCastMapNested(hide(Some(1))), Some(None))
    eq(__LOC__, keepCastMapNested(hide(None)), None)
    eq(__LOC__, applyCastNested(hide(-1)), Some(None))
    eq(__LOC__, applyCastNested(hide(1)), Some(Some(1)))
    eq(__LOC__, keepCast(hide(-1))->Option.isSome, true)
    eq(__LOC__, applyCast(hide(-1))->Option.isSome, true)
    eq(__LOC__, callCast(hide(1)), Some(1))
    eq(__LOC__, callCast(hide(-1)), None)
  })
  test("other optimizations", () => {
    let sum = (o, d) => o->Option.map(x => x + d)
    eq(__LOC__, useForward(sum, () => Some(1), () => 2), Some(3))
    eq(__LOC__, bindThenCall(x => Some(x * 2), () => 4), Some(8))
    eq(__LOC__, residueTuple(((a, b)) => Some(a - b), 5, 3), (Some(2), Some(2)))
  })
  test("recursive functions", () => {
    let long = List.make(~length=100_000, 0)
    eq(__LOC__, findPositive(long), None)
    eq(__LOC__, findPositive(list{0, 0, 3}), Some(3))
    eq(__LOC__, countTo(0, 100_000), Some(100_000))
  })
})
