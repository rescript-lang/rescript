open Mocha
open Test_utils

// A helper inlined at a call whose argument is [Some(x)], with [x] not an
// option, reads [x] directly: no Primitive_option.valFromOption call in the
// output.
let calls = ref(0)

let next = () => {
  calls := calls.contents + 1
  calls.contents
}

let mapOnce = () => Some(next())->Option.map(x => x + 1)->Option.getOr(0)

let mapTwice = () => Some(next())->Option.map(x => x + 1)->Option.map(x => x * 2)->Option.getOr(0)

// A payload known once the helper is inlined is folded.
let fortyOne = () => 41

let folded = () => Some(fortyOne())->Option.map(x => x + 1)->Option.getOr(0)

// So is the payload of a Some bound to a variable here.
let foldedSwitch = () => {
  let o = Some(fortyOne())
  switch o {
  | Some(x) => x + 1
  | None => 0
  }
}

// A helper written here reads the payload directly too.
@inline
let mapOr = (o, f, d) =>
  switch o {
  | Some(x) => f(x)
  | None => d
  }

let own = () => mapOr(Some(next()), x => x + 1, 0)

// A switch on a variable bound to Some(x) reads the variable, with no alias.
let switched = w => {
  let o = Some(next() + w)
  switch o {
  | Some(x) => x + x
  | None => 0
  }
}

@unboxed type u = A(int) | B(string)

let unboxed = () => Some(A(next()))->Option.map(x => x)->Option.isSome

// A payload that is an option keeps the runtime calls.
let nextOpt = () => {
  calls := calls.contents + 1
  calls.contents > 1 ? Some(calls.contents) : None
}

let nested = () => Some(nextOpt())->Option.flatMap(x => x)->Option.getOr(-1)

// So does a payload that can be undefined.
let nextNullable = (): Nullable.t<int> => {
  calls := calls.contents + 1
  Nullable.undefined
}

let nullable = () => Some(nextNullable())->Option.map(x => x)->Option.isSome

// A variable bound to Some(x) and read as a nested option: the value is x
// itself, which stands for Some(Some(x)) too.
let cast = () => {
  let o = Some(next())
  let nested: option<option<int>> = Obj.magic(o)
  switch nested {
  | Some(Some(x)) => x
  | Some(None) => -1
  | None => -2
  }
}

let poly = (type a, x: a) => Some(x)->Option.map(y => [y])->Option.getOr([])

describe(__MODULE__, () => {
  test("payload is not an option", () => {
    calls := 0
    eq(__LOC__, 2, mapOnce())
    eq(__LOC__, 6, mapTwice())
    eq(__LOC__, true, unboxed())
    eq(__LOC__, 3, calls.contents)
    eq(__LOC__, 42, folded())
    eq(__LOC__, 42, foldedSwitch())
    eq(__LOC__, 10, switched(1))
    eq(__LOC__, 6, own())
    eq(__LOC__, 6, cast())
    eq(__LOC__, 6, calls.contents)
  })
  test("payload is an option", () => {
    calls := 0
    eq(__LOC__, -1, nested())
    eq(__LOC__, 2, nested())
    eq(__LOC__, 2, calls.contents)
  })
  test("payload can be undefined", () => {
    eq(__LOC__, true, nullable())
  })
  test("polymorphic payload", () => {
    eq(__LOC__, [1], poly(1))
    eq(__LOC__, [None], poly((None: option<int>)))
    eq(__LOC__, [Some(None)], poly((Some(None): option<option<int>>)))
  })
})
