open Mocha
open Test_utils

// Testing whether a known [Some(e)] is present keeps the effects of [e].
let log: array<string> = []
let say = (s: string) => log->Array.push(s)

let mapped = (d: 'a) =>
  Some(d)
  ->Option.map(v => {
    say("mapped")
    v
  })
  ->Option.isSome

let mappedInt = (d: int) =>
  Some(d)
  ->Option.map(v => {
    say("mappedInt")
    v
  })
  ->Option.isSome

let payload = (d: 'a) =>
  Some({
    say("payload")
    d
  })->Option.isSome

let condition = (d: 'a) =>
  if (
    Some({
      say("condition")
      d
    })->Option.isSome
  ) {
    1
  } else {
    2
  }

// The payload runs in its place among the operands
let three = (a, b, c) => (a, b, c)

let operand = (d: 'a) =>
  three(
    {
      say("a")
      1
    },
    Some({
      say("b")
      d
    })->Option.isSome,
    {
      say("c")
      3
    },
  )

let optionalArg = (~x=?, ()) => x->Option.isSome

let passed = (d: int) =>
  optionalArg(
    ~x={
      say("passed")
      d
    },
    (),
  )

let bound = (d: 'a) => {
  let o = Some({
    say("bound")
    d
  })
  o->Option.isSome
}

let orElse = (d: int) =>
  Some({
    say("orElse")
    d
  })
  ->Option.orElse(None)
  ->Option.isSome

// More payload shapes
let optionalUnit = (~o=?, ()) => o->Option.isSome
let passedUnit = () => optionalUnit(~o=say("unit"), ())

let nested = () =>
  Some(
    Some({
      say("nested")
      1
    }),
  )->Option.isSome

let tuple = () =>
  Some((
    {
      say("tuple")
      1
    },
    2,
  ))->Option.isSome

let array = () =>
  Some([
    {
      say("array")
      1
    },
  ])->Option.isSome

let switched = (d: 'a) => {
  let o = Some({
    say("switched")
    d
  })
  switch o {
  | Some(_) => 1
  | None => 0
  }
}

let mappedNone = (d: 'a) =>
  Some(d)
  ->Option.map(v => {
    say("mappedNone")
    v
  })
  ->Option.isNone

// Without effects, the test still folds to a constant.
let pure = (d: 'a) => Some(d)->Option.isSome
let pureMapped = (d: int) => Some(d)->Option.map(v => v + 1)->Option.isSome
let pureConst = () => Some(1)->Option.isSome
let pureNone = (d: string) => Some(d)->Option.isNone

// The result of [f] and what it logged
let logged = f => {
  let start = Array.length(log)
  let result = f()
  (result, log->Array.slice(~start))
}

describe(__MODULE__, () => {
  test("isSome keeps the effects of a known Some", () => {
    eq(__LOC__, (true, ["mapped"]), logged(() => mapped(1)))
    eq(__LOC__, (true, ["mappedInt"]), logged(() => mappedInt(1)))
    eq(__LOC__, (true, ["payload"]), logged(() => payload(1)))
    eq(__LOC__, (1, ["condition"]), logged(() => condition(1)))
    eq(__LOC__, ((1, true, 3), ["a", "b", "c"]), logged(() => operand(1)))
  })
  test("other presence tests keep the effects of a known Some", () => {
    eq(__LOC__, (true, ["passed"]), logged(() => passed(1)))
    eq(__LOC__, (true, ["bound"]), logged(() => bound(1)))
    eq(__LOC__, (true, ["orElse"]), logged(() => orElse(1)))
    eq(__LOC__, (true, ["unit"]), logged(passedUnit))
    eq(__LOC__, (true, ["nested"]), logged(nested))
    eq(__LOC__, (true, ["tuple"]), logged(tuple))
    eq(__LOC__, (true, ["array"]), logged(array))
  })
  test("switch and isNone keep the effects of a known Some", () => {
    eq(__LOC__, (1, ["switched"]), logged(() => switched(1)))
    eq(__LOC__, (false, ["mappedNone"]), logged(() => mappedNone(1)))
  })
  test("pure payloads", () => {
    eq(__LOC__, true, pure(1))
    eq(__LOC__, true, pureMapped(1))
    eq(__LOC__, true, pureConst())
    eq(__LOC__, false, pureNone("a"))
  })
})
