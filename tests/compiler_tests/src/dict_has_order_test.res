// `Dict.has(d, k)` compiles to `k in d`, where JS evaluates the key first.
// ReScript evaluates the dict first, so the dict is bound to a temporary when
// the order can be observed.
open Mocha
open Test_utils

let log: array<string> = []
let eff: (string, 'a) => 'a = %raw(`function (s, v) { log.push(s); return v }`)

let takeLog = () => {
  let entries = log->Array.copy
  log->Array.splice(~start=0, ~remove=log->Array.length, ~insert=[])
  entries
}

// Effects in both operands
let bothEffects = (d: dict<int>, k) => Dict.has(eff("dict", d), eff("key", k))

// The dict's effect changes what the key reads
let current = ref("a")

let keyReadsState = (d: dict<int>) =>
  Dict.has(
    {
      current := "b"
      eff("dict", d)
    },
    current.contents,
  )

// The key's effect changes what the dict reads
let dicts = ref(dict{"a": 1})

let dictReadsState = (other: dict<int>) =>
  Dict.has(
    dicts.contents,
    {
      dicts := other
      eff("key", "a")
    },
  )

// The key is a local that the dict's call assigns
let localKey = (d: dict<int>) => {
  let k = ref("x")
  let results = []
  for i in 0 to 1 {
    let set = () => {
      k := (i == 0 ? "a" : "x")
      d
    }
    results->Array.push(Dict.has(set(), k.contents))
  }
  results
}

// The dict is a local that the key assigns
let localDict = (d: dict<int>, other: dict<int>) => {
  let current = ref(d)
  let results = []
  for i in 0 to 1 {
    let set = () => {
      current := other
      i == 0 ? "a" : "b"
    }
    results->Array.push(Dict.has(current.contents, set()))
  }
  results
}

// The key has statements
let keyStatements = (d: dict<int>) =>
  Dict.has(
    eff("dict", d),
    try eff("key", "a") catch {
    | _ => "b"
    },
  )

// A Dict.has in the key
let nested = (d: dict<int>) =>
  Dict.has(
    eff("dict", d),
    Dict.has(eff("inner dict", d), eff("inner key", "a")) ? eff("key", "a") : "b",
  )

// Shapes where the order cannot be observed compile to `k in d`
let constantKey = (d: dict<int>) => eff("dict", d)->Dict.has("a")
let variableDict = (d: dict<int>) => d->Dict.has(eff("key", "a"))
let variables = (d: dict<int>, k) => d->Dict.has(k)
let constant = (d: dict<int>) => d->Dict.has("a")

describe(__MODULE__, () => {
  test("the dict is evaluated before the key", () => {
    eq(__LOC__, bothEffects(dict{"a": 1}, "a"), true)
    eq(__LOC__, takeLog(), ["dict", "key"])
    eq(__LOC__, bothEffects(dict{"a": 1}, "b"), false)
    eq(__LOC__, takeLog(), ["dict", "key"])
  })
  test("the key is read after the dict's effects", () => {
    current := "a"
    eq(__LOC__, keyReadsState(dict{"b": 1}), true)
    eq(__LOC__, takeLog(), ["dict"])
  })
  test("the dict is read before the key's effects", () => {
    dicts := dict{"a": 1}
    eq(__LOC__, dictReadsState(dict{}), true)
    eq(__LOC__, takeLog(), ["key"])
  })
  test("a local key assigned by the dict", () => {
    eq(__LOC__, localKey(dict{"a": 1}), [true, false])
  })
  test("a local dict assigned by the key", () => {
    eq(__LOC__, localDict(dict{"a": 1}, dict{}), [true, false])
  })
  test("a key with statements", () => {
    eq(__LOC__, keyStatements(dict{"a": 1}), true)
    eq(__LOC__, takeLog(), ["dict", "key"])
  })
  test("a Dict.has in the key", () => {
    eq(__LOC__, nested(dict{"a": 1}), true)
    eq(__LOC__, takeLog(), ["dict", "inner dict", "inner key", "key"])
  })
  test("shapes without an observable order", () => {
    eq(__LOC__, constantKey(dict{"a": 1}), true)
    eq(__LOC__, variableDict(dict{}), false)
    eq(__LOC__, takeLog(), ["dict", "key"])
    eq(__LOC__, variables(dict{"a": 1}, "a"), true)
    eq(__LOC__, constant(dict{}), false)
  })
})
