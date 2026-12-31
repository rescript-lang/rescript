// The keys of dict literals and patterns are string constants: their escapes
// are decoded, so they are the keys that Dict.get and JS see.
open Mocha
open Test_utils

let keys = dict{"a\nb": 1, "\"q\"": 2, "\u0041": 3, "\\": 4, "\u{1F600}": 5, "é": 6}

let spread = dict{"x\ty": 0, ...keys, "a\nb": 10}

let match_ = (d: dict<int>) =>
  switch d {
  | dict{"a\nb": n, "\"q\"": 2} => n
  | dict{"\u0041": n} => n * 100
  | dict{"\\": ?None} => -1
  | _ => 0
  }

// These keys look like quoted identifiers, but they are strings, so they keep
// their quotes
let quoted = dict{"\\\"x\"": 1, "x": 2}

let quotedSpread = dict{...quoted, "\\\"y\"": 3}

let proto = dict{"\\\"__proto__\"": {"x": 1}}

let matchQuoted = d =>
  switch d {
  | dict{"\\\"x\"": n} => n
  | _ => 0
  }

let matchProto = d =>
  switch d {
  | dict{"\\\"__proto__\"": _} => true
  | _ => false
  }

describe(__MODULE__, () => {
  test("a literal's keys are decoded", () => {
    eq(__LOC__, keys->Dict.get("a\nb"), Some(1))
    eq(__LOC__, keys->Dict.get("\"q\""), Some(2))
    eq(__LOC__, keys->Dict.get("A"), Some(3))
    eq(__LOC__, keys->Dict.get("\\"), Some(4))
    eq(__LOC__, keys->Dict.get("😀"), Some(5))
    eq(__LOC__, keys->Dict.get("é"), Some(6))
    eq(__LOC__, keys->Dict.keysToArray->Array.map(String.length), [3, 3, 1, 1, 2, 1])
  })
  test("a literal has the keys of Dict.fromArray", () => {
    eq(__LOC__, dict{"a\nb": 1, "\"q\"": 2}, Dict.fromArray([("a\nb", 1), ("\"q\"", 2)]))
  })
  test("the keys around a spread are decoded", () => {
    eq(__LOC__, spread->Dict.get("x\ty"), Some(0))
    eq(__LOC__, spread->Dict.get("a\nb"), Some(10))
    eq(__LOC__, spread->Dict.size, 7)
  })
  test("a pattern's keys are decoded", () => {
    eq(__LOC__, match_(keys), 1)
    eq(__LOC__, match_(Dict.fromArray([("a\nb", 5), ("\"q\"", 2)])), 5)
    eq(__LOC__, match_(Dict.fromArray([("A", 5)])), 500)
    eq(__LOC__, match_(Dict.fromArray([("\\", 5)])), 0)
    eq(__LOC__, match_(dict{}), -1)
  })
  test("a key that looks like a quoted identifier keeps its quotes", () => {
    eq(__LOC__, quoted->Dict.keysToArray, ["\\\"x\"", "x"])
    eq(__LOC__, quoted->Dict.get("\\\"x\""), Some(1))
    eq(__LOC__, quotedSpread->Dict.keysToArray, ["\\\"x\"", "x", "\\\"y\""])
    eq(__LOC__, matchQuoted(quoted), 1)
    eq(__LOC__, matchQuoted(dict{"x": 2}), 0)
  })
  test("such a key doesn't set the prototype", () => {
    eq(__LOC__, proto->Dict.keysToArray, ["\\\"__proto__\""])
    eq(__LOC__, proto->Dict.get("x"), None)
    eq(__LOC__, matchProto(proto), true)
    eq(__LOC__, matchProto(dict{}), false)
  })
})
