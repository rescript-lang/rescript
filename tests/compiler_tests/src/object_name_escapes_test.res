// The names of object fields are string constants: their escapes are decoded in
// literals, accesses and types, so they are the properties that JS sees.
open Mocha
open Test_utils

let keysOf: {..} => array<string> = %raw(`o => Object.keys(o)`)

let object = {"a\nb": 1, "\"q\"": 2, "\u0041": 3, "\\": 4, "\u{1F600}": 5, "é": 6}

let fromJs: {"a\nb": int, "\"q\"": int, "A": int} = %raw(`{"a\nb": 1, '"q"': 2, A: 3}`)

type base = {"\x41": int}
type extended = {...base, "a\\b": string}

let extended: extended = {"A": 1, "a\\b": "x"}

// These names look like quoted identifiers, but their quotes belong to them
let quoted = {"\\\"__proto__\"": {"x": 1}, "\\\"y\"": 2}
let settableQuoted: {@set "\\\"__proto__\"": int} = %raw(`{}`)

let settable: {@set "x\ty": int} = %raw(`{"x\ty": 0}`)

@obj external make: (@as("a\nb") ~a: int, ~\"Foo-bar": int, ~\"with space": int) => _ = ""

describe(__MODULE__, () => {
  test("a literal has the decoded names", () => {
    eq(__LOC__, keysOf(object), ["a\nb", "\"q\"", "A", "\\", "😀", "é"])
  })
  test("an object made in JS is read", () => {
    eq(__LOC__, fromJs["a\nb"], 1)
    eq(__LOC__, fromJs["\"q\""], 2)
    eq(__LOC__, fromJs["\u0041"], 3)
  })
  test("two spellings name one field", () => {
    eq(__LOC__, object["a\u000ab"], 1)
    eq(__LOC__, object["A"], 3)
    eq(__LOC__, extended["\u0041"], 1)
    eq(__LOC__, extended["a\x5cb"], "x")
  })
  test("a field is set", () => {
    settable["x\ty"] = 2
    eq(__LOC__, keysOf(settable), ["x\ty"])
    eq(__LOC__, settable["x\ty"], 2)
  })
  test("a name that looks like a quoted identifier keeps its quotes", () => {
    eq(__LOC__, keysOf(quoted), ["\\\"__proto__\"", "\\\"y\""])
    eq(__LOC__, quoted["\\\"__proto__\""]["x"], 1)
    eq(__LOC__, quoted["\\\"y\""], 2)
    settableQuoted["\\\"__proto__\""] = 3
    eq(__LOC__, keysOf(settableQuoted), ["\\\"__proto__\""])
  })
  test("the fields of @obj externals are found by their names", () => {
    let made = make(~a=1, ~\"Foo-bar"=2, ~\"with space"=3)
    eq(__LOC__, made["a\nb"], 1)
    eq(__LOC__, made["Foo-bar"], 2)
    eq(__LOC__, made["with space"], 3)
  })
})
