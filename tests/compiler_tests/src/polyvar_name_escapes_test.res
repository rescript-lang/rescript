// The names of polymorphic variants are string constants: their escapes are
// decoded in values, patterns and types, so they are the strings that JS sees.
open Mocha
open Test_utils

let newline: [#"a\nb"] = #"a\nb"

let fromJs: array<
  [#"a\nb" | #"\"q\"" | #A | #"\\" | #"😀"],
> = %raw(`["a\nb", '"q"', "A", "\\\\", "😀"]`)

let index = value =>
  switch value {
  | #"a\nb" => 0
  | #"\"q\"" => 1
  | #"\u0041" => 2
  | #"\\" => 3
  | #"\u{1F600}" => 4
  }

let payload = value =>
  switch value {
  | #"x\ty"(n) => n
  | #"\"q\""(a, b) => a + b
  }

type variant = | @as("a\nb") Newline | @as("c") C

@module("node:util")
external format: @string [#"a\nb" | @as("%s\t") #"\"q\""] => string = "format"

describe(__MODULE__, () => {
  test("a value is the decoded name", () => {
    eq(__LOC__, newline :> string, "a\nb")
  })
  test("a value made in JS is matched", () => {
    eq(__LOC__, fromJs->Array.map(index), [0, 1, 2, 3, 4])
  })
  test("a payload is matched", () => {
    eq(__LOC__, payload(#"x\ty"(1)), 1)
    eq(__LOC__, payload(#"\"q\""(1, 2)), 3)
    eq(__LOC__, payload(%raw(`{NAME: "x\ty", VAL: 4}`)), 4)
  })
  test("two spellings are one name", () => {
    let a: [#A] = #"\u0041"
    let quoted: [#Foo] = #Foo
    let one: [#1] = #"\x31"
    eq(__LOC__, a, #A)
    eq(__LOC__, quoted, #Foo)
    eq(__LOC__, one, #1)
  })
  test("a name is coerced to a variant with the same @as", () => {
    eq(__LOC__, newline :> variant, Newline)
  })
  test("an external gets the decoded name", () => {
    eq(__LOC__, format(#"a\nb"), "a\nb")
    eq(__LOC__, format(#"\"q\""), "%s\t")
  })
})
