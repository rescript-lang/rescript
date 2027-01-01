// A quoted identifier that starts with an uppercase letter keeps its quotes in
// the syntax tree. The property it names doesn't have them, while a name from a
// string is taken as it is, even if it looks like a quoted identifier.
open Mocha
open Test_utils

type record = {
  \"Foo-bar": int,
  mutable \"Mut": int,
  \"Opt"?: int,
  @as("\\\"As\"") renamed: int,
}

let record = {\"Foo-bar": 1, \"Mut": 2, renamed: 3}

let read = r => (r.\"Foo-bar", r.\"Mut", r.\"Opt", r.renamed)

let update = (r, x) => {...r, \"Foo-bar": x, \"Opt": x}

type source = {\"Foo-bar": int, \"Kept": int}
type rest = {\"Kept": int}

let split = ({\"Foo-bar": foo, ...rest as rest}: source) => (foo, rest)

type inlined = Inlined({\"Foo-bar": int}) | Other({\"Other": int})

let readInlined = x =>
  switch x {
  | Inlined({\"Foo-bar": n}) => n
  | Other({\"Other": n}) => -n
  }

exception Failed({\"Foo-bar": int})

let readException = e =>
  switch e {
  | Failed({\"Foo-bar": n}) => n
  | _ => 0
  }

@obj
external make: (~\"Foo-bar": int, ~\"Opt": int=?, @as("\\\"As\"") ~renamed: int) => _ = ""

let made = opt => make(~\"Foo-bar"=1, ~\"Opt"=?opt, ~renamed=2)

let keys: 'a => array<string> = %raw(`x => Object.keys(x)`)

let property: ('a, string) => int = %raw(`(x, name) => x[name]`)

describe(__MODULE__, () => {
  test("the fields of a record", () => {
    eq(__LOC__, keys(record), ["Foo-bar", "Mut", "\\\"As\""])
    eq(__LOC__, read(record), (1, 2, None, 3))
    eq(__LOC__, read(update(record, 4)), (4, 2, Some(4), 3))
    let copy = {...record, renamed: 5}
    copy.\"Mut" = 6
    eq(__LOC__, keys(copy), ["Foo-bar", "Mut", "\\\"As\""])
    eq(__LOC__, read(copy), (1, 6, None, 5))
  })
  test("a record rest", () => {
    let (foo, rest) = split({\"Foo-bar": 1, \"Kept": 2})
    eq(__LOC__, foo, 1)
    eq(__LOC__, keys(rest), ["Kept"])
  })
  test("the fields of an inline record", () => {
    eq(__LOC__, property(Inlined({\"Foo-bar": 1}), "Foo-bar"), 1)
    eq(__LOC__, readInlined(Inlined({\"Foo-bar": 1})), 1)
    eq(__LOC__, readInlined(Other({\"Other": 1})), -1)
  })
  test("the fields of an exception", () => {
    eq(__LOC__, property(Failed({\"Foo-bar": 1}), "Foo-bar"), 1)
    eq(__LOC__, readException(Failed({\"Foo-bar": 1})), 1)
  })
  test("the labels of an @obj external", () => {
    eq(__LOC__, keys(made(None)), ["Foo-bar", "\\\"As\""])
    eq(__LOC__, property(made(Some(3)), "Opt"), 3)
    eq(__LOC__, property(made(None), "\\\"As\""), 2)
  })
})
