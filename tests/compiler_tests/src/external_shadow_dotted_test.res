open Mocha
open Test_utils

%%raw(`
globalThis.dottedIndex_finish = {upper: 2}
globalThis.DottedModule = {bar: 42}
globalThis.dottedNs = {
  value: 40,
  read() { return this.value },
  sub: {value: 41},
  "sub.value": 42,
  Box: class { constructor(value) { this.value = value } }
}
`)

@val external read: unit => int = "dottedNs.read"
@val external value: int = "dottedNs.sub.value"
@scope("dottedNs.sub") @val external scoped: int = "value"
@scope("dottedNs") @val external literal: int = "sub.value"
type box = {value: int}
@new external makeBox: int => box = "dottedNs.Box"

// Keep the parameters in scope at the call sites below.
@inline(never)
let call = (dottedNs: int) => read() + dottedNs

@inline(never)
let load = (dottedNs: int) => value + dottedNs

@inline(never)
let loadScoped = (dottedNs: int) => scoped + dottedNs

@inline(never)
let construct = (dottedNs: int) => makeBox(dottedNs).value

// Only the leading global is a path. A property after a scope can contain a dot.
@inline(never)
let loadLiteral = (dottedNs: int) => literal + dottedNs

// The printer must not name the loop bound after the root of the path.
@val external upper: int = "dottedIndex_finish.upper"

let sum = () => {
  let total = ref(0)
  for dottedIndex in 0 to upper {
    total := total.contents + dottedIndex
  }
  total.contents
}

module DottedModule = {
  let bar = 0
}

@val external bar: int = "DottedModule.bar"

describe(__MODULE__, () => {
  test("a synthesized loop bound avoids the global root", () => {
    eq(__LOC__, sum(), 3)
  })
  test("a dotted @val call keeps its receiver when the root is shadowed", () => {
    eq(__LOC__, call(2), 42)
  })
  test("a dotted @val value reads the global root", () => {
    eq(__LOC__, load(1), 42)
  })
  test("a dotted @scope reads the global root", () => {
    eq(__LOC__, loadScoped(1), 42)
  })
  test("a dotted @new constructor reads the global root", () => {
    eq(__LOC__, construct(42), 42)
  })
  test("a property after @scope is a single name", () => {
    eq(__LOC__, loadLiteral(0), 42)
  })
  test("a local module does not capture a dotted @val", () => {
    eq(__LOC__, bar, 42)
  })
})
