open Mocha
open Test_utils

/***
A field renamed to `__proto__` of a recursive value is an own property, as it
is of a record literal. The value is made as an empty object whose fields are
set afterwards, where an assignment, or `Object.assign`, runs the
`__proto__` setter the object inherits from `Object.prototype`.
*/

@inline(never) let id = x => x

@val external hasOwn: ('a, string) => bool = "Object.hasOwn"
@val external getPrototypeOf: 'a => 'b = "Object.getPrototypeOf"
@val external objectPrototype: 'a = "Object.prototype"

type rec intProto = {next: intProto, @as("__proto__") p: int}

// Its fields are variables or constants: they are assigned one by one
let rec constant = {next: constant, p: 1}

// The fields are computed: the record is copied to the empty object
let rec computed = {next: computed, p: id(2)}

type rec objectProto = {self: objectProto, @as("__proto__") q: {"x": int}}

let rec withObject = {self: withObject, q: {"x": 3}}

type rec selfProto = {cyclic: selfProto, @as("__proto__") r: selfProto}

let rec withSelf = {cyclic: withSelf, r: withSelf}

type rec inline = Inline({nextInline: inline, @as("__proto__") pInline: int}) | Empty

let rec inlineConstant = Inline({nextInline: inlineConstant, pInline: 4})

let rec inlineComputed = Inline({nextInline: inlineComputed, pInline: id(5)})

@tag("__proto__")
type rec tagged = First({nextTagged: tagged}) | Second({value: int})

let rec taggedFirst = First({nextTagged: taggedFirst})

type rec optionalProto = {nextOptional: optionalProto, @as("__proto__") pOptional?: int}

// An optional field set to None is left out, as it is of a record literal
let rec optionalNone = {nextOptional: optionalNone, pOptional: ?None}

let isOrdinary = x => getPrototypeOf(x) === objectPrototype

describe(__MODULE__, () => {
  test("a field set from a constant", () => {
    ok(__LOC__, hasOwn(constant, "__proto__"))
    eq(__LOC__, id(constant).p, 1)
    ok(__LOC__, isOrdinary(constant))
    ok(__LOC__, id(constant).next === constant)
  })

  test("a computed field", () => {
    ok(__LOC__, hasOwn(computed, "__proto__"))
    eq(__LOC__, computed.p, 2)
    ok(__LOC__, isOrdinary(computed))
    ok(__LOC__, id(computed).next === computed)
  })

  test("an object field does not become the prototype", () => {
    ok(__LOC__, hasOwn(withObject, "__proto__"))
    eq(__LOC__, withObject.q["x"], 3)
    ok(__LOC__, isOrdinary(withObject))
  })

  test("a field holding the record itself", () => {
    ok(__LOC__, hasOwn(withSelf, "__proto__"))
    ok(__LOC__, id(withSelf).r === withSelf)
    ok(__LOC__, isOrdinary(withSelf))
  })

  test("an inline record", () => {
    switch (id(inlineConstant), inlineComputed) {
    | (Inline({pInline: constant}), Inline({pInline: computed})) =>
      eq(__LOC__, (constant, computed), (4, 5))
    | _ => ok(__LOC__, false)
    }
    ok(__LOC__, hasOwn(inlineConstant, "__proto__"))
    ok(__LOC__, hasOwn(inlineComputed, "__proto__"))
    ok(__LOC__, isOrdinary(inlineConstant))
    ok(__LOC__, isOrdinary(inlineComputed))
  })

  test("a tag named __proto__", () => {
    ok(__LOC__, hasOwn(taggedFirst, "__proto__"))
    ok(__LOC__, isOrdinary(taggedFirst))
    switch id(taggedFirst) {
    | First({nextTagged}) => ok(__LOC__, nextTagged === taggedFirst)
    | Second(_) => ok(__LOC__, false)
    }
  })

  test("an optional field set to None", () => {
    eq(__LOC__, Object.keysToArray(Obj.magic(optionalNone)), ["nextOptional"])
    ok(__LOC__, isOrdinary(optionalNone))
    ok(__LOC__, id(optionalNone).nextOptional === optionalNone)
  })
})
