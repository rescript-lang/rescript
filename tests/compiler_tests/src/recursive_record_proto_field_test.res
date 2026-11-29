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

@tag("__proto__")
type rec taggedCtor = Pair(taggedCtor, int) | Stop

let rec taggedPair = Pair(taggedPair, id(6))

type ext = ..
type ext += Ext({nextExt: ext, @as("__proto__") pExt: int})

let rec extValue = Ext({nextExt: extValue, pExt: id(7)})

@unboxed
type rec untaggedProto =
  | UProto({nextU: untaggedProto, @as("__proto__") pU: int})
  | UStr(string)

let rec untaggedWithProto = UProto({nextU: untaggedWithProto, pU: id(8)})

@unboxed
type rec untaggedPlain =
  | UPlain({nextP: untaggedPlain, value: int})
  | PStr(string)

let rec untaggedWithoutProto = UPlain({nextP: untaggedWithoutProto, value: id(9)})

type rec arrayOptional = {@as("0") nextArr: arrayOptional, @as("1") valueArr?: int}

let rec arrayOptionalNone = {nextArr: arrayOptionalNone, valueArr: ?None}

let rec arrayOptionalComputed = {nextArr: arrayOptionalComputed, valueArr: ?Some(id(10))}

type rec arrayLeadingOptional = {@as("0") firstArr?: int, @as("1") restArr: arrayLeadingOptional}

let rec arrayLeadingNone = {firstArr: ?None, restArr: arrayLeadingNone}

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

  test("a constructor with a tag named __proto__", () => {
    ok(__LOC__, hasOwn(taggedPair, "__proto__"))
    ok(__LOC__, isOrdinary(taggedPair))
    switch id(taggedPair) {
    | Pair(next, v) =>
      ok(__LOC__, next === taggedPair)
      eq(__LOC__, v, 6)
    | Stop => ok(__LOC__, false)
    }
  })

  test("an extension inline record", () => {
    ok(__LOC__, hasOwn(extValue, "__proto__"))
    ok(__LOC__, isOrdinary(extValue))
    switch id(extValue) {
    | Ext({nextExt, pExt}) =>
      ok(__LOC__, nextExt === extValue)
      eq(__LOC__, pExt, 7)
    | _ => ok(__LOC__, false)
    }
  })

  test("untagged inline records", () => {
    ok(__LOC__, hasOwn(untaggedWithProto, "__proto__"))
    ok(__LOC__, isOrdinary(untaggedWithProto))
    switch id(untaggedWithProto) {
    | UProto({nextU, pU}) =>
      ok(__LOC__, nextU === untaggedWithProto)
      eq(__LOC__, pU, 8)
    | UStr(_) => ok(__LOC__, false)
    }
    ok(__LOC__, !hasOwn(untaggedWithoutProto, "__proto__"))
    ok(__LOC__, isOrdinary(untaggedWithoutProto))
    switch id(untaggedWithoutProto) {
    | UPlain({nextP, value}) =>
      ok(__LOC__, nextP === untaggedWithoutProto)
      eq(__LOC__, value, 9)
    | PStr(_) => ok(__LOC__, false)
    }
  })

  test("array-backed recursive records keep optional None slots", () => {
    let arr: array<unknown> = Obj.magic(arrayOptionalNone)
    eq(__LOC__, Array.length(arr), 2)
    ok(__LOC__, hasOwn(arrayOptionalNone, "0"))
    ok(__LOC__, hasOwn(arrayOptionalNone, "1"))
    ok(__LOC__, id(arrayOptionalNone).nextArr === arrayOptionalNone)
    eq(__LOC__, id(arrayOptionalNone).valueArr, None)

    let leading: array<unknown> = Obj.magic(arrayLeadingNone)
    eq(__LOC__, Array.length(leading), 2)
    ok(__LOC__, hasOwn(arrayLeadingNone, "0"))
    ok(__LOC__, hasOwn(arrayLeadingNone, "1"))
    eq(__LOC__, id(arrayLeadingNone).firstArr, None)
    ok(__LOC__, id(arrayLeadingNone).restArr === arrayLeadingNone)

    ok(__LOC__, id(arrayOptionalComputed).nextArr === arrayOptionalComputed)
    eq(__LOC__, id(arrayOptionalComputed).valueArr, Some(10))
  })
})
