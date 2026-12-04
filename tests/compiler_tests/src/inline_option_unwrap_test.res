// An inlined function unwraps an option argument without
// Primitive_option.valFromOption when the argument's payload type cannot be
// undefined.
open Mocha
open Test_utils

external magic: 'a => 'b = "%identity"

@inline
let getOr = (opt, default) =>
  switch opt {
  | Some(v) => v
  | None => default
  }

// Unwrapped directly.
let intOr = (opt: option<int>) => getOr(opt, 0)
let stdlibIntOr = (opt: option<int>) => opt->Option.getOr(0)
let mapped = (opt: option<int>) => opt->Option.map(x => x + 1)
// Another module's function, with parameters as the other arguments.
let paramOr = (opt: option<int>, default) => opt->Option.getOr(default)
let paramMapOr = (opt: option<string>, f) => opt->Option.mapOr(0, f)

// A generic wrapper of getOr, inlined too.
let wrapOr = (opt, default) => getOr(opt, default)
let viaWrapper = (opt: option<int>) => wrapOr(opt, 0)

// Type abbreviations of options.
type maybe<'a> = option<'a>
type same<'a> = 'a
let maybeOr = (opt: maybe<int>) => getOr(opt, 0)
let sameOr = (opt: same<option<int>>) => getOr(opt, 0)
let maybeNestedOr = (opt: maybe<option<int>>) => getOr(opt, Some(0))
let sameNestedOr = (opt: same<option<option<int>>>) => getOr(opt, Some(0))

// A variable bound to a conversion from nullable still reads the value.
let nullableInput = (s: Nullable.t<string>) => {
  let opt = s->Nullable.toOption
  (opt->Option.map(x => x ++ "a"), opt->Option.map(x => x ++ "b"))
}

// Unwrapped with valFromOption: the payload can be undefined.
let nestedOr = (opt: option<option<int>>) => getOr(opt, Some(0))
let nullableOr = (opt: option<Nullable.t<int>>) => getOr(opt, Nullable.make(0))
let genericOr = (opt: option<'a>, default) => getOr(opt, default)

// A cast at one call says nothing about the variable elsewhere.
let castOnce = (opt: option<option<int>>) => {
  let unwrapped = getOr((magic(opt): option<int>), 0)
  let inner = switch opt {
  | Some(inner) => inner
  | None => Some(1)
  }
  (unwrapped, inner)
}

// A call that also passes a parameter is inlined while compiling to
// JavaScript. A literal Some argument is still read directly.
let knownSome = (x: int, f) => Some(x)->Option.map(f)->Option.getOr(0)
let knownSomeNested = (x: option<int>, f) => Some(x)->Option.map(f)

describe(__MODULE__, () => {
  test("literal Some with a parameter argument", () => {
    eq(__LOC__, knownSome(2, x => x + 1), 3)
    eq(__LOC__, knownSomeNested(None, o => o == None), Some(true))
    eq(__LOC__, knownSomeNested(Some(1), o => o == None), Some(false))
  })
  test("payload that cannot be undefined", () => {
    eq(__LOC__, intOr(Some(2)), 2)
    eq(__LOC__, intOr(None), 0)
    eq(__LOC__, stdlibIntOr(Some(2)), 2)
    eq(__LOC__, stdlibIntOr(None), 0)
    eq(__LOC__, mapped(Some(2)), Some(3))
    eq(__LOC__, mapped(None), None)
    eq(__LOC__, paramOr(Some(2), 0), 2)
    eq(__LOC__, viaWrapper(Some(2)), 2)
    eq(__LOC__, viaWrapper(None), 0)
    eq(__LOC__, maybeOr(Some(2)), 2)
    eq(__LOC__, sameOr(Some(2)), 2)
    eq(__LOC__, paramOr(None, 1), 1)
    eq(__LOC__, paramMapOr(Some("ab"), String.length), 2)
    eq(__LOC__, paramMapOr(None, String.length), 0)
    eq(__LOC__, nullableInput(Nullable.make("x")), (Some("xa"), Some("xb")))
    eq(__LOC__, nullableInput(Nullable.null), (None, None))
  })
  test("payload that can be undefined", () => {
    eq(__LOC__, nestedOr(Some(None)), None)
    eq(__LOC__, maybeNestedOr(Some(None)), None)
    eq(__LOC__, sameNestedOr(Some(None)), None)
    eq(__LOC__, nestedOr(Some(Some(1))), Some(1))
    eq(__LOC__, nestedOr(None), Some(0))
    eq(__LOC__, nullableOr(Some(Nullable.undefined)), Nullable.undefined)
    eq(__LOC__, genericOr(Some(None), Some(3)), None)
  })
  test("cast at one call", () => {
    let (_, inner) = castOnce(Some(None))
    eq(__LOC__, inner, None)
  })
})
