// Every spread here has all its fields overridden, which warning 23 reports.
// The warning stays on, but not as an error, since that spread is under test.
@@config({flags: ["-bs-jsx", "4", "-warn-error", "-23"]})

open Mocha
open Test_utils

type point = {x: int, y: int}
type options = {width?: int, height: int}
type polymorphic<'a> = {compare: option<('a, 'a) => int>, first: option<'a>}
type rec recursive = {self: unit => recursive, value: int}
type callback = {run: unit => int}
type rec node = {next: node, value: int}
type rec tree = {left: tree, right: tree, value: int}
type counter = {start: int, step: unit => int}
type rec branch = {lower: option<branch>, upper: option<branch>, weight: int}
type rec link = {next: option<link>, back: unit => link, weight: int}

type rec shape = Shape(shapeRecord) | NoShape
and shapeRecord = {around: shape, size: int}

module Component = {
  @react.component
  let make = (~a: int, ~b: int=2) => React.int(a + b)
}

@inline(never)
let id = x => x

let calls = []

@inline(never)
let logged = (name, value) => {
  calls->Array.push(name)
  value
}

let takeCalls = () => {
  let taken = calls->Array.copy
  calls->Array.splice(~start=0, ~remove=calls->Array.length, ~insert=[])
  taken
}

// The source doesn't stop the record from being polymorphic
let polymorphic = {
  ...logged("polymorphic", id({compare: None, first: Some(1)})),
  compare: None,
  first: None,
}

let strings: polymorphic<string> = polymorphic
let ints: polymorphic<int> = polymorphic

let rec base = {self: () => base, value: 0}

let rec recursive = {
  ...logged("recursive", id(base)),
  self: () => recursive,
  value: 2,
}

let rec selfSpread = {...selfSpread, self: () => selfSpread, value: 3}

let rec singleCallback = {...singleCallback, run: () => 4}

let makeNode = value => {
  let rec node = {next: node, value}
  node
}

// The record still refers to itself once its source has been evaluated
let rec cycle = {...logged("cycle", makeNode(0)), next: cycle, value: 7}

let rec letCycle = {
  let value = logged("letCycle", id(8))
  {...logged("letCycleSource", makeNode(0)), next: letCycle, value}
}

// The same holds for a record built at the end of a sequence
let rec sequenceCycle = {
  ignore(logged("sequenceCycle", ()))
  {next: sequenceCycle, value: 9}
}

// A recursive helper of the source is hoisted out of it, which leaves the
// record after a recursive let
let rec letRecCycle = {
  ...{
    let rec retry = attempts =>
      attempts > 0 ? retry(attempts - 1) : logged("letRecCycle", makeNode(0))
    retry(id(2))
  },
  next: letRecCycle,
  value: 12,
}

// The same holds for a record local to a function
let localLetRecCycle = value => {
  let rec node = {
    ...{
      let rec retry = attempts => attempts > 0 ? retry(attempts - 1) : makeNode(0)
      retry(id(2))
    },
    next: node,
    value,
  }
  node
}

// A source that reads the record while it is built sees the record, even
// though none of the record's own fields reads it
let rec leaf = {left: leaf, right: leaf, value: 0}

let rec prefixRead = {
  ...{
    let rec source = {left: source, right: prefixRead, value: logged("prefixRead", id(14))}
    source
  },
  left: leaf,
  right: leaf,
  value: 14,
}

// The same holds for a record local to a function
let localPrefixRead = value => {
  let rec tree = {
    ...{
      let rec source = {left: source, right: tree, value}
      source
    },
    left: leaf,
    right: leaf,
    value,
  }
  tree
}

// The same holds when the record's fields are all constants, so that the
// record is a constant
let rec constantPrefixRead = {
  ...{
    let rec source = {
      lower: Some(source),
      upper: Some(constantPrefixRead),
      weight: logged("constantPrefixRead", id(16)),
    }
    source
  },
  lower: None,
  upper: None,
  weight: 16,
}

// The same holds for a record local to a function
let localConstantPrefixRead = value => {
  let rec branch = {
    ...{
      let rec source = {lower: Some(source), upper: Some(branch), weight: value}
      source
    },
    lower: None,
    upper: None,
    weight: 17,
  }
  branch
}

// A binding of the group that a source reads while it is built is declared
// before that read, even one that could be declared where it is built
let rec sourceReadsLater = {
  ...{
    let rec source = {
      next: Some(later),
      back: () => source,
      weight: logged("sourceReadsLater", id(19)),
    }
    source
  },
  next: None,
  back: () => sourceReadsLater,
  weight: 19,
}
and later = {next: None, back: () => sourceReadsLater, weight: 20}

// The same holds for a record local to a function
let localSourceReadsLater = weight => {
  let rec link = {
    ...{
      let rec source = {next: Some(later), back: () => source, weight}
      source
    },
    next: None,
    back: () => link,
    weight,
  }
  and later = {next: None, back: () => link, weight: weight + 1}
  link
}

// A later binding built by a shallow-copy partial spread (record with an
// optional field) is also declared as a dummy before an earlier source reads it
type rec optLink = {
  optNext: option<optLink>,
  optBack: unit => optLink,
  optWeight?: int,
}

let rec baseOptLink = {optNext: None, optBack: () => baseOptLink, optWeight: 25}

let rec sourceReadsLaterCopy = {
  ...{
    let rec source = {
      optNext: Some(laterCopy),
      optBack: () => source,
      optWeight: logged("sourceReadsLaterCopy", id(26)),
    }
    source
  },
  optNext: None,
  optBack: () => sourceReadsLaterCopy,
  optWeight: 26,
}
and laterCopy = {...baseOptLink, optBack: () => sourceReadsLaterCopy}

let localSourceReadsLaterCopy = weight => {
  let rec link = {
    ...{
      let rec source = {optNext: Some(later), optBack: () => source, optWeight: weight}
      source
    },
    optNext: None,
    optBack: () => link,
    optWeight: weight,
  }
  and later = {...baseOptLink, optBack: () => link}
  (link, later)
}

// A non-nesting Some wrapper around a recursive record with a prefix read
let rec optionalPrefixRead = Some({
  ...{
    let rec source = {
      lower: Some(source),
      upper: optionalPrefixRead,
      weight: logged("optionalPrefixRead", id(27)),
    }
    source
  },
  lower: None,
  upper: None,
  weight: 27,
})

let localOptionalPrefixRead = weight => {
  let rec node = Some({
    ...{
      let rec source = {lower: Some(source), upper: node, weight}
      source
    },
    lower: None,
    upper: None,
    weight: weight + 1,
  })
  node
}

// A nesting-capable Some(Some(...)) wrapper around a recursive record with a
// prefix read (both constant and non-constant final blocks, and a Pduprecord copy)
type rec nestedOpt = {
  nestedLeft: option<nestedOpt>,
  nestedRight: option<option<nestedOpt>>,
  nestedWeight: int,
}

let rec nestedOptionalPrefixRead = Some(
  Some({
    ...{
      let rec source = {
        nestedLeft: Some(source),
        nestedRight: nestedOptionalPrefixRead,
        nestedWeight: logged("nestedOptionalPrefixRead", id(31)),
      }
      source
    },
    nestedLeft: None,
    nestedRight: None,
    nestedWeight: 31,
  }),
)

let localNestedOptionalPrefixRead = weight => {
  let rec node = Some(
    Some({
      ...{
        let rec source = {nestedLeft: Some(source), nestedRight: node, nestedWeight: weight}
        source
      },
      nestedLeft: None,
      nestedRight: None,
      nestedWeight: weight + 1,
    }),
  )
  node
}

type rec nestedOptLink = {
  nestedOptNext: option<option<nestedOptLink>>,
  nestedOptBack: unit => nestedOptLink,
  nestedOptWeight?: int,
}

let rec baseNestedOptLink = {
  nestedOptNext: None,
  nestedOptBack: () => baseNestedOptLink,
  nestedOptWeight: 32,
}

let rec nestedSourceReadsLaterCopy = {
  ...{
    let rec source = {
      nestedOptNext: nestedLaterCopy,
      nestedOptBack: () => source,
      nestedOptWeight: logged("nestedSourceReadsLaterCopy", id(33)),
    }
    source
  },
  nestedOptNext: None,
  nestedOptBack: () => nestedSourceReadsLaterCopy,
  nestedOptWeight: 33,
}
and nestedLaterCopy = Some(
  Some({...baseNestedOptLink, nestedOptBack: () => nestedSourceReadsLaterCopy}),
)

// Each record of a mutually recursive group evaluates its own source
let makeLink = weight => {
  let rec link = {next: None, back: () => link, weight}
  link
}

let rec mutualFirst = {
  ...logged("mutualFirst", makeLink(0)),
  next: Some(mutualSecond),
  back: () => mutualSecond,
  weight: 22,
}
and mutualSecond = {
  ...logged("mutualSecond", makeLink(0)),
  next: Some(mutualFirst),
  back: () => mutualFirst,
  weight: 23,
}

// The same holds for a record inside a variant
let rec wrapped = Shape({
  ...logged("wrapped", id({around: NoShape, size: 0})),
  around: wrapped,
  size: 24,
})

let isWrapped = shape =>
  switch shape {
  | Shape({around}) => around === shape
  | NoShape => false
  }

// A record of a recursive group whose fields read none of the group's bindings
// when it is built is declared directly, after the expressions before it
let rec nextCount = () => counter.start + 1
and counter = {
  ignore(logged("counter", ()))
  {start: logged("counterStart", id(10)), step: () => nextCount()}
}

let moduleCalls = takeCalls()

// The source is evaluated, so the module it comes from stays imported when it
// has side effects, even though its value is not needed
let fromOtherModule = {...Record_spread_source_effect_dep.base, x: 5, y: 6}

let overridePure = (source: point) => {...source, x: 1, y: logged("y", 2)}

let overrideJsxPure = props => <Component {...props} a=1 b=2 />

describe(__MODULE__, () => {
  test("a source whose fields are all overridden runs first", () => {
    let point = {...logged("source", {x: 0, y: 0}), x: logged("x", id(1)), y: logged("y", id(2))}
    eq(__LOC__, takeCalls(), ["source", "x", "y"])
    eq(__LOC__, point, {x: 1, y: 2})
  })

  test("a source of a record with optional fields runs", () => {
    let options = {...logged("source", {height: 0}), width: 1, height: 2}
    eq(__LOC__, takeCalls(), ["source"])
    eq(__LOC__, options, {width: 1, height: 2})
    // A copy of the source would have `height` first
    eq(__LOC__, JSON.stringifyAny(options), Some(`{"width":1,"height":2}`))
  })

  test("a source that raises stops the record from being built", () => {
    let result = try {
      let point = {...logged("source", JsError.throwWithMessage("source")), x: 1, y: 2}
      point.x
    } catch {
    | JsExn(_) => -1
    }
    eq(__LOC__, result, -1)
  })

  test("the source of a JSX element's props runs", () => {
    let element = <Component {...logged("props", {Component.a: 0})} a=1 b=2 />
    eq(__LOC__, takeCalls(), ["props"])
    ignore(element)
  })

  test("sources of module-level and recursive records run", () => {
    eq(
      __LOC__,
      moduleCalls,
      [
        "polymorphic",
        "recursive",
        "cycle",
        "letCycle",
        "letCycleSource",
        "sequenceCycle",
        "letRecCycle",
        "prefixRead",
        "constantPrefixRead",
        "sourceReadsLater",
        "sourceReadsLaterCopy",
        "optionalPrefixRead",
        "nestedOptionalPrefixRead",
        "nestedSourceReadsLaterCopy",
        "mutualFirst",
        "mutualSecond",
        "wrapped",
        "counter",
        "counterStart",
      ],
    )
    eq(__LOC__, strings.first, None)
    eq(__LOC__, ints.first, None)
    eq(__LOC__, recursive.self().value, 2)
    eq(__LOC__, selfSpread.self().value, 3)
    eq(__LOC__, singleCallback.run(), 4)
    eq(__LOC__, cycle.next === cycle, true)
    eq(__LOC__, cycle.next.value, 7)
    eq(__LOC__, letCycle.next === letCycle, true)
    eq(__LOC__, letCycle.next.value, 8)
    eq(__LOC__, sequenceCycle.next === sequenceCycle, true)
    eq(__LOC__, sequenceCycle.next.value, 9)
    eq(__LOC__, letRecCycle.next === letRecCycle, true)
    eq(__LOC__, letRecCycle.next.value, 12)
    let local = localLetRecCycle(13)
    eq(__LOC__, local.next === local, true)
    eq(__LOC__, local.next.value, 13)
    let localPrefix = localPrefixRead(15)
    eq(__LOC__, prefixRead.left === leaf, true)
    eq(__LOC__, prefixRead.value, 14)
    eq(__LOC__, localPrefix.value, 15)
    eq(__LOC__, constantPrefixRead, {lower: None, upper: None, weight: 16})
    eq(__LOC__, localConstantPrefixRead(18), {lower: None, upper: None, weight: 17})
    eq(__LOC__, sourceReadsLater.weight, 19)
    eq(__LOC__, later.back() === sourceReadsLater, true)
    let localLink = localSourceReadsLater(21)
    eq(__LOC__, localLink.weight, 21)
    eq(__LOC__, localLink.back() === localLink, true)
    eq(__LOC__, sourceReadsLaterCopy.optWeight, Some(26))
    eq(__LOC__, laterCopy.optBack() === sourceReadsLaterCopy, true)
    eq(__LOC__, laterCopy.optWeight, Some(25))
    let (localCopyLink, localLaterCopy) = localSourceReadsLaterCopy(28)
    eq(__LOC__, localCopyLink.optWeight, Some(28))
    eq(__LOC__, localLaterCopy.optBack() === localCopyLink, true)
    eq(__LOC__, localLaterCopy.optWeight, Some(25))
    eq(__LOC__, optionalPrefixRead, Some({lower: None, upper: None, weight: 27}))
    eq(__LOC__, localOptionalPrefixRead(29), Some({lower: None, upper: None, weight: 30}))
    eq(
      __LOC__,
      nestedOptionalPrefixRead,
      Some(Some({nestedLeft: None, nestedRight: None, nestedWeight: 31})),
    )
    eq(
      __LOC__,
      localNestedOptionalPrefixRead(34),
      Some(Some({nestedLeft: None, nestedRight: None, nestedWeight: 35})),
    )
    eq(__LOC__, nestedSourceReadsLaterCopy.nestedOptWeight, Some(33))
    eq(
      __LOC__,
      switch nestedLaterCopy {
      | Some(Some(copy)) => (
          copy.nestedOptBack() === nestedSourceReadsLaterCopy,
          copy.nestedOptWeight,
        )
      | _ => (false, None)
      },
      (true, Some(32)),
    )
    eq(__LOC__, mutualFirst.next->Option.map(next => next === mutualSecond), Some(true))
    eq(__LOC__, mutualSecond.next->Option.map(next => next === mutualFirst), Some(true))
    eq(__LOC__, mutualFirst.back() === mutualSecond, true)
    eq(__LOC__, mutualSecond.weight, 23)
    eq(__LOC__, isWrapped(wrapped), true)
    eq(__LOC__, counter.start, 10)
    eq(__LOC__, counter.step(), 11)
    eq(__LOC__, fromOtherModule, {x: 5, y: 6})
  })

  test("a pure source is left out", () => {
    eq(__LOC__, overridePure(id({x: 0, y: 0})), {x: 1, y: 2})
    eq(__LOC__, takeCalls(), ["y"])
    ignore(overrideJsxPure(id({Component.a: 0})))
  })
})
