open Mocha
open Test_utils

@module("mocha")
external testAsync: (string, unit => promise<unit>) => unit = "test"

// A record pattern reads its fields when the pattern is matched. Even when the
// pattern's record type declares a field immutable, the runtime object may be a
// coerced mutable record (#9086) or mutated by JavaScript, so the field read
// must not be delayed past side effects such as a call callee, a mutation, an
// `await`, or a `when` guard (#9352).

type m = {mutable x: int, y: int}
type v = {x: int, y: int}

let r: m = {x: 1, y: 10}
let view = (r :> v)

let next = () => {
  r.x = r.x + 1
  (y: int) => y
}

let nextOpt = () => {
  r.x = r.x + 1
  (y: option<int>) => y
}

let bump = () => {
  r.x = r.x + 1
  r.x
}

let bumpAsync = async () => {
  r.x = r.x + 1
}

let patternBeforeCallee = () => {
  let {x} = view
  next()(x)
}

let paramPatternBeforeCallee = ({x}: v) => next()(x)

let patternBeforeMutation = () => {
  let {x} = view
  r.x = r.x + 1
  x
}

let patternBeforeArgEffect = () => {
  let {x} = view
  (bump(), x)
}

let chainedAliasBeforeCallee = () => {
  let {x} = view
  let y = x
  next()(y)
}

let someWrapBeforeCallee = () => {
  let {x} = view
  let y = Some(x)
  nextOpt()(y)
}

type outer = {inner: v}
let outer = {inner: view}

let nestedPatternBeforeCallee = () => {
  let {inner: {x}} = outer
  next()(x)
}

module InlineMut = {
  type t = Box({mutable x: int}) | Other
}

module InlineView = {
  type t = Box({x: int})
}

let inlineBoxMut = InlineMut.Box({x: 1})

let inlineNext = () => {
  switch inlineBoxMut {
  | Box(b) => b.x = b.x + 1
  | Other => ()
  }
  (y: int) => y
}

let inlineRecordPatternBeforeCallee = (b: InlineView.t) =>
  switch b {
  | Box({x}) => inlineNext()(x)
  }

let guardMutatesField = (v: v) =>
  switch v {
  | {x}
    if {
      r.x = r.x + 1
      true
    } => x
  | _ => 0
  }

let patternBeforeAwait = async () => {
  let {x} = view
  await bumpAsync()
  x
}

let patternBeforeLoop = () => {
  let {x} = view
  let acc = ref(0)
  for _ in 1 to 2 {
    r.x = r.x + 1
    acc := acc.contents + x
  }
  acc.contents
}

type tag = A | B | C

let patternBeforeSwitchMutation = (t: tag) => {
  let {x} = view
  switch t {
  | A =>
    r.x = r.x + 1
    x
  | B => x
  | C => 0
  }
}

let patternBeforeStringSwitchMutation = (s: string) => {
  let {x} = view
  switch s {
  | "a" =>
    r.x = r.x + 1
    x
  | "b" => x
  | _ => 0
  }
}

exception Boom

let patternBeforeTryCatchMutation = () => {
  let {x} = view
  try {
    r.x = r.x + 1
    throw(Boom)
  } catch {
  | Boom => x
  }
}

let chainedAliasUsedTwice = () => {
  let {x} = view
  let y = x
  r.x = r.x + 1
  y + y
}

// Pure uses still read the field directly without extra temporary bindings.
let pureSum = ({x, y}: v) => x + y

let pureMatchGuard = (v: v) =>
  switch v {
  | {y: 10, x} => x
  | _ => 0
  }

describe(__MODULE__, () => {
  test("let record pattern read before callee that mutates the field", () => {
    r.x = 1
    eq(__LOC__, patternBeforeCallee(), 1)
    eq(__LOC__, r.x, 2)
  })

  test("parameter record pattern read before callee", () => {
    r.x = 1
    eq(__LOC__, paramPatternBeforeCallee(view), 1)
    eq(__LOC__, r.x, 2)
  })

  test("record pattern read before direct mutation", () => {
    r.x = 1
    eq(__LOC__, patternBeforeMutation(), 1)
    eq(__LOC__, r.x, 2)
  })

  test("record pattern read before an earlier argument effect", () => {
    r.x = 1
    eq(__LOC__, patternBeforeArgEffect(), (2, 1))
  })

  test("chained alias of a record pattern field before callee", () => {
    r.x = 1
    eq(__LOC__, chainedAliasBeforeCallee(), 1)
    eq(__LOC__, r.x, 2)
  })

  test("Some-wrapped record pattern field before callee", () => {
    r.x = 1
    eq(__LOC__, someWrapBeforeCallee(), Some(1))
    eq(__LOC__, r.x, 2)
  })

  test("nested record pattern read before callee", () => {
    r.x = 1
    eq(__LOC__, nestedPatternBeforeCallee(), 1)
    eq(__LOC__, r.x, 2)
  })

  test("inline record pattern read before callee", () => {
    let b: InlineView.t = Obj.magic(inlineBoxMut)
    eq(__LOC__, inlineRecordPatternBeforeCallee(b), 1)
  })

  test("record pattern field read before a mutating when guard", () => {
    r.x = 1
    eq(__LOC__, guardMutatesField(view), 1)
    eq(__LOC__, r.x, 2)
  })

  testAsync("record pattern field read before await", async () => {
    r.x = 1
    let res = await patternBeforeAwait()
    eq(__LOC__, res, 1)
    eq(__LOC__, r.x, 2)
  })

  test("record pattern field read before loop mutation", () => {
    r.x = 1
    eq(__LOC__, patternBeforeLoop(), 2)
    eq(__LOC__, r.x, 3)
  })

  test("record pattern field read before switch / string switch / try-catch mutation", () => {
    r.x = 1
    eq(__LOC__, patternBeforeSwitchMutation(A), 1)
    eq(__LOC__, r.x, 2)
    eq(__LOC__, patternBeforeSwitchMutation(B), 2)

    r.x = 1
    eq(__LOC__, patternBeforeStringSwitchMutation("a"), 1)
    eq(__LOC__, r.x, 2)
    eq(__LOC__, patternBeforeStringSwitchMutation("b"), 2)

    r.x = 1
    eq(__LOC__, patternBeforeTryCatchMutation(), 1)
    eq(__LOC__, r.x, 2)
  })

  test("chained alias used twice after mutation", () => {
    r.x = 1
    eq(__LOC__, chainedAliasUsedTwice(), 2)
    eq(__LOC__, r.x, 2)
  })

  test("pure record pattern uses", () => {
    r.x = 1
    eq(__LOC__, pureSum(view), 11)
    eq(__LOC__, pureMatchGuard(view), 1)
  })
})
