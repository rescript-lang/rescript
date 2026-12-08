// An `if` whose branches both compile to values becomes `c ? a : b`. A record
// spread and an empty `let rec` still become values. The attempt stops at the
// first nested `if` that needs statements, and a branch that failed is not
// tried again, so nested `if`s compile in linear time.
open Mocha
open Test_utils

let h: (int, int) => int = %raw(`(a, b) => a * 10 + b`)

let loop = (c, xs: array<int>) => {
  let r = if c {
    let n = ref(0)
    let i = ref(0)
    while i.contents < 10 {
      switch xs[i.contents] {
      | Some(1) => break
      | Some(2) => i := i.contents + 2
      | Some(3) => i := i.contents + 3
      | Some(4) => i := i.contents + 4
      | _ => n := n.contents + 1
      }
      i := i.contents + 1
    }
    n.contents
  } else {
    0
  }
  r + 1
}

// A record of 20 fields or more is spread by copying it
type big = {
  x: int,
  y: int,
  f2: int,
  f3: int,
  f4: int,
  f5: int,
  f6: int,
  f7: int,
  f8: int,
  f9: int,
  f10: int,
  f11: int,
  f12: int,
  f13: int,
  f14: int,
  f15: int,
  f16: int,
  f17: int,
  f18: int,
  f19: int,
}

let big = {
  x: 0,
  y: 1,
  f2: 2,
  f3: 3,
  f4: 4,
  f5: 5,
  f6: 6,
  f7: 7,
  f8: 8,
  f9: 9,
  f10: 10,
  f11: 11,
  f12: 12,
  f13: 13,
  f14: 14,
  f15: 15,
  f16: 16,
  f17: 17,
  f18: 18,
  f19: 19,
}

let sum: big => int = %raw(`p => p.x + p.f19`)

// `sum(c ? {...p, x: 1} : p)`
let spread = (c, p) =>
  sum(
    if c {
      {...p, x: 1}
    } else {
      p
    },
  )

// The `let rec` is left empty when `f` is inlined: `h(1, c ? y + 1 | 0 : 0)`
let emptyRec = (c, y) =>
  h(
    1,
    if c {
      let rec f = x => false ? f(x) : x + 1
      f(y)
    } else {
      0
    },
  )

let g = x => x * 2

// Each level needs statements, from the `let` in its else branch
let inCall = (c, d, i) =>
  g(
    if c {
      g(
        if d {
          i
        } else {
          let z = g(i)
          z + z
        },
      )
    } else {
      let z = g(i)
      z + z
    },
  )

// `h(1, c ? (d ? 1 : 2) : 3)`
let nestedValues = (c, d) =>
  h(
    1,
    if c {
      if d {
        1
      } else {
        2
      }
    } else {
      3
    },
  )

let apply: (int => int, int) => int = %raw(`(f, x) => f(x)`)

// The statements of a function body don't make the function a statement:
// `apply(c ? (x => {…}) : (x => x + 1 | 0), y)`
let withFunction = (c, d, y) =>
  apply(
    if c {
      x =>
        if d {
          let z = g(x)
          z + z
        } else {
          x
        }
    } else {
      x => x + 1
    },
    y,
  )

let log = []

// The inner `if` needs statements, so the outer one is a statement too
let statement = (c, d, i) => {
  if c {
    if d {
      let z = g(i)
      log->Array.push(z)
      log->Array.push(z + 1)
    } else {
      log->Array.push(2)
    }
  } else {
    log->Array.push(3)
  }
  log->Array.length
}

// The tail call in the nested `if` still loops
let rec count = (c, n, acc) =>
  if n > 0 {
    if c {
      count(c, n - 1, acc + 1)
    } else {
      let z = g(acc)
      z + n
    }
  } else {
    acc
  }

describe(__MODULE__, () => {
  test("nested ifs", () => {
    eq(__LOC__, inCall(true, true, 3), 12)
    eq(__LOC__, inCall(true, false, 3), 48)
    eq(__LOC__, inCall(false, true, 3), 24)
    eq(__LOC__, nestedValues(true, false), 12)
    eq(__LOC__, withFunction(true, false, 4), 4)
    eq(__LOC__, withFunction(true, true, 4), 16)
    eq(__LOC__, withFunction(false, true, 4), 5)
    eq(__LOC__, statement(true, true, 1), 2)
    eq(__LOC__, statement(false, true, 1), 3)
    eq(__LOC__, count(true, 3, 0), 3)
    eq(__LOC__, count(false, 3, 1), 5)
  })
  test("loop", () => {
    eq(__LOC__, loop(true, [0, 2, 0, 0, 0, 1]), 3)
    eq(__LOC__, loop(false, []), 1)
  })
  test("record spread", () => {
    eq(__LOC__, spread(true, big), 20)
    eq(__LOC__, spread(false, big), 19)
  })
  test("empty let rec", () => {
    eq(__LOC__, emptyRec(true, 4), 15)
    eq(__LOC__, emptyRec(false, 4), 10)
  })
})
