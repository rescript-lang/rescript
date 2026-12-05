// Calls that pass a parameter of the caller used to be inlined while compiling
// to JavaScript, after the other passes had rewritten the function around them.
// These cases broke when such a body was simplified there. The alias pass
// inlines the calls now, and the caller's refs must still be read in order.
open Mocha
open Test_utils

module L = Inline_late_alias_lib

let letBoundGlobal = p => {
  let k = L.c
  let h = x => x + k
  L.apply(p, h) + L.apply(p, h)
}

let tupleField = (p, q: array<int>) => {
  let t = (q, 1)
  let (a, _) = t
  let h = x => x + Array.length(a)
  L.apply(p, h) + L.apply(p, h)
}

let assignedRef = p => {
  let r = ref(0)
  let h = x => x + r.contents
  r := 10
  L.apply(p, h) + L.apply(p, h)
}

type pt = {mutable a: int, mutable b: int}

let assignedRecord = p => {
  let r = {a: 1, b: 2}
  let h = x => x + r.b
  r.b = 10
  r.a = r.a + r.b
  L.apply(p, h) + L.apply(p, h) + r.a
}

let someGlobal = p => {
  let y = L.c
  let x = Some(y)
  (L.unwrapG(p, x), x)
}

let someField = (p, q: (int, int)) => {
  let (a, _) = q
  let x = Some(a)
  (L.unwrapG(p, x), x)
}

let someTupleField = (p, q: string) => {
  let t = (q, 1)
  let (y, _) = t
  let x = Some(y)
  (L.unwrapG(p, x), x)
}

let readBeforeCall = (p, n) => {
  let r = ref(1)
  let f = () => {
    for i in 0 to n {
      r := r.contents + i
    }
  }
  let res = L.apply2(p, r.contents, (x, pp) => {
    f()
    x + pp
  })
  (res, r.contents)
}

let someBeforeCall = (p, n) => {
  let r = ref(1)
  let f = () => {
    for i in 0 to n {
      r := r.contents + i
    }
  }
  let res = L.weird(p, Some(r.contents), f)
  (res, r.contents)
}

let tupleBeforeCall = (p, n) => {
  let r = ref(1)
  let f = () => {
    for i in 0 to n {
      r := r.contents + i
    }
  }
  let res = L.weirdT(p, (r.contents, 2), f)
  (res, r.contents)
}

let genericSomeBeforeCall = (p, n, q: 'a, q2: 'a) => {
  let r = ref(q)
  let f = () => {
    for _ in 0 to n {
      r := q2
    }
  }
  let res = L.weirdG(p, Some(r.contents), f)
  (res, r.contents)
}

describe(__MODULE__, () => {
  test("a function reading a let-bound global", () => {
    eq(__LOC__, 8, letBoundGlobal(1))
  })

  test("a function reading a field of a known tuple", () => {
    eq(__LOC__, 8, tupleField(1, [1, 2, 3]))
  })

  test("a function reading a ref assigned before the calls", () => {
    eq(__LOC__, 22, assignedRef(1))
  })

  test("a function reading a mutable field assigned before the calls", () => {
    eq(__LOC__, 33, assignedRecord(1))
  })

  test("a Some of a let-bound global", () => {
    eq(__LOC__, (Some((3, 1)), Some(3)), someGlobal(1))
  })

  test("a Some of a field of a parameter", () => {
    eq(__LOC__, (Some((5, 1)), Some(5)), someField(1, (5, 6)))
  })

  test("a Some of a field of a known tuple", () => {
    eq(__LOC__, (Some(("a", 1)), Some("a")), someTupleField(1, "a"))
  })

  test("an argument read before a call that assigns it", () => {
    eq(__LOC__, (2, 7), readBeforeCall(1, 3))
  })

  test("a Some made before a call that assigns its variable", () => {
    eq(__LOC__, (2, 7), someBeforeCall(1, 3))
  })

  test("a tuple made before a call that assigns its variable", () => {
    eq(__LOC__, (2, 7), tupleBeforeCall(1, 3))
  })

  test("a generic Some made before a call that assigns its variable", () => {
    eq(__LOC__, (Some(("a", 1)), "b"), genericSomeBeforeCall(1, 3, "a", "b"))
  })
})
