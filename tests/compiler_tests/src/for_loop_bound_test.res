open Mocha
open Test_utils

let globalRef = ref(3)

let globalRefBound = () => {
  let count = ref(0)
  globalRef := 3
  for _ in 0 to globalRef.contents {
    count := count.contents + 1
    globalRef := globalRef.contents - 1
  }
  count.contents
}

let localRefBound = () => {
  let count = ref(0)
  let r = ref(3)
  for _ in 0 to r.contents {
    count := count.contents + 1
    r := r.contents - 1
  }
  count.contents
}

let localRefBoundExclusive = () => {
  let count = ref(0)
  let r = ref(4)
  for _ in 0 to r.contents - 1 {
    count := count.contents + 1
    r := r.contents - 1
  }
  count.contents
}

let localRefBoundDownto = () => {
  let count = ref(0)
  let r = ref(1)
  for _ in 4 downto r.contents {
    count := count.contents + 1
    r := r.contents + 1
  }
  count.contents
}

let localRefMutatedByClosure = () => {
  let count = ref(0)
  let r = ref(3)
  let dec = () => r := r.contents - 1
  for _ in 0 to r.contents {
    count := count.contents + 1
    dec()
  }
  count.contents
}

let startMutatesBound = () => {
  let count = ref(0)
  let r = ref(1)
  let getStart = () => {
    r := 3
    0
  }
  for _ in getStart() to r.contents {
    count := count.contents + 1
    r := r.contents - 1
  }
  count.contents
}

%%raw(`globalThis.__rescript_for_loop_bound_limit = 3`)

@val external jsLimit: int = "__rescript_for_loop_bound_limit"

let setJsLimit: int => unit = %raw(`n => { globalThis.__rescript_for_loop_bound_limit = n }`)
let decJsLimit: unit => unit = %raw(`() => { globalThis.__rescript_for_loop_bound_limit -= 1 }`)

let jsGlobalBound = () => {
  let count = ref(0)
  setJsLimit(3)
  for _ in 0 to jsLimit {
    count := count.contents + 1
    decJsLimit()
  }
  count.contents
}

let immutableLocalBound = limit => {
  let sum = ref(0)
  for i in 0 to limit {
    sum := sum.contents + i
  }
  sum.contents
}

describe(__MODULE__, () => {
  test("local ref upper bound is evaluated once", () => {
    eq(__LOC__, 4, globalRefBound())
    eq(__LOC__, 4, localRefBound())
  })

  test("local ref exclusive upper bound (r - 1) is evaluated once", () => {
    eq(__LOC__, 4, localRefBoundExclusive())
  })

  test("local ref downto lower bound is evaluated once", () => {
    eq(__LOC__, 4, localRefBoundDownto())
  })

  test("local ref mutated via closure in loop body", () => {
    eq(__LOC__, 4, localRefMutatedByClosure())
  })

  test("start expression runs before finish bound is captured", () => {
    eq(__LOC__, 4, startMutatesBound())
  })

  test("@val JS global upper bound is evaluated once", () => {
    eq(__LOC__, 4, jsGlobalBound())
  })

  test("immutable local bound still works without extra binding", () => {
    eq(__LOC__, 10, immutableLocalBound(4))
  })
})
