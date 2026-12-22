// An option, a tuple or a module field made from the caller's ref must keep
// the value the ref had before an inlined call's callback assigns it.
open Mocha
open Test_utils

module Lib = Inline_assigned_payload_lib

// The caller's own ref, assigned by a callback.
@inline(never)
let nullableBeforeCall = (p, q: Nullable.t<string>, q2) => {
  let s = ref(q)
  let res = Lib.nullableAfter(p, Nullable.toOption(s.contents), () => s := q2)
  (res, s.contents)
}

// The tuple holds a field of the module [s] holds before the call.
@inline(never)
let moduleFieldBeforeCall = (p, q: module(Lib.S), q2) => {
  let s = ref(q)
  let res = Lib.fieldAfter(
    p,
    (
      {
        let module(M) = s.contents
        M.x
      },
      1,
    ),
    () => s := q2,
  )
  let module(M2) = s.contents
  (res, M2.x)
}

@inline(never)
let moduleValueBeforeCall = (p, q: module(Lib.S), q2) => {
  let s = ref(q)
  let res = Lib.valueAfter(
    p,
    {
      let module(M) = s.contents
      M.x
    },
    () => s := q2,
  )
  let module(M2) = s.contents
  (res, M2.x)
}

describe(__MODULE__, () => {
  test("a nullable converted to an option before a call assigns its variable", () => {
    eq(__LOC__, (("a", 1), Nullable.null), nullableBeforeCall(1, Nullable.make("a"), Nullable.null))
  })

  test("a module field in a tuple, read before a call assigns its variable", () => {
    eq(__LOC__, (("a", 1), "b"), moduleFieldBeforeCall(1, module(Lib.A), module(Lib.B)))
  })

  test("a module field, read before a call assigns its variable", () => {
    eq(__LOC__, (("a", 1), "b"), moduleValueBeforeCall(1, module(Lib.A), module(Lib.B)))
  })
})
