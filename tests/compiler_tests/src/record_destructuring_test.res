open Mocha
open Test_utils

@module("node:assert") external equal: (int, int) => unit = "strictEqual"

type changes = {added: array<int>, removed: array<int>}

let check = ({added, removed}: changes) => {
  equal(added->Array.length, 0)
  equal(removed->Array.length, 1)
}

type update = {before: int, after: int}

@inline(never)
let sync = (result: result<update, unit>, log, handle) =>
  switch result {
  | Ok({before, after}) =>
    log()
    handle(before, after)
  | Error(_) => ()
  }

let report = ({before, after}: update, send: int => unit) => {
  send(before)
  send(after)
}

let makeReporter = send =>
  ({before, after}: update) => {
    send()
    (before, after)
  }

// The original record is still needed, including when captured by a closure.
let keep = ({before, after} as value: update, log) => {
  log()
  (before, after, () => value)
}

let conditional = ({before, after}: update, flag, send) => {
  if flag {
    send(before)
  }
  send(after)
}

// The synthesized name for the inlined field must not shadow the outer before.
let withOffset = before =>
  ({before: current, after}: update, send) => {
    send(current)
    send(after + before)
  }

let opaque = (value: update, log) => {
  let {before, after} = value
  log()
  (before, after, () => %raw("value"))
}

let observed: array<string> => update = %raw(`events => {
  let current = 2;
  return {
    get after() { events.push("after"); return current; },
    get before() { events.push("before"); return 1; },
    set after(value) { current = value; }
  };
}`)

@set external replace: (update, int) => unit = "after"

@module("./relative_external_fixture.js") external send: int => unit = "send"

@module("./relative_external_fixture.js")
external makeUpdate: array<string> => update = "makeUpdate"

@inline(never)
let reportToModule = (value: update) => {
  let after = value.after
  send(value.before)
  send(after)
}

describe(__MODULE__, () => {
  test("a parameter reads each field in order before the first call", () => {
    let events = []
    let value = observed(events)
    report(
      value,
      n => {
        events->Array.push(Int.toString(n))
        replace(value, 3)
      },
    )
    eq(__LOC__, events, ["after", "before", "1", "2"])
  })
  test("an inlined field does not capture an outer variable", () => {
    let events = []
    withOffset(10)({before: 1, after: 2}, n => events->Array.push(n))
    eq(__LOC__, events, [1, 12])
  })
  test("a payload is read in its branch and before a mutating call", () => {
    let events = []
    let value = observed(events)
    let log = () => {
      events->Array.push("log")
      replace(value, 3)
    }
    let handle = (before, after) => eq(__LOC__, (before, after), (1, 2))
    sync(Error(), log, handle)
    eq(__LOC__, events, [])
    sync(Ok(value), log, handle)
    eq(__LOC__, events, ["after", "before", "log"])
  })
  test("a getter can replace the imported function while evaluating its argument", () => {
    let calls = []
    reportToModule(makeUpdate(calls))
    eq(__LOC__, calls, ["old:1", "new:2"])
  })
})
