open Mocha
open Test_utils

@module("mocha")
external testAsync: (string, unit => promise<unit>) => unit = "test"

// A read-only view still shares its storage with the writer (#9352).
type writer = {mutable x: int, y: int}
type view = {x: int, y: int}
let fresh = (): writer => {x: 1, y: 10}

@inline(never)
let next = (r: writer) => {
  r.x = 2
  x => x
}

let beforeCallee = (r: writer) => {
  let {x} = (r :> view)
  next(r)(x)
}

let parameter = ({x}: view, f) => f()(x)
type outer = {inner: view}

let nested = ({inner: {x}}: outer, f) => {
  let y = x
  f()(Some(y))
}

type box = Box({x: int})
@set external setX: (box, int) => unit = "x"

let inlineRecord = b =>
  switch b {
  | Box({x}) =>
    setX(b, 2)
    x
  }

// The generated JS for these pure paths should have no temporaries.
let pureSum = ({x, y}: view) => x + y

let sibling = ({x}: view, flag, f) =>
  if flag {
    f()
  } else {
    x
  }

@scope("Reflect") @val external set: (writer, string, int) => bool = "set"

let guard = (r: writer, accept) =>
  switch (r :> view) {
  | {x} if set(r, "x", 2) && accept => x
  | {x: 2} => 22
  | _ => 0
  }

let afterFailure = (get: unit => view, r: writer) =>
  switch get() {
  | _
    if {
      r.x = 2
      false
    } => 0
  | {x} => x
  }

let multiple = (get: unit => view, r: writer) =>
  switch (get(), true) {
  | ({x: 1}, _)
    if {
      r.x = 2
      false
    } => 0
  | ({x: 2}, _)
    if {
      r.x = 3
      false
    } => 0
  | ({x}, _) => x
  }

let ordinaryIf = (r: writer) => {
  let {x} = (r :> view)
  if !set(r, "x", 2) {
    0
  } else {
    x
  }
}

// A match that was exhaustive on entry may have no remaining match after
// a guard. In a catch the original exception must escape instead.
type flag = {mutable value: bool}
type visible = {value: bool}

let unmatched = (r: flag) =>
  switch (r :> visible) {
  | {value: false} => 0
  | _
    if {
      r.value = false
      false
    } => 1
  | {value: true} => 2
  }

exception Snapshot(view)

let rethrow = (r: writer) =>
  try {
    throw(Snapshot(r :> view))
  } catch {
  | Snapshot({x: 1}) | Snapshot({x: 4})
    if {
      r.x = 2
      false
    } => 0
  | Snapshot({x: 1}) => 1
  }

let afterAwait = async (r: writer, run: unit => promise<unit>) => {
  let {x} = (r :> view)
  await run()
  x
}

// Inlining must not move the argument into the callee's exception handler.
@inline
let protect = x =>
  try x catch {
  | _ => false
  }

@inline(never) let compare = (a: int => int, b: int => int) => protect(a == b)

type obj
@send external read: (obj, int) => int = "read"
let withGetter: writer => obj = %raw(`r => ({get read() { r.x++; return x => x }})`)

let beforeLookup = (r: writer, target) => {
  let {x} = (r :> view)
  target->read(x)
}

@inline let forward = (target, x) => target->read(x)
let throughWrapper = (r: writer, target) => forward(target, r.x)

@inline
let inTry = (target, x) =>
  try target->read(x) catch {
  | _ => 0
  }

let throughTry = (r: writer, target) => inTry(target, r.x)

describe(__MODULE__, () => {
  test("a call evaluates its callee after the record pattern", () => {
    let r = fresh()
    eq(__LOC__, (beforeCallee(r), r.x), (1, 2))
  })
  test("parameter and nested fields are bound before the call", () => {
    let r = fresh()
    eq(__LOC__, parameter(r :> view, () => next(r)), 1)
    r.x = 1
    eq(__LOC__, nested({inner: (r :> view)}, () => next(r)), Some(1))
    eq(__LOC__, inlineRecord(Box({x: 1})), 1)
  })
  test("an earlier operand can change the source", () => {
    let r = fresh()
    let {x} = (r :> view)
    eq(__LOC__, (set(r, "x", 2), x), (true, 1))
  })
  test("a successful guard retains its bindings; a later row tests again", () => {
    eq(__LOC__, guard(fresh(), true), 1)
    eq(__LOC__, guard(fresh(), false), 22)
    eq(__LOC__, ordinaryIf(fresh()), 1)
  })
  test("failed guards refresh fields but not the scrutinee", () => {
    let r = fresh()
    let calls = ref(0)
    let get = () => {
      calls := calls.contents + 1
      (r :> view)
    }
    eq(__LOC__, (afterFailure(get, r), calls.contents), (2, 1))
    r.x = 1
    eq(__LOC__, (multiple(get, r), calls.contents), (3, 2))
  })
  test("later patterns can all fail after a guard", () => {
    throws(__LOC__, () => ignore(unmatched({value: true})))
    let caught = try rethrow(fresh()) catch {
    | Snapshot({x}) => x
    }
    eq(__LOC__, caught, 2)
  })
  testAsync("await cannot delay the field read", async () => {
    let r = fresh()
    let x = await afterAwait(r, async () => {r.x = 2})
    eq(__LOC__, (x, r.x), (1, 2))
  })
  test("an inlined try does not catch an argument's exception", () => {
    throws(__LOC__, () => ignore(compare(x => x, x => x + 1)))
  })
  test("a method getter can write the record", () => {
    let r = fresh()
    eq(__LOC__, (beforeLookup(r, withGetter(r)), r.x), (1, 2))
    r.x = 1
    eq(__LOC__, throughWrapper(r, withGetter(r)), 1)
    r.x = 1
    eq(__LOC__, throughTry(r, withGetter(r)), 1)
  })
  test("a field alias keeps its value after a conditional write", () => {
    let r = fresh()
    let {x} = (r :> view)
    let a = x
    let b = a
    if r.x == 1 {
      r.x = 2
    }
    eq(__LOC__, (b, r.x), (1, 2))
  })
})
