// Recursive functions that only forward to each other must not become
// aliases of bindings that are not defined yet (#9562).

let rec p = x => q(x)
and q = x => r(x)
and r = x => p(x)

let rec two_a = x => two_b(x)
and two_b = x => two_a(x)

let rec self = x => self(x)

let rec labelled_a = (x, ~l) => labelled_b(x, ~l)
and labelled_b = (x, ~l) => labelled_c(x, ~l)
and labelled_c = (x, ~l) => labelled_a(x, ~l)

let rec optional_a = (~x=?, ()) => optional_b(~x?, ())
and optional_b = (~x=?, ()) => optional_c(~x?, ())
and optional_c = (~x=?, ()) => optional_a(~x?, ())

// One member of the cycle does other work.
let rec count_down = x => count_step(x)
and count_step = x => x > 0 ? count_down(x - 1) : 0

// Only part of the group forms a cycle.
let rec part_a = x => part_b(x)
and part_b = x => part_a(x)
and part_c = x => part_a(x) + 1

let local_cycle = () => {
  let rec a = x => b(x)
  and b = x => c(x)
  and c = x => a(x)
  (a, b, c)
}

let local_forward = y => {
  let rec a = x => b(x)
  and b = x => x > 0 ? a(x - 1) : y
  (a, b)
}

open Mocha
open Test_utils

describe(__MODULE__, () => {
  test("module loads with forwarding cycles", () => {
    eq(__LOC__, "function", typeof(p)->Obj.magic)
    eq(__LOC__, "function", typeof(q)->Obj.magic)
    eq(__LOC__, "function", typeof(r)->Obj.magic)
    eq(__LOC__, "function", typeof(two_a)->Obj.magic)
    eq(__LOC__, "function", typeof(two_b)->Obj.magic)
    eq(__LOC__, "function", typeof(self)->Obj.magic)
    eq(__LOC__, "function", typeof(labelled_c)->Obj.magic)
    eq(__LOC__, "function", typeof(optional_c)->Obj.magic)
    eq(__LOC__, "function", typeof(part_c)->Obj.magic)
  })
  test("a cycle member that does work", () => {
    eq(__LOC__, 0, count_down(3))
    eq(__LOC__, 0, count_step(3))
  })
  test("local cycle", () => {
    let (a, b, c) = local_cycle()
    eq(__LOC__, "function", typeof(a)->Obj.magic)
    eq(__LOC__, "function", typeof(b)->Obj.magic)
    eq(__LOC__, "function", typeof(c)->Obj.magic)
  })
  test("local forward to a later function", () => {
    let (a, b) = local_forward(7)
    eq(__LOC__, 7, a(3))
    eq(__LOC__, 7, b(3))
  })
})
