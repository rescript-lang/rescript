open Mocha
open Test_utils

type rec cell<'a> = {
  content: 'a,
  mutable next: cell<'a>,
}

let rec rec_cell = {
  content: 3,
  next: rec_cell,
} /* over records */

let f0 = x => {
  let rec rec_cell = {
    content: x * x - 6,
    next: rec_cell,
  }
  rec_cell
}

let a0 = x => x.content + x.next.content + x.next.next.content

type rec cell2 =
  | Nil
  | Cons({content: int, mutable next: cell2})

let rec rec_cell2 = Cons({content: 3, next: rec_cell2})

/* over inline records */
let f2 = x => {
  let rec rec_cell2 = Cons({content: x * x - 6, next: rec_cell2})
  rec_cell2
}

let hd = x =>
  switch x {
  | Nil => 0
  | Cons(x) => x.content
  }

let tl_exn = x =>
  switch x {
  | Nil => assert(false)
  | Cons(x) => x.next
  }

let rec rec_cell3 = list{3, ...rec_cell3} /* over variant */

type rec pair = {other: option<pair>, back: unit => pair}

// A record built into a dummy reads a record of its group built after it,
// which is declared before that read
let rec first = {other: Some(second), back: () => first}
and second = {other: None, back: () => first}

let localPair = () => {
  let rec first = {other: Some(second), back: () => first}
  and second = {other: None, back: () => first}
  first
}

type rec holder = {held: held, size: int}
and held = {holder: unit => holder, weight: int}

// The same holds when the record built after it reads nothing of the group
// while it is built, as its only reference to the group is in a function
// (#9466)
let rec holder = {held, size: 1}
and held = {holder: () => holder, weight: 2}

let pointsBack = pair =>
  switch pair.other {
  | Some(other) => other.back() === pair
  | None => false
  }

let f3 = x => {
  let rec rec_cell3 = list{x * x - 6, ...rec_cell3} /* over variant */
  rec_cell3
}

describe(__MODULE__, () => {
  test("recursive record operations", () => {
    eq(__LOC__, a0(rec_cell), 9)
    eq(__LOC__, a0(f0(3)), 9)
  })

  test("recursive inline record operations", () => {
    eq(__LOC__, hd(rec_cell2) + hd(tl_exn(rec_cell2)) + hd(tl_exn(tl_exn(rec_cell2))), 9)
    let rec_cell2 = f2(3)
    eq(__LOC__, hd(rec_cell2) + hd(tl_exn(rec_cell2)) + hd(tl_exn(tl_exn(rec_cell2))), 9)
  })

  test("recursive records reading a record built after them", () => {
    eq(__LOC__, pointsBack(first), true)
    eq(__LOC__, second.back() === first, true)
    eq(__LOC__, pointsBack(localPair()), true)
    eq(__LOC__, held.holder().held === held, true)
    eq(__LOC__, held.holder() === holder, true)
  })

  test("recursive variant list operations", () => {
    let hd = List.headOrThrow
    let tl = List.tailOrThrow
    eq(__LOC__, hd(rec_cell3) + hd(tl(rec_cell3)) + hd(tl(tl(rec_cell3))), 9)
    let rec_cell3 = f3(3)
    eq(__LOC__, hd(rec_cell3) + hd(tl(rec_cell3)) + hd(tl(tl(rec_cell3))), 9)
  })
})
