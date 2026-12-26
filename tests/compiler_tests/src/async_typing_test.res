open Mocha
open Test_utils

@module("mocha")
external testAsync: (string, unit => promise<unit>) => unit = "test"

/* Recursive functions, whose type is approximated from the body first */
let rec factorial = async (n): int => n == 0 ? 1 : n * (await factorial(n - 1))

let rec sumTo = async (n): int => n == 0 ? 0 : n + (await sumTo(n - 1))

let rec isEven = async n => n == 0 || (await isOdd(n - 1))
and isOdd = async (n): bool => n != 0 && (await isEven(n - 1))

/* The expected type reaches the body: it picks the record and the variant */
type point = {x: int}
type labelled = {x: int, label?: string}
type first = A | B
type second = A | C

type wrapped<'a> = promise<'a>

let getPoint: unit => promise<point> = async () => {x: 1}
let getPointAlias: unit => wrapped<point> = async () => {x: 2}
let getFirst: unit => promise<first> = async () => A

/* GADTs, in a parameter, around an async function, and as its whole result */
type rec ty<_> = Int: ty<int> | String: ty<string>
type rec result<_> = Later: result<promise<int>> | Now: result<int>

let default = async (type a, ty: ty<a>): a =>
  switch ty {
  | Int => 1
  | String => "a"
  }

let onlyInt = async (Int: ty<int>) => 2

let makeDefault = (type a, ty: ty<a>): (unit => promise<a>) =>
  switch ty {
  | Int => async () => 3
  | String => async () => "b"
  }

let makeResult = (type a, result: result<a>): (unit => a) =>
  switch result {
  | Later => async () => 4
  | Now => () => 5
  }

let identity: 'a. 'a => promise<'a> = async x => x

let withDefault = async (~a=await factorial(3), ~b=a + 1, ()) => a + b

/* The promise resolves to the awaited value, so `return` stays */
let unitResult = async (p: promise<unit>) => await p

describe(__MODULE__, () => {
  testAsync("recursive async functions", async () => {
    eq(__LOC__, 24, await factorial(4))
    eq(__LOC__, 10, await sumTo(4))
    eq(__LOC__, true, await isEven(4))
  })

  testAsync("expected type of the body", async () => {
    eq(__LOC__, 1, (await getPoint()).x)
    eq(__LOC__, 2, (await getPointAlias()).x)
    eq(__LOC__, (A: first), await getFirst())
  })

  testAsync("GADTs and polymorphism", async () => {
    eq(__LOC__, 1, await default(Int))
    eq(__LOC__, "a", await default(String))
    eq(__LOC__, 2, await onlyInt(Int))
    eq(__LOC__, "b", await makeDefault(String)())
    eq(__LOC__, 4, await makeResult(Later)())
    eq(__LOC__, 5, makeResult(Now)())
    eq(__LOC__, 1, await identity(1))
    eq(__LOC__, "a", await identity("a"))
  })

  testAsync("awaiting default argument", async () => {
    eq(__LOC__, 13, await withDefault())
  })

  testAsync("unit result", async () => {
    eq(__LOC__, (), await unitResult(Promise.resolve()))
  })
})
