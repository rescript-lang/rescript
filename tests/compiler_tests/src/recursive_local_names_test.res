open Mocha
open Test_utils

@module("mocha")
external testAsync: (string, unit => promise<unit>) => unit = "test"

/* The functions below bind a type or module of the same name themselves.
   Before typing a recursive function, its annotations are read outside of it,
   where the name means one of these. */
type a = int

module M = {
  type t = int
}

module type S = {
  type t = string
  let v: t
}

module Value = {
  type t = string
  let v = "v"
}

let rec typeParameter = (type a, x: a, again: bool): a => {
  if again {
    ignore(typeParameter("s", false))
  }
  x
}

let rec outerFunction = (type a, x: a) =>
  (again: bool): a => {
    if again {
      ignore(outerFunction("s")(false))
    }
    x
  }

let rec moduleParameter = (module(M: S), again: bool): M.t =>
  again ? moduleParameter(module(M), false) ++ "!" : M.v

let rec unpackedInLet = (m: module(S), again: bool) => {
  let module(M) = m
  (again ? unpackedInLet(m, false) ++ "!" : M.v: M.t)
}

type packed = Packed(module(S))

let rec unpackedInSwitch = (packed, again: bool) =>
  switch packed {
  | Packed(module(M)) => (again ? unpackedInSwitch(packed, false) ++ "!" : M.v: M.t)
  }

type rec ty<_> = Pair: ty<(int, int)> | String: ty<string>

let rec bindingTypeParameter: type a. (ty<a>, bool) => a = (ty, again) =>
  switch ty {
  | Pair => ((1, 2): a)
  | String => again ? bindingTypeParameter(String, false) ++ "!" : "s"
  }

let rec mutual1: type a. ty<a> => a = ty =>
  switch ty {
  | Pair => ((1, 2): a)
  | String => mutual2(String)
  }
and mutual2: type a. ty<a> => a = ty =>
  switch ty {
  | Pair => ((3, 4): a)
  | String => "s"
  }

let rec asyncBindingTypeParameter: type a. (ty<a>, bool) => promise<a> = async (ty, again) =>
  switch ty {
  | Pair => ((1, 2): a)
  | String => again ? (await asyncBindingTypeParameter(String, false)) ++ "!" : "s"
  }

let rec asyncTypeParameter = async (type a, x: a, again: bool): a => {
  if again {
    ignore(await asyncTypeParameter("s", false))
  }
  x
}

let rec asyncModuleParameter = async (module(M: S), again: bool): M.t =>
  again ? (await asyncModuleParameter(module(M), false)) ++ "!" : M.v

describe(__MODULE__, () => {
  test("type parameters", () => {
    eq(__LOC__, "x", typeParameter("x", true))
    eq(__LOC__, "x", outerFunction("x")(true))
  })

  test("type parameters of the binding", () => {
    eq(__LOC__, "s!", bindingTypeParameter(String, true))
    eq(__LOC__, (1, 2), bindingTypeParameter(Pair, true))
    eq(__LOC__, "s", mutual1(String))
  })

  test("unpacked modules", () => {
    eq(__LOC__, "v!", moduleParameter(module(Value), true))
    eq(__LOC__, "v!", unpackedInLet(module(Value), true))
    eq(__LOC__, "v!", unpackedInSwitch(Packed(module(Value)), true))
  })

  testAsync("async functions", async () => {
    eq(__LOC__, "x", await asyncTypeParameter("x", true))
    eq(__LOC__, "s!", await asyncBindingTypeParameter(String, true))
    eq(__LOC__, "v!", await asyncModuleParameter(module(Value), true))
  })
})
