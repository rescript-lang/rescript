// A name that `%%raw` code declares in the module is no property of
// `globalThis`. A binding with the same name is renamed instead, and the name
// is read as it is.
open Mocha
open Test_utils

%%raw(`
function rawHelper() { return 1 }
const rawLimit = 10
if (true) { var rawHoisted = 41 }
function rawTop() { return 2 }
var rawCache = {a: 100}
function rawPair() { return 5 }
function rawPair$1() { return 50 }
globalThis.rawGlobal = 7
globalThis.rawShaken = 30
globalThis.rawRate = 10
`)

module G = {
  @val external rawHelper: unit => int = "rawHelper"
  @val external rawLimit: int = "rawLimit"
  @val external rawHoisted: int = "rawHoisted"
  @val external rawTop: unit => int = "rawTop"
  @val external rawPair: unit => int = "rawPair"
  @val external rawGlobal: int = "rawGlobal"
  @val external rawShaken: int = "rawShaken"
  @val external rawRate: int = "rawRate"
  @val external rawCacheObject: {"a": int} = "rawCache"
}

// local binding initialized from the raw function
let local = () => {
  let rawHelper = G.rawHelper() + 1
  rawHelper * rawHelper
}

// parameter
let param = (rawLimit: int) => rawLimit * rawLimit + G.rawLimit

// loop variable
let loop = () => {
  let sum = ref(0)
  for rawLimit in 0 to 2 {
    sum := sum.contents + rawLimit * rawLimit + G.rawLimit
  }
  sum.contents
}

// a `var` hoisted out of a block of the raw code
let hoisted = () => {
  let rawHoisted = G.rawHoisted + 1
  rawHoisted * 2
}

// toplevel binding, exported under its own name
let rawTop = () => G.rawTop() + 1

// toplevel binding whose renamed name `rawPair$1` the raw code declares too
let rawPair = () => G.rawPair() + 1
let rawPairs = () => rawPair() + rawPair()

// a closure capturing a renamed binding and reading the raw function
let nested = () => {
  let rawHelper = G.rawHelper() + 10
  () => rawHelper + G.rawHelper()
}

// a real global and a raw declaration in one function
let mixed = () => {
  let rawHelper = G.rawHelper()
  let rawGlobal = G.rawGlobal
  rawHelper + rawGlobal
}

let trace = []

// Dead code removal drops `shakenRaw` with the raw code declaring `rawShaken`:
// the call of `shakenRaw` goes once `pick` is inlined with `false`.
%%private(
  let shakenRaw = () => {
    module M = {
      %%raw(`var rawShaken = 1`)
    }
    trace->Array.push(0)
    trace->Array.push(0)
    1
  }

  let shakenCaller = () => shakenRaw() + shakenRaw()

  let pick = b =>
    if b {
      trace->Array.push(1)
      trace->Array.push(2)
      trace->Array.push(3)
      trace->Array.push(4)
      trace->Array.push(5)
      trace->Array.push(6)
      shakenCaller()
    } else {
      trace->Array.push(7)
      trace->Array.push(8)
      trace->Array.push(9)
      trace->Array.push(10)
      trace->Array.push(11)
      trace->Array.push(12)
      0
    }
)

let shaken = () => pick(false)
let rawShaken = G.rawShaken + 1

// The program reads `rawCache` as a global, but not in `fromParam`, so the
// parameter keeps its name and the raw snippet reads the parameter.
let cacheA = () => G.rawCacheObject["a"]

let fromParam = (rawCache: dict<int>, key: string): int => {
  ignore(rawCache)
  ignore(key)
  %raw(`rawCache[key]`)
}

// `rawRate` is a variable only in the function whose raw code declares it.
// Elsewhere it is a real global, and `rateParam` keeps its parameter's name for
// the raw snippet.
let rateDeclared = () => {
  module M = {
    %%raw(`var rawRate = 99`)
  }
  let read = () => {
    let rawRate = G.rawRate + 1
    rawRate * rawRate
  }
  read() + G.rawRate
}

let rateParam = (rawRate: int): int => {
  ignore(rawRate)
  let local: int = %raw(`rawRate`)
  local + G.rawRate
}

// `let` in raw code is in scope only in its block. After it, the name is the
// global again, not the toplevel binding.
let rawRate = Array.length([1, 2, 3])

let rateInBlock = condition => {
  let inBlock = []
  if condition {
    module M = {
      %%raw(`let rawRate = 99`)
    }
    inBlock->Array.push(G.rawRate)
    inBlock->Array.push(G.rawRate + 1)
  }
  (inBlock, G.rawRate, rawRate)
}

describe(__LOC__, () => {
  test("names declared by %%raw shadowed by bindings with the same name", () => {
    eq(__LOC__, local(), 4)
    eq(__LOC__, param(3), 19)
    eq(__LOC__, loop(), 35)
    eq(__LOC__, hoisted(), 84)
    eq(__LOC__, rawTop(), 3)
    eq(__LOC__, fromParam(dict{"a": 1}, "a"), 1)
    eq(__LOC__, cacheA(), 100)
    eq(__LOC__, rawPairs(), 12)
    eq(__LOC__, %raw(`rawPair$1()`), 50)
    eq(__LOC__, nested()(), 12)
    eq(__LOC__, mixed(), 8)
    eq(__LOC__, shaken(), 0)
    eq(__LOC__, rawShaken, 31)
    eq(__LOC__, rateDeclared(), 10099)
    eq(__LOC__, rateParam(3), 13)
    eq(__LOC__, rateInBlock(true), ([99, 100], 10, 3))
  })
})
