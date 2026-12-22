open Mocha
open Test_utils

@module("mocha")
external testAsync: (string, unit => promise<unit>) => unit = "test"

type receiver = {name: string}

@send
external call1: (@this (receiver, 'a) => promise<'b>, receiver, 'a) => promise<'b> = "call"

let awaitPromise =
  @this async (self: receiver, x: promise<int>) => {
    let v = await x
    self.name ++ Int.toString(v)
  }

let awaitBraced = {
  @this async (self: receiver, x: promise<int>) => {
    let v = await x
    self.name ++ Int.toString(v)
  }
}

let awaitWithDirective =
  @this @directive("'use server'") async (self: receiver, x: promise<int>) => {
    let v = await x
    self.name ++ Int.toString(v)
  }

let awaitDynamicImport =
  @this async (self: receiver, xs: list<int>) => {
    module L = await List
    self.name ++ Int.toString(L.length(xs))
  }

let words: unit => AsyncGenerator.t<string, unit, unit> = %raw(`async function* () {
  yield "a"
  yield "b"
}`)

let forAwaitMethod =
  @this async (self: receiver, xs: AsyncGenerator.t<string, unit, unit>) => {
    let out = ref(self.name)
    for await s of xs {
      out := out.contents ++ ":" ++ s
    }
    out.contents
  }

describe(__MODULE__, () => {
  testAsync("await in @this async function", async () => {
    eq(__LOC__, "n41", await awaitPromise->call1({name: "n"}, Promise.resolve(41)))
  })

  testAsync("await in braced @this async function", async () => {
    eq(__LOC__, "b7", await awaitBraced->call1({name: "b"}, Promise.resolve(7)))
  })

  testAsync("await in @this @directive async function", async () => {
    eq(__LOC__, "d3", await awaitWithDirective->call1({name: "d"}, Promise.resolve(3)))
  })

  testAsync("dynamic module import in @this async function", async () => {
    eq(__LOC__, "len2", await awaitDynamicImport->call1({name: "len"}, list{1, 2}))
  })

  testAsync("for await in @this async function", async () => {
    eq(__LOC__, "p:a:b", await forAwaitMethod->call1({name: "p"}, words()))
  })
})
