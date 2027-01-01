open Mocha
open Test_utils

@module("mocha")
external testAsync: (string, unit => promise<unit>) => unit = "test"

let getIncrement = async () => x => x + 1

/* `await` on the right of a pipe is evaluated to a function, which is then
 called, like any other expression that isn't a call itself */
let pipeIntoAwaited = async () => 2->(await getIncrement())

let pipeIntoAwaitedIdent = async (p: promise<int => int>) => 2->(await p)

let nested = async (p: promise<promise<int>>) => await await p

let inOperators = async (a, b) => (await a) + (await b)

describe(__MODULE__, () => {
  testAsync("pipe into an awaited function", async () => {
    eq(__LOC__, 3, await pipeIntoAwaited())
    eq(__LOC__, 3, await pipeIntoAwaitedIdent(getIncrement()))
  })
  testAsync("await of an await", async () => {
    eq(__LOC__, 4, await nested(Promise.resolve(Promise.resolve(4))))
  })
  testAsync("await in operators", async () => {
    eq(__LOC__, 3, await inOperators(Promise.resolve(1), Promise.resolve(2)))
  })
})
