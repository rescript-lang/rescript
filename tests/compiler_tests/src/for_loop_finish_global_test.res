open Mocha
open Test_utils

/***
The temporaries a `for` loop holds its start and its end in are named after
the loop variable. A JS name the loop refers to may be the same; the temporary
must not capture it, as `let i_finish = i_finish()` would read the temporary
before it is initialized. Nor may it rely on reading the name through
`globalThis`: a function declared in this module's `%%raw` is no property of
it. The name may also be referred to by raw code only, in the end or in the
loop's body.
*/

%%raw(`
function End_finish() { return 1 }
function i_finish() { return 3 }
function j_start() { return 1 }
function k_finish() { return 2 }
function m_finish() { return 10 }
`)

@val external endFinish: unit => int = "End_finish"
@val external iFinish: unit => int = "i_finish"
@val external jStart: unit => int = "j_start"

let uppercaseExotic = () => {
  let fs = []
  for \"End" in 0 to endFinish() {
    fs->Array.push(() => \"End")
  }
  fs->Array.map(f => f())
}

let lowercase = () => {
  let fs = []
  for i in 2 to iFinish() {
    fs->Array.push(() => i)
  }
  fs->Array.map(f => f())
}

// The start runs before the end's statements, so it is held in a temporary.
let startBeforeStatements = g => {
  let fs = []
  for j in jStart() to {
    try g() catch {
    | _ => 0
    }
  } {
    fs->Array.push(() => j)
  }
  fs->Array.map(f => f())
}

let rawFinish = () => {
  let fs = []
  for k in 1 to (%raw(`k_finish()`): int) {
    fs->Array.push(() => k)
  }
  fs->Array.map(f => f())
}

let rawInBody = (xs: array<int>) => {
  let ys = []
  for m in 0 to Array.length(xs) - 1 {
    ys->Array.push(m + (%raw(`m_finish()`): int))
  }
  ys
}

describe(__MODULE__, () => {
  test("uppercase exotic loop variable", () => {
    eq(__LOC__, uppercaseExotic(), [0, 1])
  })
  test("lowercase loop variable", () => {
    eq(__LOC__, lowercase(), [2, 3])
  })
  test("start calling a raw function named like its temporary", () => {
    eq(__LOC__, startBeforeStatements(() => 3), [1, 2, 3])
  })
  test("raw end calling a raw function named like its temporary", () => {
    eq(__LOC__, rawFinish(), [1, 2])
  })
  test("raw body calling a raw function named like the end's temporary", () => {
    eq(__LOC__, rawInBody([5, 6]), [10, 11])
  })
})
