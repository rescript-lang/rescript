open Mocha
open Test_utils

/***
The temporary a `for` loop binds its end to in the loop header is named after
the loop variable. A JS global the end refers to may have the same name; the
temporary must not capture it, as `let i_finish = i_finish()` would read the
temporary before it is initialized.
*/

%%raw(`
function End_finish() { return 1 }
function i_finish() { return 3 }
`)

@val external endFinish: unit => int = "End_finish"
@val external iFinish: unit => int = "i_finish"

// At the toplevel, before any function that refers to the globals. Inside
// such a function, and after it, the printer already gives the temporary a
// `$N` suffix, as the globals a function refers to are added to the scope.
let toplevelUppercaseExotic = []
for \"End" in 0 to endFinish() {
  toplevelUppercaseExotic->Array.push(() => \"End")
}

let toplevelLowercase = []
for i in 2 to iFinish() {
  toplevelLowercase->Array.push(() => i)
}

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

describe(__MODULE__, () => {
  test("uppercase exotic loop variable", () => {
    eq(__LOC__, uppercaseExotic(), [0, 1])
  })
  test("lowercase loop variable", () => {
    eq(__LOC__, lowercase(), [2, 3])
  })
  test("uppercase exotic loop variable at the toplevel", () => {
    eq(__LOC__, toplevelUppercaseExotic->Array.map(f => f()), [0, 1])
  })
  test("lowercase loop variable at the toplevel", () => {
    eq(__LOC__, toplevelLowercase->Array.map(f => f()), [2, 3])
  })
})
