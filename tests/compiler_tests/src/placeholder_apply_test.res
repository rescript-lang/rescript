open Mocha
open Test_utils

let add3 = (a, b, c) => `${a}${b}${c}`
let labelled = (~first, second) => `${first}${second}`

describe(__MODULE__, () => {
  test("puts the argument in the place of each _", () => {
    eq(__LOC__, add3(_, "b", "c")("a"), "abc")
    eq(__LOC__, add3(_, "b", _)("a"), "aba")
    eq(__LOC__, "a"->labelled(~first=_, "b"), "ab")
    eq(__LOC__, "b"->labelled(~first="a", _), "ab")
  })

  test("a nested call has its own _", () => {
    let apply = (f, x) => f(x)
    eq(__LOC__, apply(_, "c")(add3("a", "b", _)), "abc")
    eq(__LOC__, "c"->apply(add3("a", "b", _), _), "abc")
  })

  test("doesn't capture a variable with the name of the parameter", () => {
    let __x = "a"
    let __x_ = "b"
    eq(__LOC__, add3(__x, __x_, _)("c"), "abc")
  })

  test("partial application", () => {
    let f = "a"->add3("b", ...)
    eq(__LOC__, f("c"), "abc")
  })

  test("evaluates the other arguments on each call", () => {
    let count = ref(0)
    let next = () => {
      count := count.contents + 1
      count.contents
    }
    let add = (a, b) => a * 10 + b
    let f = add(_, next())
    eq(__LOC__, count.contents, 0)
    eq(__LOC__, f(0), 1)
    eq(__LOC__, f(0), 2)
    // the piped value comes first
    eq(__LOC__, next()->add(next(), _), 43)
  })

  test("the pipe operator as a function", () => {
    let pipe = \"->"(_, add3("b", "c", ...))
    eq(__LOC__, pipe("a"), "abc")
  })

  test("@this", () => {
    let joined = (self, separator) => self["first"] ++ separator ++ self["last"]
    let obj = {"first": "a", "last": "b", "joined": @this joined(_, "-")}
    let obj: {@meth "joined": unit => string} = Obj.magic(obj)
    eq(__LOC__, obj["joined"](), "a-b")
  })
})
