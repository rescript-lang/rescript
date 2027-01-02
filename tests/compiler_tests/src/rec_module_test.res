open Mocha
open Test_utils

module rec A: {
  let even: int => bool
} = {
  let even = n =>
    if n == 0 {
      true
    } else if n == 1 {
      false
    } else {
      B.odd(n - 1)
    }
}
and B: {
  let odd: int => bool
} = {
  let odd = n =>
    if n == 1 {
      true
    } else if n == 0 {
      false
    } else {
      A.even(n - 1)
    }
}

module rec AA: {
  let even: int => bool
  let x: unit => int
} = {
  let even = n =>
    if n == 0 {
      true
    } else if n == 1 {
      false
    } else {
      BB.odd(n - 1)
    }

  let x = () => BB.y() + 3
}
and BB: {
  let odd: int => bool
  let y: unit => int
} = {
  let odd = n =>
    if n == 1 {
      true
    } else if n == 0 {
      false
    } else {
      AA.even(n - 1)
    }

  let y = () => 32
}

module rec Even: {
  type t = Zero | Succ(Odd.t)
} = {
  type t = Zero | Succ(Odd.t)
}
and Odd: {
  type t = Succ(Even.t)
} = {
  type t = Succ(Even.t)
}

/* The JavaScript names of these members differ from their ReScript names:
   `delete` and `new` are reserved words, `Object` and `Map` are globals,
   `my-fn` isn't an identifier, and `\"Upper"` drops its quotes. */
let twice = @inline(never) (f, x) => f(f(x))

/* The runtime initializes this module, because `my-fn` is the result of a
 partial application and not a function definition. */
module rec EscapedValues: {
  let delete: int => int
  let \"my-fn": int => int
  let \"Upper": int => int
  @inline("constant") let new: string
} = {
  let delete = x => x + 1
  let \"my-fn" = twice(x => x + 1, ...)
  let \"Upper" = x => x + 3
  @inline let new = "constant"
}
and EscapedValuesUser: {
  let callAll: int => (int, int, int)
} = {
  let callAll = x => (EscapedValues.delete(x), EscapedValues.\"my-fn"(x), EscapedValues.\"Upper"(x))
}

module type HasNew = {
  let new: string
}

let getNew = @inline(never) (module(M: HasNew)) => M.new

/* The runtime initializes this module, because it has submodules. */
module rec EscapedModules: {
  module Object: {
    let f: int => int

    module Map: {
      let delete: int => int
    }
  }
} = {
  module Object = {
    let f = x => x <= 0 ? 0 : EscapedModulesUser.f(x - 1)

    module Map = {
      let delete = x => x + 1
    }
  }
}
and EscapedModulesUser: {
  let f: int => int
} = {
  let f = x => EscapedModules.Object.f(x) + EscapedModules.Object.Map.delete(x)
}

describe(__MODULE__, () => {
  test("test1", () => {
    eq(__LOC__, (true, true, false, false), (A.even(2), AA.even(4), B.odd(2), BB.odd(4)))
  })

  test("test2", () => {
    eq(__LOC__, BB.y(), 32)
  })

  test("test3", () => {
    eq(__LOC__, AA.x(), 35)
  })

  test("test4 - A.even", () => {
    eq(__LOC__, true, A.even(2))
  })

  test("test4 - AA.even", () => {
    eq(__LOC__, true, AA.even(4))
  })

  test("test5", () => {
    eq(__LOC__, false, B.odd(2))
  })

  test("values whose JavaScript names are escaped", () => {
    eq(__LOC__, EscapedValuesUser.callAll(3), (4, 5, 6))
  })

  test("an inline constant whose JavaScript name is escaped", () => {
    eq(__LOC__, getNew(module(EscapedValues)), "constant")
  })

  test("submodules whose JavaScript names are escaped", () => {
    eq(__LOC__, EscapedModulesUser.f(2), 6)
    eq(__LOC__, EscapedModules.Object.Map.delete(1), 2)
  })
})

/* A recursive module whose signature has no fields still has to run its right
   hand side: the shape is empty, so no runtime dummy is created and nothing is
   patched, but the effects must survive. Both calls below have to appear in the
   generated output. */
let effects = ref(list{})
let record = s => effects := list{s, ...effects.contents}

module rec EmptySig: {} = {
  let () = record("empty signature")
}
and WithField: {
  let n: int
} = {
  let () = record("with field")
  let n = 1
}
