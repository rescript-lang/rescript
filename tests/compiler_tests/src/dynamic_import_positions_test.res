open Mocha
open Test_utils

@module("mocha")
external testAsync: (string, unit => promise<unit>) => unit = "test"

// Top-level Pstr_eval (before any other root-level import of List)
let topLevelEvalPromise: ref<option<promise<int>>> = ref(None)

topLevelEvalPromise := Some(
  (
    async () => {
      module M = await List
      M.length(list{1, 2})
    }
  )(),
)

// Each case below is in its own module so none inherits a previously
// hoisted __List__ declaration from an earlier binding.

module AfterStatement = {
  let run = async () => {
    let steps = ref(0)
    steps := steps.contents + 1
    module M = await List
    steps.contents + M.length(list{1, 2})
  }
}

module AfterStatementInSwitch = {
  let run = async opt =>
    switch opt {
    | Some(xs) =>
      let prefix = ref(10)
      prefix := prefix.contents + 1
      module M = await List
      prefix.contents + M.length(xs)
    | None => 0
    }
}

module InCallbackArg = {
  let run = async () => {
    let results = await Promise.all(
      [list{1}, list{1, 2}]->Array.map(async xs => {
        module M = await List
        M.length(xs)
      }),
    )
    results
  }
}

module InRecordField = {
  type holder = {getLen: unit => promise<int>}

  let holder = {
    getLen: async () => {
      module M = await List
      M.length(list{1, 2, 3})
    },
  }
}

module InArrayElement = {
  let fns = [
    async () => {
      module M = await List
      M.length(list{1, 2})
    },
  ]
}

module InTupleElement = {
  let pair = (
    1,
    async () => {
      module M = await List
      M.length(list{1, 2, 3, 4})
    },
  )
}

module InTry = {
  let run = async () =>
    try {
      module M = await List
      M.length(list{1, 2})
    } catch {
    | _ => -1
    }
}

module InForLoop = {
  let run = async () => {
    let total = ref(0)
    for _ in 1 to 2 {
      module M = await List
      total := total.contents + M.length(list{1, 2})
    }
    total.contents
  }
}

module InWhileLoop = {
  let run = async () => {
    let i = ref(0)
    let total = ref(0)
    while i.contents < 2 {
      module M = await List
      total := total.contents + M.length(list{1, 2, 3})
      i := i.contents + 1
    }
    total.contents
  }
}

module InIfWithoutElse = {
  let run = async cond => {
    let out = ref(0)
    if cond {
      module M = await List
      out := M.length(list{1, 2})
    }
    out.contents
  }
}

module AfterOpen = {
  let run = async () => {
    open Option
    let base = getOr(Some(10), 0)
    module M = await List
    base + M.length(list{1, 2})
  }
}

module AfterLocalException = {
  let run = async () => {
    exception LocalExn
    ignore(LocalExn)
    module M = await List
    M.length(list{1, 2})
  }
}

module AfterPlainLocalModule = {
  let run = async () => {
    module O = Option
    module M = await List
    O.getOr(Some(1), 0) + M.length(list{1, 2})
  }
}

module AfterConstrainedImport = {
  module type OptionT = module type of Option

  let run = async () => {
    module O = await (Option: OptionT)
    module M = await List
    O.getOr(Some(5), 0) + M.length(list{1, 2})
  }
}

module NestedModuleEval = {
  let promise: ref<option<promise<int>>> = ref(None)

  promise := Some(
    (
      async () => {
        module M = await List
        M.length(list{1, 2, 3})
      }
    )(),
  )
}

module InPrivate = {
  %%private(
    let helper = async () => {
      module M = await List
      M.length(list{1, 2})
    }
  )

  let run = () => helper()
}

module InLocalModuleInsideFn = {
  let run = async () => {
    module Inner = {
      let get = async () => {
        module M = await List
        M.length(list{1, 2})
      }
    }
    await Inner.get()
  }
}

module InDefaultParam = {
  let run = async (
    ~get=async () => {
      module M = await List
      M.length(list{1, 2})
    },
  ) => await get()
}

module Shadow = {
  module List = Array
}

module AfterOpenShadowed = {
  let run = async () => {
    open Shadow
    module M = await List
    M.length([1, 2, 3])
  }
}

module AfterLocalAlias = {
  let run = async () => {
    module L = List
    module M = await L
    M.length(list{1, 2})
  }
}

module SignatureClean = {
  let f = async () => {
    module M = await List
    M.length(list{1})
  }

  module A = {
    let g = async () => {
      let n = ref(0)
      n := 1
      module M = await List
      n.contents + M.length(list{1})
    }
  }

  include A

  module B: module type of A = {
    let g = async () => 1
  }
}

module TwoModulesInOneItem = {
  let run = async () => {
    let base = ref(1)
    base := base.contents + 1
    module L = await List
    module O = await Option
    base.contents + L.length(list{1, 2}) + O.getOr(Some(10), 0)
  }
}

module ExprThenStructureImport = {
  let fromExpr = async () => {
    module M = await List
    M.length(list{1, 2})
  }

  module FromStruct = await List
  module FromStructAgain = await List

  let fromStruct = () => FromStruct.length(list{1, 2, 3}) + FromStructAgain.length(list{1})
}

module DeduplicatedAcrossBindings = {
  let first = async () => {
    let n = ref(1)
    n := n.contents + 1
    module M = await List
    n.contents + M.length(list{1})
  }

  let second = async () => {
    let n = ref(2)
    n := n.contents + 1
    module M = await List
    n.contents + M.length(list{1, 2})
  }
}

describe(__MODULE__, () => {
  testAsync("top-level Pstr_eval and nested module Pstr_eval", async () => {
    eq(__LOC__, 2, await Option.getOrThrow(topLevelEvalPromise.contents))
    eq(__LOC__, 3, await Option.getOrThrow(NestedModuleEval.promise.contents))
  })

  testAsync("after statement and in switch arm after statement", async () => {
    eq(__LOC__, 3, await AfterStatement.run())
    eq(__LOC__, 13, await AfterStatementInSwitch.run(Some(list{1, 2})))
  })

  testAsync("in callback, record, array, and tuple", async () => {
    eq(__LOC__, [1, 2], await InCallbackArg.run())
    eq(__LOC__, 3, await InRecordField.holder.getLen())
    let getFromArray = InArrayElement.fns->Array.getUnsafe(0)
    eq(__LOC__, 2, await getFromArray())
    let (_, getLen) = InTupleElement.pair
    eq(__LOC__, 4, await getLen())
  })

  testAsync("in try, for, while, and if without else", async () => {
    eq(__LOC__, 2, await InTry.run())
    eq(__LOC__, 4, await InForLoop.run())
    eq(__LOC__, 6, await InWhileLoop.run())
    eq(__LOC__, 2, await InIfWithoutElse.run(true))
    eq(__LOC__, 0, await InIfWithoutElse.run(false))
  })

  testAsync("after open, local exception, local module, and constrained import", async () => {
    eq(__LOC__, 12, await AfterOpen.run())
    eq(__LOC__, 2, await AfterLocalException.run())
    eq(__LOC__, 3, await AfterPlainLocalModule.run())
    eq(__LOC__, 7, await AfterConstrainedImport.run())
  })

  testAsync("in %%private, local module inside fn, default param, and deduplicated", async () => {
    eq(__LOC__, 2, await InPrivate.run())
    eq(__LOC__, 2, await InLocalModuleInsideFn.run())
    eq(__LOC__, 2, await InDefaultParam.run())
    eq(__LOC__, 3, await DeduplicatedAcrossBindings.first())
    eq(__LOC__, 5, await DeduplicatedAcrossBindings.second())
  })

  testAsync("local open shadowing and local module alias", async () => {
    eq(__LOC__, 3, await AfterOpenShadowed.run())
    eq(__LOC__, 2, await AfterLocalAlias.run())
  })

  testAsync(
    "nested module signature does not leak, two modules, expr then struct import",
    async () => {
      eq(__LOC__, 1, await SignatureClean.f())
      eq(__LOC__, 2, await SignatureClean.g())
      eq(__LOC__, 1, await SignatureClean.B.g())
      eq(__LOC__, 14, await TwoModulesInOneItem.run())
      eq(__LOC__, 2, await ExprThenStructureImport.fromExpr())
      eq(__LOC__, 4, ExprThenStructureImport.fromStruct())
    },
  )
})
