// Warning 102 is reported while translating, outside type checking. Each
// attribute below must still apply to it: only `reported1`, `reported2` and
// `reported3` are reported.

@warning("-102")
module OnModule = {
  let silenced = [1] == [2]
}

@warning("-102")
module rec OnRecModule: {
  let silenced: bool
} = {
  let silenced = [1] == [2]
}

@warning("-102")
include {
  let silencedInclude = [1] == [2]
}

let silencedConstraint = @warning("-102") ([1] == [2]: bool)

@warning("-102")
ignore([1] == [2])

// The innermost attribute wins
let reported1 = @warning("-102") ({(@warning("+102") ([1] == [2]: bool))}: bool)
let silencedInnermost = @warning("+102") ({(@warning("-102") ([1] == [2]: bool))}: bool)

let reported2 = [1] == [2]

@@warning("-102")

let silencedFloating = [1] == [2]

module Inner = {
  @@warning("+102")
  let reported3 = [1] == [2]
}

let silencedAfterInner = [1] == [2]
