// A binding's @warnerror makes warning 113 an error for that value,
// for @inline on the function, and for a functor.
let rec helper = x => x > 10 ? x : helper(x + 1)
@warnerror("+113") @inline let usesHelper = x => helper(x) + 1
@warnerror("+113") let onFunction = {@inline x => helper(x) + 2}
@inline let constrained = (@warnerror("+113") x => helper(x) + 3: int => int)

module type S = {
  let v: int
}

@warnerror("+113") @inline
module Make = (X: S) => {
  let w = helper(X.v)
}
