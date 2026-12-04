// Calls a function of inline_late_alias_lib.res with its own parameters, so
// inlining it waits until this wrapper is itself inlined.
@inline
let countUpWrapped = (p: int, n: int) => Inline_late_alias_lib.countUp(p, n)
