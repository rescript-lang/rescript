// Inlined by inline_guard_raise_test.res. A top-level binding guarded by a
// raising branch must still split into the guard and the function binding so
// `@inline` exports remain inlineable across modules.
@inline(never)
let shouldThrow = () => false

exception GuardFailed

let addOne = if shouldThrow() {
  throw(GuardFailed)
} else {
  @inline a => a + 1
}
