// Inlined by inline_assign_cross_module_test.res: the handler binds the
// exception, which each inlined copy renames.
@inline
let orDefault = (f, default) =>
  try f() catch {
  | _ => default
  }
