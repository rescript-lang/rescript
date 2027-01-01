// The guard is always false, so the case that uses the library is kept and
// the library is imported.
let value = f =>
  try f() catch {
  | _ if Inline_const_import_pure_lib.disabled => 0
  | _ => Inline_const_import_lib.int
  }
