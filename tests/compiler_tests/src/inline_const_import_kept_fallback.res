// The guard is always true, so the last case is dropped for 1, but it is kept
// for other values and the library is imported.
let value = x =>
  switch x {
  | 1 if Inline_const_import_pure_lib.enabled => 0
  | _ => Inline_const_import_lib.int
  }
