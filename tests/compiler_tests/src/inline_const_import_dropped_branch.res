// The branches that use the library are dropped, so it isn't imported, just as
// for a value that isn't `@inline`.
let ifFalse = if false {
  Inline_const_import_lib.int
} else {
  0
}

let ifTrue = if true {
  0
} else {
  Inline_const_import_lib.int
}

let nested = if false {
  if true {
    Inline_const_import_lib.int
  } else {
    0
  }
} else {
  1
}

let ifFalseWithoutElse = () =>
  if false {
    ignore(Inline_const_import_lib.int)
  }

let falseGuard = x =>
  switch x {
  | 1 if false => Inline_const_import_lib.int
  | _ => 0
  }

let caseAfterTrueGuard = x =>
  switch x {
  | _ if Inline_const_import_pure_lib.enabled => 0
  | _ => Inline_const_import_lib.int
  }

let catchAfterTrueGuard = f =>
  try f() catch {
  | _ if Inline_const_import_pure_lib.enabled => 0
  | _ => Inline_const_import_lib.int
  }
