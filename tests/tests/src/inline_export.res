// Used from inline_export_test.res: other modules inline @inline functions,
// without -bs-cross-module-opt.
@inline
let apply = (value, f) => f(value)

let ordinary = (value, f) => f(value)

@inline
let catchMessage = f =>
  try f() catch {
  | JsExn(e) => JsExn.message(e)
  | _ => None
  }
