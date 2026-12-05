// Used from inline_export_test.res: other modules inline @inline functions.
@inline
let apply = (value, f) => f(value)

let ordinary = (value, f) => f(value)

@inline
let catchMessage = f =>
  try f() catch {
  | JsExn(e) => JsExn.message(e)
  | _ => None
  }

// Option.map returns an option<int> here, so its inlined copy builds the Some
// without wrapping, and another module that inlines this function gets that
// body.
@inline
let mapPair = (o: option<int>, f: int => int) => {
  let r = o->Option.map(f)
  (r, 1)
}
