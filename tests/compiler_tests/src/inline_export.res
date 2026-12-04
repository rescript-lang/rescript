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

// The call to Option.map reads parameters, so it is inlined only when this
// module is compiled to JavaScript: the exported body keeps the call and its
// mark, and another module that inlines this function returns the Some
// without wrapping too.
@inline
let mapPair = (o: option<int>, f: int => int) => {
  let r = o->Option.map(f)
  (r, 1)
}
