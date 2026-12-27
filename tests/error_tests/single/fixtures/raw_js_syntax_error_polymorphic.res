// The parser rejects the JavaScript, but it is still a function, so its type
// is generalized
let f = %ffi(`(x) => { return x +; }`)

let pair = (f(1), f("a"))
