@inline
let identity = x => x

let eliminated = x => @tailcall identity(x)

let twice = (f, x) => {
  @inline
  let call = y => @tailcall f(y)
  call(x) + call(x + 1)
}
