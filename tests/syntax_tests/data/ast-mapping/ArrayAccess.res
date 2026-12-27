let a = xs[0]
let b = @attr xs[i + 1]
let c = xs[0][1].field
let d = {xs}[(i :> int)]
let e = xs->fns[0](1)

xs[0] = 1
xs[0][1] = ys[2]
@attr (xs[0] = 1)
(xs[0] = 1)->ignore

// calls written by hand stay calls
let f = Array.get(xs, 0)
let g = Array.get(_, 0)
Array.set(xs, 0, 1)
