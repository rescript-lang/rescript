// A constant payload that differs from the value: a constant, with a warning.
@inline(3) let x = 4
// `never`: an ordinary value.
@inline(never) let y = 5
// Not a constant: an ordinary value.
@inline(sometimes) let z = 6
// The value repeated as the payload: a constant, without a warning.
@inline(7) let w = 7
// The same value spelled differently: no warning either.
@inline(1.0) let v = 1.00
let use = (x, y, z, w, v)
