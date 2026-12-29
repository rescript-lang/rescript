let a = f(_, 1)
let b = f(~a=_, ~b=?_, _)
let c = @attr f(_, 1, ...)
let d = f(_, g(_, h(_)))
let e = f(_)(_)
let i = x->f(1, _)->g(~a=_, 2)
let j = f(y => y, _)
let k = f(__x, _)

// functions written by hand stay functions
let l = __x => f(__x, 1)
let m = async __x => f(__x, 1)
let n = x => f(x, 1)
