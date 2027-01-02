type e = exn = ..
type e += X({@as("Error") x: int})

let f = () => throw(X({x: 1}))
