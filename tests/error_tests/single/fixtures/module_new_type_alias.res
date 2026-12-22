type instance
type make = (int, int) => instance

@module @new
external make: make = "n-module"

let f = x => make(x, x)
