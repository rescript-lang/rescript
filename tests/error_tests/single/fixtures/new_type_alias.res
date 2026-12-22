type instance
type make = (int, int) => instance

@new
external make: make = "N"

let f = x => make(x, x)
