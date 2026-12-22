type instance
type make = unit => instance

@new
external make: make = "N"

let f = () => make()
