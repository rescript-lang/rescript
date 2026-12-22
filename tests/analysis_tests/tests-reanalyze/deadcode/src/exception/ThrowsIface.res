let lookup = x => x
external parseIface: string => int = "parseThrowing"

@throws(Not_found)
let implOnly = x => x > 0 ? x : throw(Not_found)

@throws([Not_found, Invalid_argument])
let narrowed = x =>
  if x > 0 {
    x
  } else if x < -10 {
    throw(Invalid_argument("x"))
  } else {
    throw(Not_found)
  }
