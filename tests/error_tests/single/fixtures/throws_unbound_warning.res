type t = NotAnException

@throws(Missing)
let f = () => 1

@throws([Not_found, NotAnException])
external g: int => int = "g"

@throws
let h = () => 2

// Warned once, though the pattern binds two names
@throws(AlsoMissing)
let (p, q) = (1, 2)

@warning("-114") @throws(Silenced)
let quiet = () => 3

// A lowercase name is never an exception: no warning
@throws(genericException)
let lower = () => 4

// An extensible variant's constructor is not an exception
type ext = ..
type ext += Ext

@throws(Ext)
let notExn = () => 5

// An empty name names nothing: no crash, no warning
@throws("")
let empty = () => 6

@throws("Lib.")
let trailingDot = () => 7
