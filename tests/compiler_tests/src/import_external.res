@module("a")
external makeA: string = "default"

let f8 = import(makeA)

@module("b")
external makeB: string => unit = "default"

let f9 = import(makeB)

@val @scope("Math") @module("m") external scoped: float => float = "floor"

let f10 = import(scoped)

/* non-identity bindings get their FFI adaptation inside the import: the
 imported value honestly has the external's ReScript type */
@module("m") @variadic external sum: array<int> => int = "sum"
let f11 = import(sum)

@module("m") @return(nullable) external getUser: string => option<string> = "getUser"
let f12 = import(getUser)

/* an external with a relative path is exported as a value, but this file
 still imports its module directly */
@module("./m.js") @scope("Math") external relativeScoped: float => float = "floor"
let f13 = import(relativeScoped)

@module("./m.js") external relativeDefault: float => float = "default"
let f14 = import(relativeDefault)
