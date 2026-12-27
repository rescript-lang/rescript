// Used by inline_raw_declared_test.res. An external without @module reads
// what this module's %%raw code declares under its name.
%%raw(`
function rawDeclaredHelper(a) { return a * 2 }
const rawDeclaredObject = { nested: { triple: a => a * 3, quadruple: a => a * 4 } }
const rawDeclaredConstant = 7
class RawDeclaredClass { constructor(a) { this.value = a } }
`)

@val external helper: int => int = "rawDeclaredHelper"
@val @scope(("rawDeclaredObject", "nested")) external triple: int => int = "triple"

@val external quadruple: int => int = "rawDeclaredObject.nested.quadruple"
@val external constant: int = "rawDeclaredConstant"

type instance = {value: int}
@new external make: int => instance = "RawDeclaredClass"

@warning("-113") @inline
let callsHelper = x => helper(x)

@warning("-113") @inline
let callsScoped = x => triple(x)

@warning("-113") @inline
let callsPath = x => quadruple(x)

@warning("-113") @inline
let readsConstant = () => constant

@warning("-113") @inline
let makesInstance = x => make(x).value

// A real global: other modules inline it.
@val external parseFloat: string => float = "parseFloat"

@inline
let callsGlobal = x => parseFloat(x)
