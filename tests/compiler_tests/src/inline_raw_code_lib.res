// Used by inline_raw_code_test.res. Raw code reads names that exist only in
// this module or in the function around it.
%%raw(`function rawCodeHelper(a) { return a * 2 }`)

@warning("-113") @inline
let callsHelper = (): int => %raw(`rawCodeHelper(21)`)

@warning("-113") @inline
let readsParameter = (x: int): int => %raw(`x + 1`)

@warning("-113") @inline
let returnsClosure = (x: int): (int => int) => %raw(`y => x + y`)

@warning("-113") @inline
let computedKey = (key: string): dict<int> => %raw(`{[key]: 1}`)

// A literal names nothing, so other modules inline it.
@inline
let literal = (): int => %raw(`3`)
