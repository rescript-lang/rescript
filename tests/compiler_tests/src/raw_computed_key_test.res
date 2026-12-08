// A computed key in a %raw object literal runs code, so the literal is kept
// even when its value is unused.

let ignored = () => {
  let _ = %raw(`({[console.log("ignored")]: 1})`)
  0
}

let named = () => {
  let unused = %raw(`({[console.log("named")]: 1})`)
  0
}

let inArray = () => {
  let _ = %raw(`[{[console.log("in array")]: 1}]`)
  0
}

%%private(let topLevel = %raw(`({[console.log("top level")]: 1})`))

// Object literals with plain keys and literal values are still dropped.
let plainKeys = () => {
  let _ = %raw(`({a: 1, "b": "x", 3: null, c: [1, -2], d: {e: undefined}})`)
  0
}

// Negating an object converts it to a primitive, which can throw.
let negatedObject = () => {
  let _ = %raw(`-({__proto__: null})`)
  0
}

// Other properties are kept as before: methods, getters, setters, spreads
// and shorthand properties naming a variable.
let otherProperties = () => {
  let _ = %raw(`({m() {}})`)
  let _ = %raw(`({get g() { return 1 }})`)
  let _ = %raw(`({set s(v) {}})`)
  let _ = %raw(`({...globalThis})`)
  let _ = %raw(`({globalThis})`)
  0
}
