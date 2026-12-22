// Only a global must be an identifier, and not a keyword unless the keyword is
// an expression: the other properties of @scope are read with a computed
// access when they need one.

type t

// Properties after the global
@val @scope(("lib", "foo-bar", "class")) external afterGlobal: int = "afterGlobal"

// A global property that no identifier can name
@val @scope(("globalThis", "foo-bar")) external onGlobalThis: int = "onGlobalThis"

// A path of identifiers, as an external's own name may be
@val @scope("process.env") external nodeEnv: string = "NODE_ENV"

// Meta properties start with a keyword, but are no globals, also when the
// property after the keyword is the external's own name
@val @scope(("import", "meta")) external url: string = "url"
@val @scope("import") external meta: t = "meta"
@val @scope("new") external newTarget: Nullable.t<t> = "target"
@val @scope("import.meta") external env: t = "env"
@val @scope("new.target") external newTargetName: string = "name"

// Keywords that are expressions themselves
@val @scope("this") external onThis: int = "onThis"
@val @scope("eval") external evalName: string = "name"
@val @scope("arguments") external argumentCount: int = "length"
@val @scope("null") external onNull: int = "onNull"
@val @scope("true") external onTrue: int = "onTrue"
@val @scope("false") external onFalse: int = "onFalse"
@new @scope("this") external makeOnThis: unit => t = "Klass"

// Properties of a module
@module("lib") @scope(("foo-bar", "class")) external ofModule: int = "ofModule"
@module("lib") @new @scope("foo-bar") external make: unit => t = "Klass"
@scope(("class", "foo-bar")) @module("lib") external moduleAfterScope: int = "moduleAfterScope"
@module("lib") @val @scope(("foo-bar", "class")) external moduleValue: int = "moduleValue"

// Properties of the object an external is called on
@send @scope(("class", "foo-bar")) external send: (t, int) => unit = "send"
@get @scope("foo-bar") external get: t => int = "get"
@set @scope("class") external set: (t, int) => unit = "set"
@get_index @scope("foo-bar") external getIndex: (t, int) => int = ""

let values = () => (
  afterGlobal,
  onGlobalThis,
  nodeEnv,
  url,
  meta,
  onThis,
  evalName,
  onNull,
  onTrue,
  onFalse,
  makeOnThis(),
  env,
  ofModule,
  moduleAfterScope,
  moduleValue,
)

// `new.target` and `arguments` belong to a function
let calledWithNew = () => newTarget
let constructorName = () => newTargetName
let countArguments = () => argumentCount

let calls = t => {
  send(make(), get(t))
  set(t, getIndex(t, 0))
}
