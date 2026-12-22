// A function value that other modules read as a field of this module, which
// the JS tree has as a qualified variable rather than a property access.
// Called detached it returns "[object Undefined]", and called on the module
// "[object Module]".
type fn = unit => string
@val external toString: fn = "Object.prototype.toString"
let m = toString
