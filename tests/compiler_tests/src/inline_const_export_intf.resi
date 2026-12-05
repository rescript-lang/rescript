// The interface decides which constants are exported, and which are inlined
// in other modules: `hidden` is read from the module, `kept` is inlined.
let hidden: int
@inline(2) let kept: int
let after: int
