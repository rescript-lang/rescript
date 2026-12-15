- Fix `Array.get`, `Array.at`, `Array.pop`, `Array.shift`, `Array.find`, `Array.findLast` (and their `WithIndex`
  variants), `Dict.get`, `Map.get` and `WeakMap.get` returning `None` for a present value that is `None` or `()`.
  Where the element type could hold `undefined`, such as an option or a type variable, a call checks presence first;
  other element types keep the plain JS access. Externals opt in with `@checked(name)`, naming a value of the same
  module and type that the compiler calls instead. https://github.com/rescript-lang/rescript/issues/9233
