@deprecated("Use int") type t = int

// One deprecation warning: the annotation is read once.
@inline let x: t = 3

// None: the binding's own @warning applies to its annotation.
@warning("-3") @inline let y: t = 4
