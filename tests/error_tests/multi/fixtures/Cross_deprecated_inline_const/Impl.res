/** The old limit. */
@deprecated("Use newLimit instead") @inline
let limit = 10

// Uses in the same module do not warn, as for any `let`.
let doubled = limit * 2
