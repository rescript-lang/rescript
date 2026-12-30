// A pure module: a module that uses only its `@inline` constants does not
// import it.
@inline let value = 2
@inline let enabled = true
@inline let disabled = false
