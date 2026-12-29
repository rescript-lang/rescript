// Loading this module has a side effect, so a module that uses only its
// `@inline` constants still imports it.
%%raw(`globalThis.inlineConstImportLibLoaded = true`)

@inline let int = 1
@inline let string = "s"
@inline let float = 1.5
@inline let flag = true
