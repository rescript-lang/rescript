// Loading this module has a side effect, so a module that uses it imports it
// even when every use is inlined.
%%raw(`globalThis.inlineShadowedImportLoaded = true`)

@inline
let double = x => x * 2
