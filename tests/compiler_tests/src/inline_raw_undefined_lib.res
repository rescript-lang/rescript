// `undefined` is a variable in JavaScript, which this module shadows.
%%raw(`const undefined = 42`)

@warning("-113") @inline
let readsUndefined = (): int => %raw(`undefined`)

@warning("-113") @inline
let readsEscapedUndefined = (): int => %raw(`und\u0065fined`)

// A string, so it is inlined.
@inline
let undefinedText = (): string => %raw(`"undefined"`)

@warning("-113") @inline
let readsNestedUndefined = (): array<int> => %raw(`[1, undefined]`)
