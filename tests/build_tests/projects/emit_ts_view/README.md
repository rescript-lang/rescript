# Experimental TSX view emission

This fixture combines the existing JSX preserve mode and the MicroTS numeric
profile with `-bs-emit-ts-view App`. The latter selects one compilation unit
by module name. Other units retain typed model emission, including named imports
for eligible external module members under the MicroTS profile. The selected ESM
unit must export only a synchronous `default` function with preserved JSX.

The view uses named external imports and a default function declaration. It
keeps inferred JSX return typing, typed parameters and private type declarations.
Static class strings that can be represented verbatim use quoted JSX attributes
(including arbitrary-value CSS utilities); true boolean attributes use bare JSX
syntax. The unused Solid JSX runtime import is omitted because the downstream
AOT backend analyzes the JSX
directly. Unsupported module namespace values, raw JS, unpreserved JSX, extra
runtime declarations, overloads and side-effect-only imports are rejected.
This is a constrained AOT view experiment; it does not promise general Solid
reactivity, arbitrary component forms or valid MicroTS semantics for every view.
The reactive evaluation preservation proposal #9614 is separate.

The build test checks actual output, annotated exported constants, named external
model imports, isolation from a numeric model, flag switching and rejection of an
unsupported view. End-to-end PocketJS validation is separate from the compiler
regression suite.
