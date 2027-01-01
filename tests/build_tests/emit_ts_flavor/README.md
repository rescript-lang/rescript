# Experimental TypeScript emission flavors

`"compiler-flags": ["-bs-emit-ts-flavor", "microts"]` emits TypeScript
with PocketJS MicroTS's explicit numeric type imports. `standard` is the
existing `-bs-emit-ts` output. This is a type-emission profile, not a second
backend or a claim that arbitrary ReScript is admissible in MicroTS.

The profile resolves ReScript's existing `int` (and `char`) and `float`
through a generic numeric-type mapping, before the generator loses the
distinction. The same mapping is used for declarations and function
annotations. Imported types are represented as type references and printed
as inline type-only imports, so collisions with user-declared names do not
require special aliases. The standard mapping remains the default for
GenType and existing TS clients.

This deliberately does not change arithmetic, union representation, library
imports, JSX or compiler optimizations. Checked integer division uses the
ReScript runtime's exception behavior; MicroTS's idiv is not an equivalent.
Mixed string/object unions, polymorphic functions, host API bindings,
runtime imports and semantic differences such as aliasing and array bounds
are separate admission or lowering problems. Do not silently substitute
these operations. Future profiles can reuse the same numeric-type/import
mapping and extend it only with independently verified contracts.

The experimental selector is passed through existing compiler-flags so build
configuration changes participate in normal incremental invalidation. The
test verifies switching profiles without cleaning, exact standard-output
preservation, unchanged executable bodies, and numeric/exception semantics.

Top-level numeric record constants whose source annotation is lost by the
existing emitter can also fail MicroTS strict admission. Use a typed
function returning the record in this fixture; retaining annotations for
optimized exported values is a separate generic emitter improvement.
