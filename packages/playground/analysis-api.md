# Optional browser completion

`make playground` builds an optional, version-matched
`compiler-with-analysis.js` with both the compiler and typed completion APIs.
An interactive editor should load this instead of `compiler.js` in its worker.
A compiler-only playground can continue loading the smaller `compiler.js`.

```js
// Inside one worker; paths are relative to the selected playground bundle.
importScripts("compiler-with-analysis.js", "compiler-builtins/cmij.js");
// Also load cmij.js for each selected library.
const compiler = self.rescript_compiler.make();
const api = self.rescript_analysis;
if (api.api_version === "1" &&
    api.compiler_api_version === self.rescript_compiler.api_version) {
  const result = api.complete(source, line, character,
    openModules, experimentalFeatures, jsxPreserveMode);
}
```

The cursor is zero-based, with UTF-16 columns. The three configuration arguments
correspond to `open_modules`, `experimental_features`, and `jsx_preserve_mode`
from the compiler's configuration. The result is `null` or `{range, items}`,
where `range` is the identifier replacement range (UTF-16) and `items` are
standard LSP completion items. An editor should handle a candidate's own edits
and snippet format appropriately. Incomplete source uses the compiler's
recovered syntax and partial typed trees; no generated JavaScript is evaluated.

Dependency completions use the same public interface metadata (`.cmi`) already
loaded for compilation; no dependency typed-tree sidecars are needed. Source-only
documentation that is not retained in a public interface is not available in
the playground. This API provides completion, not file navigation or references.
