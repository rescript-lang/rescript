# Optional browser completion

`make playground` also builds an optional, version-matched `analysis-engine.js`
using the native editor's completion engine. Load it in its own Web Worker,
only when completion is needed. A compiler-only playground does not load it.

```js
// Inside a worker; paths are relative to the selected playground bundle.
importScripts("analysis-engine.js", "compiler-builtins/cmij.js", "compiler-builtins/analysis.js");
// Also load cmij.js and analysis.js for each selected library.
const api = self.rescript_analysis;
if (api.api_version === "1" && api.version === compilerVersion) {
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
Only the libraries whose metadata is loaded are available to analysis.
