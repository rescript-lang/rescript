# Individual module variants

`module-variants` is an opt-in list of recognised filename labels, local to
each package. For example:

```json
{
  "name": "example-app",
  "sources": [{"dir": "src", "subdirs": true}],
  "suffix": ".js",
  "package-specs": {"module": "esmodule", "in-source": true},
  "module-variants": ["android", "ios", "native", "mock"]
}
```

A family has one ordinary shared interface and one or more implementations:

```text
src/Device.resi
src/Device.android.res
src/Device.ios.res
src/Device.native.res   # optional named fallback
src/Device.res          # optional generic fallback
src/Device.test.res     # ordinary standalone source; test is not a label
```

All active implementations are independently checked against the shared
interface. They must be in the same source directory with matching base name,
case and source classification. Each family can implement only the labels it
needs. Labels match `[a-z][a-z0-9_-]*`; duplicates, `default`, compound
variant stems and variant-specific interfaces are not allowed.

Consumers refer to `Device`, not to an individual implementation. The compiler
emits the physical implementations (`Device.android.js`, `Device.ios.js`,
etc.) and generates the extensionless logical import `./Device`. A generic
`Device.js` exists only when there is a real `Device.res`. Ordinary imports
retain their configured suffix. The label array never selects an implementation.

## Resolver integration

Metro's platform resolver already searches platform-qualified JavaScript files
before the generic file. With the configuration above, its regular `js`
source extension suffices. For a project that instead configures a multi-part
suffix such as `.res.js`, include `res.js` in Metro's source extensions,
for example in a React Native Metro configuration:

```js
const {getDefaultConfig, mergeConfig} = require("@react-native/metro-config");
const defaults = getDefaultConfig(__dirname);
module.exports = mergeConfig(defaults, {
  resolver: {
    sourceExts: ["res.js", ...defaults.resolver.sourceExts],
  },
});
```

Metro can select `Device.ios.res.js`, then `Device.native.res.js`, then
`Device.res.js` for iOS. The equivalent search applies for Android. These
are runtime/bundler choices, not a compiler selection.

For a separate mock configuration, a Vite resolver can try the mock suffix
before the generic suffix:

```js
export default {
  resolve: {
    extensions: [".mock.js", ".js", ".mjs", ".ts", ".mts", ".jsx", ".tsx", ".json"],
  },
};
```

Use the ordinary configuration for normal builds. Be explicit about resolver
precedence: no match is a resolver error. Direct Node ESM does not search for
variant files from an extensionless relative import, and conditional package
exports alone do not redirect those internal relative imports.

## Build behavior

The shared interface is the logical compile contract. Its metadata deliberately
contains no implementation-derived constants, arities or purity assumptions.
Ordinary callers are compiled once, and individual implementations may still
be optimized internally. This trades cross-family inlining for correctness
under runtime selection. A family has no designated primary implementation.

Compile dependencies are scheduled separately for the interface and each
implementation. The acyclic logical-module policy includes all active
implementation dependencies, so a cycle that only exists when combining two
different targets can be rejected. Target-specific cycle analysis, grouping
and build-time selection are outside this feature.

Selecting any member using `rescript build --filter` selects its complete active
family. Formatting uses the physical files. Existing feature and production
activation still decides which sources are present; it does not select variants.
