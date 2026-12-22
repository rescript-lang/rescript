# Metro module-variant smoke test

This is an opt-in integration test using a pinned real Metro JavaScript bundler;
it does not require the Android SDK, Xcode, React Native, or an emulator. It is
not part of the lightweight build-system suite.

From the repository root, after building the compiler and runtime:

```sh
export RESCRIPT_EXECUTABLE="$PWD/packages/@rescript/linux-x64/bin/rescript.exe"
npm ci --prefix tests/build_tests/integration/module-variants/metro --ignore-scripts
npm test --prefix tests/build_tests/integration/module-variants/metro
```

Set the executable to the appropriate platform package, and set
`RESCRIPT_RUNTIME` if you use an executable outside the normal package layout.

The fixture uses the multi-part `.res.js` suffix, which Metro recognizes via
`resolver.sourceExts`. For each of Android, iOS and web, the test executes Metro's
actual JS bundle and checks the selected modules, including `.native` fallback.
Neither family has an unsuffixed implementation. It also checks the generated
consumer import paths and the compiler's physical tagged source maps.

This verifies JavaScript bundle selection, not a native application build.
