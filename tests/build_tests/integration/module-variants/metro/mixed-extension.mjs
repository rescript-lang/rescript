import assert from "node:assert/strict";
import {mkdtempSync, rmSync, writeFileSync} from "node:fs";
import {tmpdir} from "node:os";
import {join} from "node:path";
import {fileURLToPath} from "node:url";
import {runInNewContext} from "node:vm";
import Metro from "metro";
import {getDefaultConfig, mergeConfig} from "metro-config";

const here = fileURLToPath(new URL(".", import.meta.url));
const root = mkdtempSync(join(tmpdir(), "metro-mixed-extensions-"));

try {
  // Plain JS/TS resolver fixtures, NOT compiler-generated code. Metro checks
  // The .ts files use the JS/TS syntax intersection to avoid adding a Babel
  // TypeScript-transform dependency to this resolver-only check.
  // extensions before platform suffixes, so migrating a single member of
  // either direction cannot be solved by one global sourceExts ordering.
  for (const [name, content] of Object.entries({
    "index.js": `import {value as first} from "./One";
      import {value as second} from "./Two";
      globalThis.result = first + ":" + second;`,
    "One.ios.ts": 'export const value = "one-ios-ts";',
    "One.res.js": 'export const value = "one-generic-res";',
    "Two.ts": 'export const value = "two-generic-ts";',
    "Two.ios.res.js": 'export const value = "two-ios-res";',
  })) {
    writeFileSync(join(root, name), content);
  }

  const defaults = await getDefaultConfig(root);
  const otherExtensions = defaults.resolver.sourceExts.filter(
    extension => extension !== "ts" && extension !== "res.js",
  );
  for (const [order, expected, resolved] of [
    [
      ["ts", "res.js"],
      "one-ios-ts:two-generic-ts",
      ["One.ios.ts", "Two.ts"],
    ],
    [
      ["res.js", "ts"],
      "one-generic-res:two-ios-res",
      ["One.res.js", "Two.ios.res.js"],
    ],
  ]) {
    const trace = [];
    const config = mergeConfig(defaults, {
      projectRoot: root,
      watchFolders: [root, here],
      maxWorkers: 1,
    transformer: {getTransformOptions: async () => ({transform: {experimentalImportSupport: true, inlineRequires: false}})},
      resolver: {
        sourceExts: [...order, ...otherExtensions],
        platforms: ["ios"],
        nodeModulesPaths: [join(here, "node_modules")],
        useWatchman: false,
        resolveRequest(context, moduleName, platform) {
          const resolution = context.resolveRequest(context, moduleName, platform);
          if (moduleName === "./One" || moduleName === "./Two") {
            trace.push(resolution.filePath.replaceAll("\\", "/").split("/").at(-1));
          }
          return resolution;
        },
      },
    });
    const bundle = await Metro.runBuild(config, {
      entry: join(root, "index.js"),
      platform: "ios",
      dev: false,
      minify: false,
    });
    const sandbox = {console, setTimeout, clearTimeout};
    runInNewContext(bundle.code, sandbox, {timeout: 10_000});
    assert.equal(sandbox.result, expected);
    assert.deepEqual([...new Set(trace)].sort(), [...resolved].sort());
    console.log(JSON.stringify({sourceExts: order, result: sandbox.result, resolved: trace}));
  }
} finally {
  rmSync(root, {recursive: true, force: true});
}
