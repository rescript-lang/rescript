import assert from "node:assert/strict";
import {spawnSync} from "node:child_process";
import {cpSync, existsSync, mkdtempSync, readFileSync, rmSync} from "node:fs";
import {tmpdir} from "node:os";
import {join, resolve} from "node:path";
import {fileURLToPath} from "node:url";
import {runInNewContext} from "node:vm";
import Metro from "metro";
import {getDefaultConfig, mergeConfig} from "metro-config";

const here = fileURLToPath(new URL(".", import.meta.url));
const executable = process.env.RESCRIPT_EXECUTABLE;
assert(executable, "Set RESCRIPT_EXECUTABLE to the built ReScript executable.");
const binary = resolve(executable);
const root = mkdtempSync(join(tmpdir(), "rescript-metro-variants-"));

const platforms = [
  ["android", "android", "native", "android:native-target:ok-ordinary"],
  ["ios", "ios", "native", "ios:native-target:ok-ordinary"],
  ["web", "native", "web", "native:web-target:ok-ordinary"],
];

function mapSources(map) {
  return map.sources ?? map.sections?.flatMap(section => mapSources(section.map)) ?? [];
}

function includesSource(map, module, label) {
  const stem = `src/${module}${label ? "." + label : ""}.res`;
  return mapSources(map).some(source => {
    const normalized = source.replaceAll("\\", "/");
    return normalized.endsWith(stem) || normalized.endsWith(stem + ".js");
  });
}

try {
  cpSync(join(here, "fixture"), root, {recursive: true});
  const result = spawnSync(binary, ["build"], {
    cwd: root,
    encoding: "utf8",
    timeout: 60_000,
    env: process.env,
  });
  assert.ifError(result.error);
  assert.equal(result.status, 0, `${result.stdout}\n${result.stderr}`);

  for (const [module, variants] of [
    ["Device", ["android", "ios", "native"]],
    ["Target", ["native", "web"]],
  ]) {
    assert(!existsSync(join(root, "src", `${module}.res.js`)), "No synthesized default");
    for (const label of variants) {
      const file = join(root, "src", `${module}.${label}.res.js`);
      assert(existsSync(file), `Missing ${file}`);
      const map = JSON.parse(readFileSync(file + ".map", "utf8"));
      assert(
        map.sources.some(source => source.replaceAll("\\", "/").endsWith(`${module}.${label}.res`)),
        `Expected physical tagged ReScript source in ${file}.map`,
      );
    }
  }
  const consumer = readFileSync(join(root, "src", "App.res.js"), "utf8");
  assert.match(consumer, /from ["']\.\/Device["']/);
  assert.match(consumer, /from ["']\.\/Target["']/);
  assert.match(consumer, /from ["']\.\/Ordinary\.res\.js["']/);

  const traces = [];
  const defaults = await getDefaultConfig(root);
  const config = mergeConfig(defaults, {
    projectRoot: root,
    watchFolders: [root, here],
    maxWorkers: 1,
    transformer: {getTransformOptions: async () => ({transform: {experimentalImportSupport: true, inlineRequires: false}})},
    resolver: {
      sourceExts: [...defaults.resolver.sourceExts, "res.js"],
      platforms: ["android", "ios", "web"],
      nodeModulesPaths: [join(here, "node_modules")],
      useWatchman: false,
      resolveRequest(context, moduleName, platform) {
        const resolution = context.resolveRequest(context, moduleName, platform);
        if (["./Device", "./Target", "./Ordinary.res.js"].includes(moduleName)) {
          traces.push({moduleName, platform, path: resolution.filePath});
        }
        return resolution;
      },
    },
  });
  const checked = [];
  for (const [platform, device, target, expected] of platforms) {
    traces.length = 0;
    const bundle = await Metro.runBuild(config, {
      entry: join(root, "index.js"),
      platform,
      dev: false,
      minify: false,
      sourceMap: true,
    });
    const map = typeof bundle.map === "string" ? JSON.parse(bundle.map) : bundle.map;
    assert(mapSources(map).length > 0, "Metro did not return a source map");
    assert(includesSource(map, "Device", device), `Missing selected Device.${device}`);
    assert(includesSource(map, "Target", target), `Missing selected Target.${target}`);
    assert(includesSource(map, "Ordinary", ""), "Missing ordinary module");
    for (const other of ["android", "ios", "native"].filter(label => label !== device)) {
      assert(!includesSource(map, "Device", other), `Metro bundled unselected Device.${other}`);
    }
    for (const other of ["native", "web"].filter(label => label !== target)) {
      assert(!includesSource(map, "Target", other), `Metro bundled unselected Target.${other}`);
    }
    for (const [moduleName, filename] of [
      ["./Device", `Device.${device}.res.js`],
      ["./Target", `Target.${target}.res.js`],
      ["./Ordinary.res.js", "Ordinary.res.js"],
    ]) {
      assert(
        traces.some(trace =>
          trace.moduleName === moduleName &&
          trace.platform === platform &&
          trace.path?.replaceAll("\\", "/").endsWith("/" + filename)
        ),
        `Metro resolver did not select ${filename}: ${JSON.stringify(traces)}`,
      );
    }
    const sandbox = {console, setTimeout, clearTimeout};
    runInNewContext(bundle.code, sandbox, {timeout: 10_000});
    assert.equal(sandbox.__moduleVariantsResult, expected, `Wrong ${platform} runtime output`);
    checked.push({
      platform,
      result: sandbox.__moduleVariantsResult,
      selected: [`Device.${device}`, `Target.${target}`],
    });
  }
  console.log(JSON.stringify({metro: "0.88.2", checked}, null, 2));
} finally {
  rmSync(root, {recursive: true, force: true});
}
