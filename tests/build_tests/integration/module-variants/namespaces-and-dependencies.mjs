import assert from "node:assert/strict";
import {spawnSync} from "node:child_process";
import {existsSync, mkdtempSync, mkdirSync, readFileSync, rmSync, writeFileSync} from "node:fs";
import {tmpdir} from "node:os";
import {dirname, join} from "node:path";

const executable = process.env.RESCRIPT_EXECUTABLE;
assert(executable, "RESCRIPT_EXECUTABLE must be set");
const windows = process.platform === "win32";
const binary =
  windows && !executable.endsWith(".exe") && existsSync(executable + ".exe")
    ? executable + ".exe"
    : executable;
const root = mkdtempSync(join(tmpdir(), "rescript-namespace-variants-"));

const write = (base, relative, contents) => {
  const full = join(base, relative);
  mkdirSync(dirname(full), {recursive: true});
  writeFileSync(full, contents);
};
const read = (base, relative) => readFileSync(join(base, relative), "utf8");
const checkExists = (base, relative) => assert(existsSync(join(base, relative)), `Missing ${relative}`);
const checkAbsent = (base, relative) => assert(!existsSync(join(base, relative)), `Unexpected ${relative}`);

function configure(base, name, extra) {
  write(base, "package.json", JSON.stringify({name, version: "0.0.1"}));
  write(base, "rescript.json", JSON.stringify({
    name,
    sources: "src",
    "package-specs": {module: "esmodule", "in-source": true},
    suffix: ".mjs",
    ...extra,
  }));
}
function run(command, args) {
  const result = spawnSync(command, args, {
    cwd: root,
    encoding: "utf8",
    env: process.env,
    timeout: 30_000,
    shell: windows && command.endsWith(".cmd"),
  });
  assert.ifError(result.error);
  return result;
}
function assertSuccess(result) {
  assert.equal(result.status, 0, `${result.stdout}\n${result.stderr}`);
}

function assertFamily(base, module, artifact) {
  const directory = "lib/rescript";
  for (const extension of ["cmi", "cmti", "cmj"]) {
    checkExists(base, `${directory}/${artifact}.${extension}`);
  }
  checkAbsent(base, `${directory}/${artifact}.cmt`);
  checkAbsent(base, `src/${module}.mjs`);
  for (const label of ["android", "ios"]) {
    checkExists(base, `src/${module}.${label}.mjs`);
    for (const extension of ["cmj", "cmt"]) {
      checkExists(base, `${directory}/__variants/v-${label}/${artifact}.${extension}`);
    }
    checkAbsent(base, `${directory}/__variants/v-${label}/${artifact}.cmi`);
  }
}

try {
  // The consumer opts into no labels. Each dependency owns its label set,
  // and its logical module name remains its normal namespace identity.
  configure(root, "consumer", {dependencies: ["plat-core", "entry-core"]});
  const platformPackage = join(root, "node_modules", "plat-core");
  configure(platformPackage, "plat-core", {
    namespace: true,
    "module-variants": ["android", "ios"],
  });
  write(platformPackage, "src/Device.resi", "let value: string\n");
  write(platformPackage, "src/Device.android.res", 'let value = "plat-android"\n');
  write(platformPackage, "src/Device.ios.res", 'let value = "plat-ios"\n');
  // Keep the ordinary module effectful so its non-variant import remains
  // observable even if future optimizations inline its function.
  write(platformPackage, "src/Utility.res", 'Console.log("utility loaded")\nlet label = x => x ++ "-ordinary"\n');

  const entryPackage = join(root, "node_modules", "entry-core");
  configure(entryPackage, "entry-core", {
    namespace: "EntryScope",
    "namespace-entry": "Entry",
    "module-variants": ["ios", "android"],
  });
  write(entryPackage, "src/Entry.resi", "let value: string\n");
  write(entryPackage, "src/Inner.resi", "let value: string\n");
  for (const label of ["android", "ios"]) {
    write(entryPackage, `src/Entry.${label}.res`, `let value = "entry-${label}:" ++ Inner.value\n`);
    write(entryPackage, `src/Inner.${label}.res`, `let value = "inner-${label}"\n`);
  }

  write(root, "src/Main.res", 'let result = PlatCore.Device.value ++ ":" ++ Entry.value ++ ":" ++ PlatCore.Utility.label("ok")\n');
  assertSuccess(run(binary, ["build"]));
  assertFamily(platformPackage, "Device", "Device-PlatCore");
  assertFamily(entryPackage, "Entry", "Entry");
  assertFamily(entryPackage, "Inner", "Inner-@EntryScope");

  const main = read(root, "src/Main.mjs");
  assert.match(main, /from ["']plat-core\/src\/Device["']/);
  assert.match(main, /from ["']entry-core\/src\/Entry["']/);
  assert.match(main, /from ["']plat-core\/src\/Utility\.mjs["']/);
  for (const label of ["android", "ios"]) {
    const entry = read(entryPackage, `src/Entry.${label}.mjs`);
    assert.match(entry, /from ["']\.\/Inner["']/);
  }

  // Node ESM deliberately does not choose platform variants automatically.
  // The local resolver switches the emitted logical package and relative
  // paths; the generated code is used unchanged.
  write(root, "select.mjs", `
    import {registerHooks} from "node:module";
    import {existsSync} from "node:fs";
    const label = process.argv[2];
    let matched = 0;
    registerHooks({resolve(specifier, context, nextResolve) {
      let url;
      if (specifier === "plat-core/src/Device" || specifier === "entry-core/src/Entry") {
        url = new URL("./node_modules/" + specifier + "." + label + ".mjs", import.meta.url);
      } else if (specifier === "./Inner") {
        url = new URL("./Inner." + label + ".mjs", context.parentURL);
      }
      if (url && existsSync(url)) {
        matched++;
        return nextResolve(url.href, context);
      }
      return nextResolve(specifier, context);
    }});
    const {result} = await import("./src/Main.mjs");
    console.log(JSON.stringify({result, matched}));
  `);
  for (const label of ["android", "ios"]) {
    const result = run(process.execPath, ["select.mjs", label]);
    assertSuccess(result);
    const lines = result.stdout.trim().split(/\r?\n/);
    assert.deepEqual(lines.slice(0, -1), ["utility loaded"]);
    assert.deepEqual(JSON.parse(lines.at(-1)), {
      result: `plat-${label}:entry-${label}:inner-${label}:ok-ordinary`,
      matched: 3,
    });
  }
  assert.notEqual(run(process.execPath, ["select.mjs", "missing"]).status, 0, "Missing platform must fail resolution");
} finally {
  rmSync(root, {recursive: true, force: true});
}
