import assert from "node:assert/strict";
import {spawnSync} from "node:child_process";
import {createHash} from "node:crypto";
import {existsSync, mkdtempSync, mkdirSync, readFileSync, rmSync, statSync, writeFileSync} from "node:fs";
import {tmpdir} from "node:os";
import {basename, join} from "node:path";
import {setTimeout} from "node:timers/promises";

const executable = process.env.RESCRIPT_EXECUTABLE;
assert(executable, "RESCRIPT_EXECUTABLE must be set");
const windows = process.platform === "win32";
const resolvedExecutable =
  windows && !executable.endsWith(".exe") && existsSync(executable + ".exe")
    ? executable + ".exe"
    : executable;
const run = (binary, args, cwd, env = process.env) => {
  const result = spawnSync(binary, args, {
    cwd,
    env,
    encoding: "utf8",
    timeout: 30_000,
    shell: windows && binary.endsWith(".cmd"),
  });
  assert.ifError(result.error);
  return result;
};
const output = result => `${result.stdout}\n${result.stderr}`;
const root = mkdtempSync(join(tmpdir(), "rescript-module-variants-"));

const text = (cwd, relative) => readFileSync(join(cwd, relative), "utf8");
const write = (cwd, relative, contents) => writeFileSync(join(cwd, relative), contents);
const file = (cwd, relative) => assert(existsSync(join(cwd, relative)), `Missing ${relative}`);
const absent = (cwd, relative) =>
  assert(!existsSync(join(cwd, relative)), `Unexpected ${relative}`);
const variantPrefix = label => `lib/rescript/__variants/${label === "default" ? label : "v-" + label}/Device`;
const sharedContract = [
  "lib/rescript/Device.iast",
  "lib/rescript/Device.cmi",
  "lib/rescript/Device.cmti",
  "lib/rescript/Device.cmj",
];
const privateFiles = label => [variantPrefix(label) + ".cmj", variantPrefix(label) + ".cmt"];
const ordinaryFiles = ["lib/rescript/Use.ast", "lib/rescript/Use.cmi", "lib/rescript/Use.cmj", "lib/rescript/Use.cmt", "src/Use.mjs"];
const variantFiles = label => [
  ...privateFiles(label),
  `lib/rescript/Device${label === "default" ? "" : "." + label}.ast`,
  `src/Device${label === "default" ? "" : "." + label}.mjs`,
];
const snapshot = (cwd, paths) =>
  paths.map(path => {
    const full = join(cwd, path);
    return {
      path,
      mtime: statSync(full, {bigint: true}).mtimeNs,
      hash: createHash("sha256").update(readFileSync(full)).digest("hex"),
    };
  });

function configure(cwd, labels = ["android", "ios", "native", "con"]) {
  write(cwd, "rescript.json", JSON.stringify({
    name: "variant-tests",
    sources: {dir: "src"},
    "module-variants": labels,
    "package-specs": {module: "esmodule", "in-source": true},
    suffix: ".mjs",
  }));
}

function fixture(name, labels) {
  const cwd = join(root, name);
  mkdirSync(join(cwd, "src"), {recursive: true});
  configure(cwd, labels);
  write(cwd, "package.json", JSON.stringify({name: "variant-tests", version: "0.0.1"}));
  write(cwd, "src/Device.resi", "let flag: bool\nlet count: int => int\n");
  write(cwd, "src/Ordinary.res", "let log = str => Console.log(str)\n");
  write(cwd, "src/Use.res", [
    "let flag = Device.flag",
    "let count = Device.count(42)",
    "let ordinary = () => Ordinary.log(\"ordinary\")",
    "",
  ].join("\n"));
  write(cwd, "src/Device.test.res", "let test = 17\n");
  write(cwd, "src/custom.mjs", "export const handwritten = 1;\n");
  // Node ESM deliberately does not resolve ./Device by itself. A local
  // resolver models Metro's platform -> native -> unsuffixed selection
  // without rewriting generated output or exposing a fabricated default.
  write(cwd, "src/select.mjs", `
    import {registerHooks} from "node:module";
    import {existsSync} from "node:fs";
    const choices = [process.argv[2], "native", ""];
    registerHooks({resolve(specifier, context, nextResolve) {
      if (specifier === "./Device") {
        for (const label of choices) {
          const candidate = new URL("./Device" + (label ? "." + label : "") + ".mjs", context.parentURL);
          if (existsSync(candidate)) return nextResolve(candidate.href, context);
        }
      }
      return nextResolve(specifier, context);
    }});
    const result = await import("./Use.mjs");
    if (existsSync(new URL("./Mirror.mjs", import.meta.url))) {
      const mirror = await import("./Mirror.mjs");
      if (mirror.flag !== result.flag) throw new Error("Mirror retained stale variant value");
    }
    console.log(JSON.stringify([result.flag, result.count]));
  `);
  return cwd;
}

const body = (flag, increment) => `let flag = ${flag}\n@inline let count = x => x + ${increment}\n`;
function build(cwd, description, {success = true, ...env} = {}) {
  const log = join(cwd, "calls.log");
  writeFileSync(log, "");
  const result = run(resolvedExecutable, ["build"], cwd, {
    ...process.env,
    RESCRIPT_COMPILER_DOMAINS: "2",
    RESCRIPT_COMPILER_CALL_LOG: log,
    ...env,
  });
  if (success) assert.equal(result.status, 0, `${description}: ${output(result)}`);
  else assert.notEqual(result.status, 0, `${description} unexpectedly succeeded`);
  // Log fields: phase <TAB> cwd <TAB> input. Normalize separators for
  // the Git Bash, MinGW and native Windows paths in platform CI.
  const calls = text(cwd, "calls.log").trim().split(/\r?\n/).filter(Boolean).map(line => {
    const [phase, , input] = line.split("\t");
    assert(input, `Malformed compiler request log: ${line}`);
    return `${phase}:${basename(input.replaceAll("\\", "/"))}`;
  }).sort();
  return {calls, output: output(result)};
}
function onlyCalls(result, calls) {
  assert.deepEqual(result.calls, [...calls].sort(), result.output);
}
function select(cwd, label, expected) {
  const result = run(process.execPath, ["src/select.mjs", label], cwd);
  assert.equal(result.status, 0, output(result));
  assert.deepEqual(JSON.parse(result.stdout), expected, `Resolver selected wrong ${label} implementation`);
}
async function rewriteBody(cwd, label, contents) {
  const source = `src/Device${label ? "." + label : ""}.res`;
  const ast = join(cwd, `lib/rescript/Device${label ? "." + label : ""}.ast`);
  const previous = existsSync(ast) ? statSync(ast, {bigint: true}).mtimeNs : 0n;
  // No fixed sleep or timestamp in the future: only wait if the filesystem
  // rounds the source timestamp to the same tick as its previous AST.
  for (let attempts = 0; attempts < 300; attempts++) {
    write(cwd, source, contents);
    if (statSync(join(cwd, source), {bigint: true}).mtimeNs > previous) return;
    await setTimeout(10);
  }
  assert.fail(`Source timestamp did not advance: ${source}`);
}

function assertDynamicConsumer(cwd) {
  const js = text(cwd, "src/Use.mjs");
  assert.match(js, /from ["']\.\/Device["']/);
  assert.match(js, /\.flag\b/);
  assert.match(js, /\.count\(/);
  // Only family imports become extensionless.
  assert.match(js, /from ["']\.\/Ordinary\.mjs["']/);
}

try {
  const cwd = fixture("family");
  write(cwd, "src/Device.android.res", body(false, 100));
  write(cwd, "src/Device.ios.res", body(true, 200));

  onlyCalls(build(cwd, "First family build"), [
    "parse:Device.resi",
    "parse:Device.android.res",
    "parse:Device.ios.res",
    "parse:Device.test.res",
    "parse:Ordinary.res",
    "parse:Use.res",
    "interface:Device.iast",
    "implementation:Device.android.ast",
    "implementation:Device.ios.ast",
    "implementation:Device.test.ast",
    "implementation:Ordinary.ast",
    "implementation:Use.ast",
  ]);
  assertDynamicConsumer(cwd);
  for (const path of [...sharedContract, ...variantFiles("android"), ...variantFiles("ios"), ...ordinaryFiles, "src/Device.test.mjs"]) file(cwd, path);
  absent(cwd, "src/Device.res");
  absent(cwd, "src/Device.mjs");
  absent(cwd, "lib/rescript/Device.cmt");
  absent(cwd, variantPrefix("android") + ".cmi");
  absent(cwd, variantPrefix("ios") + ".cmi");
  select(cwd, "android", [false, 142]);
  select(cwd, "ios", [true, 242]);
  assert.notEqual(run(process.execPath, ["src/select.mjs", "missing"], cwd).status, 0, "Missing implementation must be a resolver failure");

  const untouched = [...sharedContract, ...variantFiles("ios"), ...ordinaryFiles];
  const all = [...untouched, ...variantFiles("android")];
  const before = snapshot(cwd, all);
  onlyCalls(build(cwd, "No-op family build"), []);
  assert.deepEqual(snapshot(cwd, all), before, "No-op build touched successful artifacts");

  const stable = snapshot(cwd, untouched);
  await rewriteBody(cwd, "android", body(true, 300));
  onlyCalls(build(cwd, "Change Android body"), ["parse:Device.android.res", "implementation:Device.android.ast"]);
  assert.deepEqual(snapshot(cwd, untouched), stable, "Body-only edit must not change its contract, sibling, or consumer");
  select(cwd, "android", [true, 342]);
  select(cwd, "ios", [true, 242]);

  await rewriteBody(cwd, "ios", "let flag = \"bad\"\nlet count = x => x + 500\n");
  await rewriteBody(cwd, "android", body(false, 400));
  const failed = build(cwd, "Incompatible iOS implementation", {success: false});
  assert.match(failed.output, /Device\.ios\.res/);
  assert(failed.calls.includes("implementation:Device.ios.ast"), failed.output);
  assert(failed.calls.includes("implementation:Device.android.ast"), failed.output);
  assert(!failed.calls.includes("implementation:Use.ast"), "Consumer should not depend on a particular body");
  select(cwd, "android", [false, 442]);
  await rewriteBody(cwd, "ios", body(false, 500));
  build(cwd, "Recover after fixing iOS");
  select(cwd, "ios", [false, 542]);
  onlyCalls(build(cwd, "No-op after recovery"), []);

  const originalFamily = [...sharedContract, ...variantFiles("android"), ...variantFiles("ios"), ...ordinaryFiles];
  const beforeFallback = snapshot(cwd, originalFamily);
  write(cwd, "src/Device.res", body(true, 600));
  onlyCalls(build(cwd, "Add genuine generic fallback"), ["parse:Device.res", "implementation:Device.ast"]);
  assert.deepEqual(snapshot(cwd, originalFamily), beforeFallback);
  for (const path of variantFiles("default")) file(cwd, path);
  select(cwd, "missing", [true, 642]);
  select(cwd, "ios", [false, 542]);
  assertDynamicConsumer(cwd);

  // The fallback is subject to the same interface as the named variants.
  await rewriteBody(cwd, "", "let flag = true\nlet count = \"invalid\"\n");
  assert.match(build(cwd, "Incompatible fallback", {success: false}).output, /Device\.res/);
  await rewriteBody(cwd, "", body(true, 600));
  build(cwd, "Recover fallback");
  rmSync(join(cwd, "src/Device.res"));
  onlyCalls(build(cwd, "Remove fallback"), []);
  absent(cwd, "src/Device.mjs");
  for (const path of privateFiles("default")) absent(cwd, path);
  assertDynamicConsumer(cwd);
  select(cwd, "android", [false, 442]);

  // Declaration order does not select an implementation.
  configure(cwd, ["con", "native", "ios", "android"]);
  build(cwd, "Reordered labels");
  assertDynamicConsumer(cwd);
  select(cwd, "android", [false, 442]);
  absent(cwd, "src/Device.mjs");

  const transition = fixture("transition");
  write(transition, "src/Device.res", body(true, 100));
  write(transition, "src/Mirror.res", "let flag = Use.flag\n");
  build(transition, "Ordinary module");
  assert.match(text(transition, "src/Use.mjs"), /let flag = true/);
  select(transition, "missing", [true, 142]);

  write(transition, "src/Device.android.res", body(false, 200));
  const familyBuild = build(transition, "First variant added to ordinary module");
  assert(familyBuild.calls.includes("implementation:Use.ast"), familyBuild.output);
  assert(familyBuild.calls.includes("implementation:Mirror.ast"), familyBuild.output);
  assertDynamicConsumer(transition);
  assert.match(text(transition, "src/Mirror.mjs"), /\.flag\b/);
  select(transition, "android", [false, 242]);
  select(transition, "missing", [true, 142]);

  rmSync(join(transition, "src/Device.android.res"));
  const ordinaryBuild = build(transition, "Last variant removed; ordinary implementation restored");
  assert(ordinaryBuild.calls.includes("implementation:Use.ast"), ordinaryBuild.output);
  assert(ordinaryBuild.calls.includes("implementation:Mirror.ast"), ordinaryBuild.output);
  assert.match(text(transition, "src/Use.mjs"), /let flag = true/);
  select(transition, "missing", [true, 142]);
  absent(transition, "src/Device.android.mjs");
  for (const path of privateFiles("android")) absent(transition, path);
  for (const path of privateFiles("default")) absent(transition, path);
  onlyCalls(build(transition, "No-op after restored ordinary module"), []);

  const clean = run(resolvedExecutable, ["clean"], cwd);
  assert.equal(clean.status, 0, output(clean));
  for (const label of ["android", "ios"]) {
    absent(cwd, `src/Device.${label}.mjs`);
    for (const path of privateFiles(label)) absent(cwd, path);
  }
  assert.equal(text(cwd, "src/custom.mjs"), "export const handwritten = 1;\n");
} finally {
  rmSync(root, {recursive: true, force: true});
}
