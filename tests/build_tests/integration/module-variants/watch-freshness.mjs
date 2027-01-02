// Opt-in retained-watch regression. Run with the same RESCRIPT_EXECUTABLE
// and RESCRIPT_RUNTIME environment as the standalone integration tests.
import assert from "node:assert/strict";
import {spawn, spawnSync} from "node:child_process";
import {existsSync, mkdtempSync, mkdirSync, readFileSync, rmSync, statSync, writeFileSync} from "node:fs";
import {tmpdir} from "node:os";
import {join, resolve} from "node:path";
import {setTimeout as delay} from "node:timers/promises";

assert(process.env.RESCRIPT_EXECUTABLE, "Set RESCRIPT_EXECUTABLE");
const binary = resolve(process.env.RESCRIPT_EXECUTABLE);
const root = mkdtempSync(join(tmpdir(), "rescript-variant-watch-"));
const put = (path, content) => writeFileSync(join(root, path), content);
const read = path => readFileSync(join(root, path), "utf8");
const exists = path => existsSync(join(root, path));
const mtime = path => statSync(join(root, path), {bigint: true}).mtimeNs;
const body = (flag, n) => `let flag = ${flag}\nlet count = x => x + ${n}\n`;
const shared = [
  "src/Use.mjs",
  "lib/rescript/Device.cmi",
  "lib/rescript/Device.cmti",
  "lib/rescript/Device.cmj",
  "lib/rescript/__variants/default/Device.cmj",
  "src/Device.mjs",
];
const times = () => shared.map(mtime);
function assertIosCount(expected) {
  const result = spawnSync(process.execPath, ["--input-type=module", "-e",
    'import {count} from "./src/Device.ios.mjs"; console.log(count(42))'],
    {cwd: root, encoding: "utf8"});
  assert.ifError(result.error);
  assert.equal(result.status, 0, result.stderr);
  assert.equal(Number(result.stdout.trim()), expected);
}
const calls = () => read("calls.log").trim().split(/\r?\n/).filter(Boolean).map(line => {
  const [phase, , path] = line.split("\t");
  return phase + ":" + path.split(/[\\/]/).at(-1);
});
let log = "";
let child;
async function waitFor(state, label) {
  // Wait on observable state, not a fixed compile delay.
  const deadline = Date.now() + 30_000;
  do {
    if (state()) return;
    if (child.exitCode !== null) throw new Error(`Watcher exited: ${log}`);
    await delay(50);
  } while (Date.now() < deadline);
  throw new Error(`${label} timed out:\n${log}`);
}
async function rewriteBody(content) {
  const ast = "lib/rescript/Device.ios.ast";
  const previous = exists(ast) ? mtime(ast) : 0n;
  const source = "src/Device.ios.res";
  for (let attempt = 0; attempt < 300; attempt++) {
    put(source, content);
    if (mtime(source) > previous) return;
    await delay(10);
  }
  throw new Error("Source timestamp did not advance");
}
const successes = () => (log.match(/Finished (?:(?:initial|incremental) )?compilation/g) ?? []).length;
try {
  mkdirSync(join(root, "src"));
  put("package.json", '{"name":"variant-watch","version":"0.0.1"}');
  put("rescript.json", JSON.stringify({
    name: "variant-watch", sources: "src", "module-variants": ["ios"],
    "package-specs": {module: "esmodule", "in-source": true}, suffix: ".mjs",
  }));
  put("src/Device.resi", "let flag: bool\nlet count: int => int\n");
  put("src/Device.res", body(true, 100));
  put("src/Device.ios.res", body(false, 200));
  put("src/Use.res", "let flag = Device.flag\nlet count = Device.count(42)\n");
  put("calls.log", "");
  child = spawn(binary, ["watch"], {
    cwd: root,
    env: {...process.env, RESCRIPT_COMPILER_CALL_LOG: join(root, "calls.log")},
    stdio: ["ignore", "pipe", "pipe"],
  });
  let spawnError;
  child.on("error", err => { spawnError = err; });
  child.stdout.on("data", data => { log += data; });
  child.stderr.on("data", data => { log += data; });
  await waitFor(() => {
    if (spawnError) throw spawnError;
    return successes() >= 1;
  }, "Initial build");
  assert.match(read("src/Use.mjs"), /from "\.\/Device"/);
  assertIosCount(242);
  const before = times();
  let start = calls().length;
  await rewriteBody(body(false, 300));
  await waitFor(() => successes() >= 2, "Body-only edit");
  assert.deepEqual(times(), before);
  assert.deepEqual(calls().slice(start).sort(), ["implementation:Device.ios.ast", "parse:Device.ios.res"]);
  assertIosCount(342);

  const failedStart = log.length;
  await rewriteBody('let flag = false\nlet count = "wrong"\n');
  await waitFor(() => log.slice(failedStart).includes("does not match the interface"), "Failed body");
  assert.deepEqual(times(), before);
  await rewriteBody(body(false, 400));
  await waitFor(() => successes() >= 3, "Body recovery");
  assert.deepEqual(times(), before);
  assertIosCount(442);

  start = calls().length;
  rmSync(join(root, "src/Device.ios.res"));
  await waitFor(() => successes() >= 4, "Remove final variant");
  assert.match(read("src/Use.mjs"), /let flag = true/);
  assert(!exists("src/Device.ios.mjs"));
  assert(calls().slice(start).includes("implementation:Use.ast"));

  start = calls().length;
  await rewriteBody(body(false, 500));
  await waitFor(() => successes() >= 5, "Add first variant");
  assert.match(read("src/Use.mjs"), /from "\.\/Device"/);
  assert(calls().slice(start).includes("implementation:Use.ast"));
  assert(exists("src/Device.ios.mjs"));
  assertIosCount(542);
  console.log("Module variant watch edit, recovery and transitions passed");
} finally {
  if (child && child.exitCode === null) {
    const exited = new Promise(done => child.once("exit", done));
    child.kill("SIGINT");
    await Promise.race([exited, delay(3000)]);
    if (child.exitCode === null) child.kill("SIGTERM");
  }
  rmSync(root, {recursive: true, force: true});
}
