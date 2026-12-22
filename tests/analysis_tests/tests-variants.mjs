import assert from "node:assert/strict";
import { spawnSync } from "node:child_process";
import { mkdirSync, mkdtempSync, rmSync, writeFileSync } from "node:fs";
import { createRequire } from "node:module";
import { tmpdir } from "node:os";
import { basename, join } from "node:path";
import { fileURLToPath } from "node:url";

const root = fileURLToPath(new URL("../../", import.meta.url));
const require = createRequire(import.meta.url);
const {
  rescript_exe: compiler,
  rescript_editor_analysis_exe: analysis,
  rescript_tools_exe: tools,
} = require("../../cli/common/bins.cjs");
const work = mkdtempSync(join(tmpdir(), "rescript-variant-analysis-"));
const env = {
  ...process.env,
  RESCRIPT_RUNTIME: join(root, "packages", "@rescript", "runtime"),
};
const put = (name, content) => writeFileSync(join(work, name), content);
function command(bin, args, expectedStatus = 0) {
  const result = spawnSync(bin, args, { cwd: work, env, encoding: "utf8" });
  assert.ifError(result.error);
  assert.equal(result.status, expectedStatus, result.stdout + result.stderr);
  return result.stdout.trim();
}
function request(kind, file, ...args) {
  return JSON.parse(
    command(analysis, [kind, join(work, file), ...args.map(String)]),
  );
}
function filename(location) {
  return basename(fileURLToPath(location.uri));
}
try {
  mkdirSync(join(work, "src"));
  put(
    "rescript.json",
    JSON.stringify({
      name: "variant-analysis",
      sources: ["src"],
      "module-variants": ["android", "ios"],
      "package-specs": [{ module: "esmodule", "in-source": false }],
    }),
  );
  put("src/Shared.resi", "let answer: int => int\n");
  put(
    "src/Shared.android.res",
    "let androidOnly = 1\nlet answer = n => n + androidOnly\n",
  );
  put(
    "src/Shared.ios.res",
    'let iosOnly = "abc"\nlet answer = n => n + String.length(iosOnly)\n',
  );
  put("src/Consumer.res", "let result = Shared.answer(1)\n");
  command(compiler, ["build"]);
  const consumer = "src/Consumer.res";
  const contract = "src/Shared.resi";
  const android = "src/Shared.android.res";
  const ios = "src/Shared.ios.res";

  assert.equal(filename(request("definition", consumer, 0, 21)), "Shared.resi");
  assert.match(
    JSON.stringify(
      request("hover", consumer, 0, 21, join(work, consumer), "false"),
    ),
    /int/,
  );
  put("src/ConsumerBuffer.res", "let result = Shared.ans\n");
  assert(
    request(
      "completion",
      consumer,
      0,
      23,
      join(work, "src/ConsumerBuffer.res"),
    ).some(item => item.label === "answer"),
  );
  assert.equal(
    filename(request("definition", android, 1, 23)),
    "Shared.android.res",
  );
  assert.equal(filename(request("definition", ios, 1, 39)), "Shared.ios.res");
  const refs = new Set(request("references", contract, 0, 5).map(filename));
  for (const name of [
    "Shared.resi",
    "Shared.android.res",
    "Shared.ios.res",
    "Consumer.res",
  ]) {
    assert(refs.has(name), "missing reference: " + name);
  }
  assert.equal(
    command(analysis, [
      "createInterface",
      join(work, android),
      join(work, "lib", "rescript", "Shared.cmi"),
    ]),
    "",
  );

  // A rename of the logical module must not discard platform labels.
  const renames = request("rename", consumer, 0, 15, "Renamed");
  const renamedFiles = renames
    .filter(edit => edit.kind === "rename")
    .map(edit => basename(fileURLToPath(edit.newUri)));
  for (const name of [
    "Renamed.resi",
    "Renamed.android.res",
    "Renamed.ios.res",
  ]) {
    assert(renamedFiles.includes(name), "missing rename: " + name);
  }

  // Reanalyze follows the explicit scan plan (without guessing a primary).
  const scanned = command(tools, ["reanalyze", "-dce", "-ci", "-debug"]);
  for (const file of ["Shared.resi", "Shared.android.res", "Shared.ios.res"]) {
    assert(
      scanned
        .split(/\r?\n/)
        .some(
          line =>
            line.includes("Scanning ") &&
            line.includes("Source:") &&
            line.includes(file),
        ),
      "missing Reanalyze scan: " + file,
    );
  }

  // Force a type error after a valid declaration. The CMT is partial but
  // must still belong to android, never to the successful ios sibling.
  put(
    android,
    'let androidOnly = 1\nlet keep = androidOnly\nlet answer = (_: int) => "bad"\n',
  );
  const failed = spawnSync(compiler, ["build"], {
    cwd: work,
    env,
    encoding: "utf8",
  });
  assert.notEqual(failed.status, 0, "expected failing variant");
  assert.equal(
    filename(request("definition", android, 1, 13)),
    "Shared.android.res",
  );
  assert.equal(filename(request("definition", ios, 1, 39)), "Shared.ios.res");
  console.log(
    "Module variant analysis: shared interface, physical definitions, completion, references, rename and partial CMT passed",
  );
} finally {
  rmSync(work, { recursive: true, force: true });
}
