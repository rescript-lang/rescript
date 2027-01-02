import assert from "node:assert/strict";
import { spawnSync } from "node:child_process";
import {
  existsSync,
  mkdirSync,
  mkdtempSync,
  readFileSync,
  realpathSync,
  rmSync,
  symlinkSync,
  writeFileSync,
} from "node:fs";
import { createRequire } from "node:module";
import { tmpdir } from "node:os";
import { basename, dirname, join, resolve } from "node:path";
import { fileURLToPath } from "node:url";

const root = fileURLToPath(new URL("../../", import.meta.url));
const require = createRequire(import.meta.url);
const {
  rescript_exe: compiler,
  bsc_exe: bsc,
  rescript_editor_analysis_exe: analysis,
  rescript_tools_exe: tools,
} = require("../../cli/common/bins.cjs");
const work = mkdtempSync(join(tmpdir(), "rescript-variant-analysis-"));
const env = {
  ...process.env,
  RESCRIPT_RUNTIME: join(root, "packages", "@rescript", "runtime"),
};
const normalizedRealPath = path =>
  realpathSync.native(path).replace(/^[a-zA-Z]:/, drive => drive.toUpperCase());
const put = (name, content) => writeFileSync(join(work, name), content);
function command(bin, args, expectedStatus = 0, options = {}) {
  const result = spawnSync(bin, args, {
    cwd: options.cwd ?? work,
    env: { ...env, ...options.env },
    encoding: "utf8",
  });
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
// A consumer with no module-variants configuration must resolve an external
// dependency using the consumer's authoritative manifest, including after a
// previously ordinary module becomes a family while the editor cache exists.
function dependencyVariants() {
  const consumerRoot = mkdtempSync(
    join(tmpdir(), "rescript-variant-consumer-"),
  );
  const dependencyRoot = mkdtempSync(
    join(tmpdir(), "rescript-variant-dependency-"),
  );
  const write = (base, name, content) =>
    writeFileSync(join(base, name), content);
  const dependencyConfig = {
    name: "variant-dependency",
    sources: ["src"],
    "package-specs": [{ module: "esmodule", "in-source": false }],
  };
  const consumerConfig = {
    name: "variant-consumer",
    sources: ["src"],
    dependencies: ["variant-dependency"],
    "package-specs": [{ module: "esmodule", "in-source": false }],
  };
  const run = (bin, args, useCache = false) =>
    command(bin, args, 0, {
      cwd: consumerRoot,
      env: { RESCRIPT_PROJECT_CONFIG_CACHE: useCache ? "true" : "false" },
    });
  const consumer = join(consumerRoot, "src", "Consumer.res");
  try {
    mkdirSync(join(consumerRoot, "src"));
    mkdirSync(join(consumerRoot, "node_modules"));
    mkdirSync(join(dependencyRoot, "src"));
    symlinkSync(
      dependencyRoot,
      join(consumerRoot, "node_modules", "variant-dependency"),
      process.platform === "win32" ? "junction" : "dir",
    );
    write(consumerRoot, "rescript.json", JSON.stringify(consumerConfig));
    write(dependencyRoot, "rescript.json", JSON.stringify(dependencyConfig));
    write(
      dependencyRoot,
      "package.json",
      JSON.stringify({ name: "variant-dependency", version: "0.0.0" }),
    );
    write(consumerRoot, "src/Consumer.res", "let value = Dep.answer(1)\n");
    write(dependencyRoot, "src/Dep.resi", "let answer: int => int\n");
    write(dependencyRoot, "src/Dep.res", "let answer = n => n + 1\n");
    run(compiler, ["build"]);
    assert.equal(run(analysis, ["cache-project", consumerRoot]), '"OK"');
    const cachePath = join(
      consumerRoot,
      "lib",
      "rescript",
      ".project-files-cache",
    );
    const staleCache = readFileSync(cachePath);

    rmSync(join(dependencyRoot, "src", "Dep.res"));
    write(
      dependencyRoot,
      "rescript.json",
      JSON.stringify({
        ...dependencyConfig,
        "module-variants": ["android", "ios"],
      }),
    );
    write(dependencyRoot, "src/Dep.android.res", "let answer = n => n + 1\n");
    write(dependencyRoot, "src/Dep.ios.res", "let answer = n => n + 2\n");
    run(compiler, ["build"]);
    // Deliberately retain the old mapping even if the build removed it.
    // The consumer must derive family membership from the new manifest.
    writeFileSync(cachePath, staleCache);
    const metadata = JSON.parse(
      readFileSync(
        join(consumerRoot, "lib", "rescript", ".sourcedirs.json"),
        "utf8",
      ),
    );
    const family = metadata.module_variants.find(f => f.name === "Dep");
    assert(family, "missing dependency family from consumer manifest");
    assert.equal(
      normalizedRealPath(resolve(consumerRoot, family.package_root)),
      normalizedRealPath(dependencyRoot),
    );
    assert(
      !existsSync(join(dependencyRoot, "lib", "rescript", ".sourcedirs.json")),
    );
    const definition = JSON.parse(
      run(analysis, ["definition", consumer, "0", "17"], true),
    );
    assert.equal(
      normalizedRealPath(fileURLToPath(definition.uri)),
      normalizedRealPath(join(dependencyRoot, "src", "Dep.resi")),
    );
    const renames = JSON.parse(
      run(analysis, ["rename", consumer, "0", "13", "RenamedDep"], true),
    );
    const renamedFiles = renames
      .filter(edit => edit.kind === "rename")
      .map(edit => {
        const target = fileURLToPath(edit.newUri);
        assert.equal(
          normalizedRealPath(dirname(target)),
          normalizedRealPath(join(dependencyRoot, "src")),
        );
        return basename(target);
      });
    assert.deepEqual(renamedFiles.sort(), [
      "RenamedDep.android.res",
      "RenamedDep.ios.res",
      "RenamedDep.resi",
    ]);
  } finally {
    rmSync(consumerRoot, { recursive: true, force: true });
    rmSync(dependencyRoot, { recursive: true, force: true });
  }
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
    'let androidOnly = 1\nlet keep = androidOnly\nlet answer = (_: int) => "bad"\n',
  );
  put(
    "src/Shared.ios.res",
    'let iosOnly = "abc"\nlet answer = n => n + String.length(iosOnly)\n',
  );
  put("src/Consumer.res", "let result = Shared.answer(1)\n");
  const consumer = "src/Consumer.res";
  const contract = "src/Shared.resi";
  const android = "src/Shared.android.res";
  const ios = "src/Shared.ios.res";

  // The initial build has never produced .sourcedirs.json. A type failure
  // must still publish the discovered family and the physical partial CMT,
  // while successful independent contract/consumer/sibling tasks stay usable.
  const firstFailure = spawnSync(compiler, ["build"], {
    cwd: work,
    env,
    encoding: "utf8",
  });
  assert.ifError(firstFailure.error);
  assert.notEqual(firstFailure.status, 0, "expected failing first build");
  const metadata = JSON.parse(
    readFileSync(join(work, "lib", "rescript", ".sourcedirs.json"), "utf8"),
  );
  assert(metadata.module_variants.some(family => family.name === "Shared"));
  assert.equal(
    filename(request("definition", android, 1, 13)),
    "Shared.android.res",
  );
  assert.equal(filename(request("definition", ios, 1, 39)), "Shared.ios.res");
  assert.equal(filename(request("definition", consumer, 0, 21)), "Shared.resi");
  put(android, "let androidOnly = 1\nlet answer = n => n + androidOnly\n");
  command(compiler, ["build"]);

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

  // The editor redirects an explicit private output into its scratch tree.
  // Read only the scratch CMT belonging to the exact physical source URI.
  const artifacts = join(work, "lib", "rescript");
  const scratch = join(artifacts, "incremental");
  const scratchBody = join(scratch, "Shared.ios.res");
  const realCmt = join(artifacts, "__variants", "v-ios", "Shared.cmt");
  const savedCmt = readFileSync(realCmt);
  mkdirSync(scratch, { recursive: true });
  writeFileSync(
    scratchBody,
    "let scratchOnly = 42\nlet answer = n => n + scratchOnly\n",
  );
  const { compiler_args: args } = JSON.parse(
    command(compiler, ["compiler-args", join(work, ios)]),
  );
  const output = args.indexOf("-o");
  assert(output >= 0);
  args[output + 1] = join(scratch, args[output + 1]);
  mkdirSync(dirname(args[output + 1]), { recursive: true });
  const packageOutput = args.indexOf("-bs-package-output");
  assert(packageOutput >= 0);
  args.splice(packageOutput, 2);
  args[args.length - 1] = scratchBody;
  command(bsc, args, 0, { cwd: artifacts });
  assert.deepEqual(readFileSync(realCmt), savedCmt);
  const incrementalRequest = (kind, file, ...args) =>
    JSON.parse(
      command(analysis, [kind, join(work, file), ...args.map(String)], 0, {
        env: { RESCRIPT_INCREMENTAL_TYPECHECKING: "true" },
      }),
    );
  assert.equal(filename(request("definition", ios, 1, 39)), "Shared.ios.res");
  const scratchDefinition = incrementalRequest("definition", ios, 1, 25);
  assert.equal(filename(scratchDefinition), "Shared.ios.res");
  assert.deepEqual(scratchDefinition.range, {
    start: { line: 0, character: 4 },
    end: { line: 0, character: 15 },
  });
  assert.match(
    JSON.stringify(
      incrementalRequest("hover", ios, 1, 25, scratchBody, "false"),
    ),
    /int/,
  );
  assert(
    incrementalRequest("completion", ios, 1, 25, scratchBody).some(
      item => item.label === "scratchOnly" && item.detail === "int",
    ),
  );
  assert.equal(
    filename(incrementalRequest("definition", android, 1, 23)),
    "Shared.android.res",
  );
  assert.equal(
    filename(incrementalRequest("definition", consumer, 0, 21)),
    "Shared.resi",
  );
  rmSync(scratch, { recursive: true, force: true });
  assert.equal(
    filename(incrementalRequest("definition", ios, 1, 39)),
    "Shared.ios.res",
  );
  assert.deepEqual(readFileSync(realCmt), savedCmt);

  // A rename of the logical module must not discard platform labels.
  const renames = request("rename", consumer, 0, 15, "Renamed");
  const renamedFiles = renames
    .filter(edit => edit.kind === "rename")
    .map(edit => {
      const target = fileURLToPath(edit.newUri);
      const source = fileURLToPath(edit.oldUri);
      assert.equal(
        normalizedRealPath(dirname(target)),
        normalizedRealPath(join(work, "src")),
      );
      assert.equal(
        normalizedRealPath(dirname(source)),
        normalizedRealPath(join(work, "src")),
      );
      return basename(target);
    });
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
  dependencyVariants();
  console.log(
    "Module variant analysis: shared interface, physical definitions, completion, references, rename and partial CMT passed",
  );
} finally {
  rmSync(work, { recursive: true, force: true });
}
