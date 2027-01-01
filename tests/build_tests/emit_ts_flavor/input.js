import assert from "node:assert/strict";
import fs from "node:fs/promises";
import path from "node:path";
import { setup } from "../../../lib_dev/process.js";

const dir = import.meta.dirname;
const { execBuildOrThrow, execClean, execBuild } = setup(dir);
const configPath = path.join(dir, "rescript.json");
const original = await fs.readFile(configPath, "utf8");
const config = JSON.parse(original);
const output = name => fs.readFile(path.join(dir, "src", name), "utf8");
const setFlags = async flags =>
  fs.writeFile(
    configPath,
    JSON.stringify({ ...config, "compiler-flags": flags }, null, 2) + "\n",
  );
const i32 = 'import("@pocketjs/framework/solid/std").i32';
const f64 = 'import("@pocketjs/framework/solid/std").f64';

try {
  assert.equal((await execClean()).status, 0);
  await execBuildOrThrow();
  const baseline = await output("Counter.res.ts");
  const baselineDivision = await output("CheckedDivision.res.ts");
  assert.match(baseline, /increment\(x: number\): number/);
  assert.match(baseline, /half\(x: number\): number/);
  assert(!baseline.includes("@pocketjs/framework"));

  await setFlags(["-bs-emit-ts-flavor", "microts"]);
  await execBuildOrThrow();
  const flavored = await output("Counter.res.ts");
  const flavoredDivision = await output("CheckedDivision.res.ts");
  assert(flavored.includes("increment(x: " + i32 + "): " + i32));
  assert(flavored.includes("half(x: " + f64 + "): " + f64));
  assert(flavored.includes("readonly count: " + i32));
  assert(flavored.includes("readonly scale: " + f64));
  assert(flavored.includes("undefined | " + i32));
  assert(flavoredDivision.includes("Primitive_int.div"));
  assert.equal(
    flavored.replaceAll(i32, "number").replaceAll(f64, "number"),
    baseline,
  );
  assert.equal(flavoredDivision.replaceAll(i32, "number"), baselineDivision);

  // The host may use native integer types, but ordinary JS semantics must
  // remain unchanged. The flavor deliberately does not rewrite division.
  const actual = await import("./src/Counter.res.ts");
  assert.equal(actual.increment(2147483647), -2147483648);
  assert.equal(actual.half(3.0), 1.5);
  assert.deepEqual(actual.step(actual.initial()), {
    count: 1,
    scale: 0.5,
    enabled: true,
  });
  assert.equal(actual.read(undefined), 0);
  assert.equal(actual.read(5), 5);
  const division = await import("./src/CheckedDivision.res.ts");
  assert.equal(division.divide(-7, 4), -1);
  assert.throws(() => division.divide(1, 0));

  // Return to the ordinary flavor without cleaning to exercise config invalidation.
  await setFlags(["-bs-emit-ts-flavor", "standard"]);
  await execBuildOrThrow();
  assert.equal(await output("Counter.res.ts"), baseline);
  assert.equal(await output("CheckedDivision.res.ts"), baselineDivision);

  await setFlags(["-bs-emit-ts-flavor", "not-a-flavor"]);
  assert.notEqual((await execBuild()).status, 0);
} finally {
  await fs.writeFile(configPath, original);
  await execClean();
}
