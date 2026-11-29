// @ts-check

// With -bs-cross-module-opt, a stored body that names a module of a package
// the caller does not depend on cannot be inlined there: that module is not
// on the caller's load path. The caller calls the value instead.

import * as assert from "node:assert";
import * as fs from "node:fs/promises";
import * as path from "node:path";
import { setup } from "#dev/process";

const { execBuildOrThrow, execClean } = setup(
  path.join(import.meta.dirname, "app"),
);

await execClean();
await execBuildOrThrow();

const app = await fs.readFile(
  path.join(import.meta.dirname, "app", "src", "App.mjs"),
  "utf8",
);

assert.match(app, /PMod\.f\(2\)/, "a body naming QMod is called");
assert.doesNotMatch(app, /QMod/, "App does not refer to QMod");
assert.match(app, /let local = 4;/, "a body naming no module is inlined");

await execClean();
