// @ts-check

// A stored @inline body that names a module of a package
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
const pMod = await fs.readFile(
  path.join(import.meta.dirname, "node_modules", "p", "src", "PMod.mjs"),
  "utf8",
);

assert.match(app, /PMod\.f\(2\)/, "a body naming QMod is called");
assert.match(app, /PMod\.preload\(\)/, "a body importing QMod is called");
assert.match(app, /PMod\.load\(\)/, "a body returning the import is called");
assert.match(
  pMod,
  /function preload\(\) \{\s*import\("[^"]*QMod\.mjs"\)/,
  "PMod.preload keeps its unused import of QMod",
);
assert.doesNotMatch(app, /QMod/, "App does not refer to QMod");
assert.match(app, /let local = 4;/, "a body naming no module is inlined");

await execClean();
