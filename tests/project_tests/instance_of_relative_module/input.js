// @ts-check

// A type with @instanceOf and a @module path relative to its own file can be
// a case of an untagged variant in a module of another directory. The class
// check there imports the class from the file the type's module names, not
// from a file at that path beside the module with the check.

import * as assert from "node:assert/strict";
import * as fs from "node:fs/promises";
import * as path from "node:path";
import { setup } from "#dev/process";

const { execBuildOrThrow, execClean } = setup(import.meta.dirname);

await execClean();
await execBuildOrThrow();

/**
 * The ES module at `file` imports the class from `expected` and its checks
 * recognize a circle and an object.
 *
 * @param {string} file
 * @param {string} expected
 */
async function check(file, expected) {
  const js = await fs.readFile(path.join(import.meta.dirname, file), "utf8");
  const imports = [...js.matchAll(/from "([^"]*shapes\.js)"/g)].map(m => m[1]);
  assert.deepEqual(imports, [expected], `imports of ${file}`);

  // A build output tsc cannot resolve, so the URL is computed at run time
  const mod = await import(new URL(file, import.meta.url).href);
  assert.deepEqual(mod.kinds, ["circle", "plain"], `checks of ${file}`);
}

// A module in the directory of Shapes.res, next to it, below and above it
await check("src/shapes/Beside.mjs", "./shapes.js");
await check("src/app/App.mjs", "../shapes/shapes.js");
await check("src/app/deep/Deep.mjs", "../../shapes/shapes.js");
await check("src/Top.mjs", "./shapes/shapes.js");

await execClean();
