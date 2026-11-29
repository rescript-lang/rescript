// @ts-check

// With -bs-cross-module-opt, a body that calls an external with a path
// relative to its own file must not be inlined into a module in another
// directory, where that path would point elsewhere.

import * as assert from "node:assert";
import * as fs from "node:fs/promises";
import * as path from "node:path";
import { stripVTControlCharacters } from "node:util";
import { setup } from "#dev/process";

const { execBuildOrThrow, execClean } = setup(import.meta.dirname);

const { stdout, stderr } = await execBuildOrThrow();
const output = stripVTControlCharacters(stdout + stderr);

assert.match(
  output,
  /Warning number 113.*Hidden\.res.*calls an external with a path relative to this file/s,
  "warning 113 reports that Hidden.wrapped stays in its module",
);

const app = await fs.readFile(
  path.join(import.meta.dirname, "src", "app", "App.mjs"),
  "utf8",
);

assert.doesNotMatch(app, /helper\.js/, "App must not import Hidden's helper");
assert.match(app, /Hidden\.raw\(1\)/, "the external is called through Hidden");
assert.match(
  app,
  /Hidden\.wrapped\(2\)/,
  "its wrapper is called through Hidden",
);
assert.match(
  app,
  /from "node:path"/,
  "a body calling a package-path external is still inlined",
);

// App.mjs is a build output tsc cannot resolve, so the URL is computed at run time
const mod = await import(new URL("./src/app/App.mjs", import.meta.url).href);
assert.equal(mod.direct, 10);
assert.equal(mod.wrapped, 21);
assert.equal(mod.base, "b.txt");

await execClean();
