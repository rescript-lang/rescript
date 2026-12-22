// @ts-check

// Warning 113 is reported while the .cmj is built, after type checking. As an
// error, it must still fail the build.

import * as assert from "node:assert";
import { stripVTControlCharacters } from "node:util";
import { setup } from "#dev/process";

const { execBuild, execClean } = setup(import.meta.dirname);

const lines = (/** @type {{stderr: string}} */ out) =>
  stripVTControlCharacters(out.stderr)
    .split("\n")
    .map(s => s.trim());

await execClean();

const warning = await execBuild();
assert.equal(warning.status, 0, warning.stdout + warning.stderr);
assert.ok(
  lines(warning).includes("Warning number 113"),
  warning.stdout + warning.stderr,
);

await execClean();
const error = await execBuild(["--warn-error", "+113"]);
assert.notEqual(error.status, 0, "warning 113 as an error fails the build");
assert.ok(
  lines(error).includes("Warning number 113 (configured as error)"),
  error.stdout + error.stderr,
);

await execClean();
