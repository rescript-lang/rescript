// @ts-check

// The events of React DOM can be passed to functions for the events of every
// renderer, but not the other way round: the functions of ReactEvent return
// DOM values, which the events of another renderer don't have.

import * as assert from "node:assert/strict";
import * as path from "node:path";
import { stripVTControlCharacters } from "node:util";
import { setup } from "#dev/process";

const accepted = setup(import.meta.dirname);
const rejected = setup(path.join(import.meta.dirname, "rejected"));

await accepted.execClean();
await rejected.execClean();
try {
  await accepted.execBuildOrThrow();

  const { status, stderr } = await rejected.execBuild();
  assert.notEqual(status, 0);
  const error = stripVTControlCharacters(stderr);
  assert.match(error, /OtherRenderer\.res:5:/);
  assert.match(error, /pressTag vs ReactEvent\.dom<'a>/);
} finally {
  await accepted.execClean();
  await rejected.execClean();
}
