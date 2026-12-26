// @ts-check

// A catch that inspects the exception calls into the runtime. Compiling it must
// not need the runtime's compiled files: the build system doesn't know about
// that dependency, which matters when it builds the runtime itself.

import assert from "node:assert/strict";
import * as fs from "node:fs/promises";
import * as path from "node:path";
import { setup } from "#dev/process";

const { bsc } = setup(import.meta.dirname);

const generatedDir = await fs.mkdtemp(
  path.join(import.meta.dirname, "generated-"),
);

/**
 * Compiles a module with an empty directory as the runtime.
 * @param {string} source
 */
const compile = async source => {
  await fs.writeFile(path.join(generatedDir, "A.res"), source);
  const result = await bsc(
    ["-nostdlib", "-nopervasives", "-runtime-path", generatedDir, "A.res"],
    { cwd: generatedDir },
  );
  assert.equal(result.status, 0, result.stderr);
  return result.stdout;
};

try {
  const inspected = await compile(
    "let f = g => try g() catch { | JsExn(_) => 1 | _ => 2 }\n",
  );
  assert.match(inspected, /Primitive_exceptions\.internalToException\(/);

  // Throwing the caught value again doesn't inspect it, so it stays as it is.
  const rethrown = await compile(
    `external throw: exn => 'a = "%raise"
let f = g => try g() catch { | e => throw(e) }
`,
  );
  assert.match(rethrown, /throw /);
  assert.doesNotMatch(rethrown, /Primitive_exceptions/);
} finally {
  await fs.rm(generatedDir, { recursive: true, force: true });
}
