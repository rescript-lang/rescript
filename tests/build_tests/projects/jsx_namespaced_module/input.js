// @ts-check

import assert from "node:assert/strict";
import * as fs from "node:fs";
import * as path from "node:path";
import { stripVTControlCharacters } from "node:util";
import { setup } from "#dev/process";

const { execBuild, execBuildOrThrow, execClean } = setup(import.meta.dirname);

// The JSX library has a namespace, so its module is configured by its path.
await execClean();
await execBuildOrThrow();

const output = fs.readFileSync(
  path.join(import.meta.dirname, "src", "App.mjs"),
  "utf8",
);
assert.match(output, /import \* as MyLib from "my-lib"/);
assert.match(output, /MyLib\.jsx\("p", \{\s*title: "greeting"/);
assert.match(output, /MyLib\.jsxs\(MyLib\.Fragment, \{/);

// The error hints find the module through the namespace as well.
const wrongChild = path.join(import.meta.dirname, "src", "WrongChild.res");
fs.writeFileSync(wrongChild, "let x = <> {1} </>\n");
try {
  const result = await execBuild();
  assert.notEqual(result.status, 0);
  const message = stripVTControlCharacters(result.stdout + result.stderr);
  assert.match(
    message,
    /children of JSX fragments must be of type:\s+MyLib\.Jsx\.element/,
  );
  assert.match(message, /convert int to a JSX element with\s+MyLib\.Jsx\.int/);
} finally {
  fs.rmSync(wrongChild, { force: true });
}
