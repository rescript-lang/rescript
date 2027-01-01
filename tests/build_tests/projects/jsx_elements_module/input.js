// @ts-check

import assert from "node:assert/strict";
import * as fs from "node:fs";
import * as path from "node:path";
import { setup } from "#dev/process";

const { execBuildOrThrow, execClean } = setup(import.meta.dirname);

// `jsx.module` and `jsx.elements` are modules of two packages, both with a
// namespace, like @rescript/react and @rescript/react-dom without one.
await execClean();
await execBuildOrThrow();

const output = fs.readFileSync(
  path.join(import.meta.dirname, "src", "App.mjs"),
  "utf8",
);
assert.match(output, /import \* as MyLib from "my-lib"/);
assert.match(output, /import \* as MyLibDom from "my-lib-dom"/);
assert.match(output, /MyLib\.jsx\(App\$Greeting, \{/);
assert.match(output, /MyLibDom\.jsx\("p", \{\s*title: "greeting"/);
assert.match(output, /MyLibDom\.jsxs\("div", \{/);
