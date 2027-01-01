// @ts-check

import * as fs from "node:fs";
import * as path from "node:path";
import { setup } from "#dev/process";

const { execBuildOrThrow, execClean } = setup(import.meta.dirname);

const src = path.join(import.meta.dirname, "src");
const edits = [
  { file: path.join(src, "Shader.res"), added: "let other = 1\n" },
  {
    file: path.join(src, "OwnJsx.res"),
    added: 'external int: int => element = "%identity"\n',
  },
].map(edit => ({ ...edit, original: fs.readFileSync(edit.file, "utf8") }));

// Type checking Shader, which has no JSX, must not make it depend on the JSX
// module: the build doesn't know that dependency, so it would not compile
// Shader again after an edit of the JSX module, and App could not use both.
await execClean();
await execBuildOrThrow();
try {
  for (const { file, added, original } of edits) {
    fs.writeFileSync(file, original + added);
    await execBuildOrThrow();
  }
} finally {
  for (const { file, original } of edits) fs.writeFileSync(file, original);
}
