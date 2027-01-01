import assert from "node:assert/strict";
import fs from "node:fs/promises";
import path from "node:path";
import { setup } from "../../../../lib_dev/process.js";

const dir = import.meta.dirname;
const { execBuildOrThrow, execClean, execBuild } = setup(dir);
const configPath = path.join(dir, "rescript.json");
const original = await fs.readFile(configPath, "utf8");
const config = JSON.parse(original);
const read = name => fs.readFile(path.join(dir, "src", name), "utf8");
const flags = ["-bs-emit-ts-flavor", "microts"];
const setConfig = async changes =>
  fs.writeFile(
    configPath,
    JSON.stringify({ ...config, ...changes }, null, 2) + "\n",
  );

try {
  assert.equal((await execClean()).status, 0);
  await execBuildOrThrow();
  const model = await read("Counter.res.ts");
  const ordinaryView = await read("app.res.ts");
  assert.match(ordinaryView, /import \{.*View as ModelImport_View/);
  assert.match(
    model,
    /import \{len as ModelImport_len\} from "@pocketjs\/framework\/solid\/std"/,
  );
  assert.match(model, /return ModelImport_len\(values\)/);
  assert.match(model, /export const start: state =/);
  assert.match(model, /export const inferredStart: state =/);
  assert.match(
    model,
    /export const scalar: import\("@pocketjs\/framework\/solid\/std"\).i32 = 42/,
  );
  assert.match(ordinaryView, /as default/);
  await setConfig({ "compiler-flags": [...flags, "-bs-emit-ts-view", "App"] });
  await execBuildOrThrow();
  const view = await read("app.tsx");
  assert.equal(await read("Counter.res.ts"), model);
  assert.match(view, /import \{.*View as ViewImport_View/);
  assert.match(view, /import \{.*BTN as ViewImport_BTN/);
  assert.match(view, /export default function/);
  assert.match(view, /<ViewImport_View/);
  assert.match(view, /<ViewImport_Text/);
  assert(view.includes('class="w-full h-full flex-col bg-[#123456] gap-[4]"'));
  assert.match(view, /\bfocusable\s+>/);
  assert(!view.includes("focusable={true}"));
  assert.match(view, /ViewImport_click\(\)/);
  assert.match(view, /ViewImport_count\(\)/);
  assert(!view.includes("import * as"));
  assert(!view.includes("export type "));
  assert(!view.includes("solid-js/jsx-runtime"));
  // The target may be combined with numeric flavor but does not affect other modules.
  await setConfig({ "compiler-flags": flags });
  await execBuildOrThrow();
  assert.equal(await read("app.res.ts"), ordinaryView);
  assert.equal(await read("Counter.res.ts"), model);
  // The standard TS dialect retains namespace imports and uses ordinary numbers.
  await setConfig({ "compiler-flags": ["-bs-emit-ts"] });
  await execBuildOrThrow();
  const standardModel = await read("Counter.res.ts");
  assert.match(standardModel, /import \* as Std from/);
  assert.match(standardModel, /export const start: state =/);
  assert.match(standardModel, /export const scalar: number = 42/);
  await setConfig({
    "compiler-flags": [...flags, "-bs-emit-ts-view", "Counter"],
  });
  assert.notEqual((await execBuild()).status, 0);
} finally {
  await fs.writeFile(configPath, original);
  await execClean();
  await fs.rm(path.join(dir, "src", "app.tsx"), { force: true });
}
