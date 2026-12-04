// @ts-check

// A type with @instanceOf and a @module path relative to its own file can be
// a case of an untagged variant in a module of another directory. The class
// check there imports the class from the file the type's module names, not
// from a file at that path beside the module with the check.

import * as assert from "node:assert/strict";
import * as fs from "node:fs/promises";
import * as path from "node:path";
import { stripVTControlCharacters } from "node:util";
import { setup } from "#dev/process";

const { execBuildOrThrow, execClean } = setup(import.meta.dirname);
const unloadable = setup(path.join(import.meta.dirname, "unloadable"));

await execClean();
await execBuildOrThrow();

/**
 * The module specifiers that the output at `file` imports or requires and
 * that the compiled ReScript modules are not at.
 *
 * @param {string} file
 */
async function jsImports(file) {
  const js = await fs.readFile(path.join(import.meta.dirname, file), "utf8");
  return [...js.matchAll(/(?:from |require\()"([^"]*)"/g)]
    .map(match => match[1])
    .filter(specifier => !/\.(mjs|cjs)$/.test(specifier));
}

/**
 * The ES module at `file` imports `expected` and its checks give `kinds`.
 *
 * @param {string} file
 * @param {string[]} expected
 * @param {unknown[]} kinds
 */
async function check(file, expected, kinds) {
  assert.deepEqual(await jsImports(file), expected, `imports of ${file}`);

  // A build output tsc cannot resolve, so the URL is computed at run time
  const mod = await import(new URL(file, import.meta.url).href);
  assert.deepEqual(mod.kinds, kinds, `checks of ${file}`);
}

// A module in the directory of Shapes.res, next to it, below and above it
const circleOrPlain = ["circle", "plain"];
await check("src/shapes/Beside.mjs", ["./shapes.js"], circleOrPlain);
await check("src/app/App.mjs", ["../shapes/shapes.js"], circleOrPlain);
await check("src/app/deep/Deep.mjs", ["../../shapes/shapes.js"], circleOrPlain);
await check("src/Top.mjs", ["./shapes/shapes.js"], circleOrPlain);

// Shapes.res itself writes the path as it is, for its externals and its
// check, which share the imports of the named and the default exports
assert.deepEqual(await jsImports("src/shapes/Shapes.mjs"), [
  "./shapes.js",
  "./shapes.js",
]);

// Named exports, a default export and a scope; the same path from another
// file, which is another class; a file of a dependency; a package and a
// global, which are written as they are everywhere
await check(
  "src/app/Classes.mjs",
  [
    "../other/shapes.js",
    "../shapes/shapes.js",
    "../shapes/shapes.js",
    "node:events",
    "shapes-dep/src/hex/dep_shapes.js",
  ],
  [
    "circle",
    "square",
    "polygon",
    "shape",
    "other circle",
    "hexagon",
    "emitter",
    "date",
    "plain",
  ],
);

// A check that is inlined from Shapes.res
await check("src/app/Inlined.mjs", ["../shapes/shapes.js"], [true, false]);

// An abbreviation, a restated annotation, a module alias and an included
// module, all of another directory, name the classes of Shapes.res
await check(
  "src/app/deep/ViaFacade.mjs",
  ["../../shapes/shapes.js"],
  ["circle", "circle", "circle", "circle", "shape", "plain"],
);

// The package of a class is one that only a dependency depends on, so its
// file cannot be found from here: a function of the dependency with a check
// is called, not inlined
await check("src/app/Transitive.mjs", [], ["triangle", "plain"]);

// Two modules of different directories name one file: both paths lead to
// it, in an import each
await check(
  "src/Both.mjs",
  ["./shapes/shapes.js", "./shapes/shapes.js"],
  ["square", "circle", "plain"],
);

// The CommonJS output is not beside the sources, and neither is the
// dependency's: a relative path is read from the output of the module that
// declares the type, as the path of an external is
assert.deepEqual(await jsImports("lib/js/src/app/Classes.cjs"), [
  "../other/shapes.js",
  "../shapes/shapes.js",
  "../shapes/shapes.js",
  "node:events",
  "shapes-dep/lib/js/src/hex/dep_shapes.js",
]);
assert.deepEqual(await jsImports("lib/js/src/Top.cjs"), ["./shapes/shapes.js"]);

await execClean();

// A check of that class in a package that does not depend on the class's
// package is an error, since no path to its file is known
const failed = await unloadable.execBuild();
assert.notEqual(failed.status, 0, "the build of unloadable fails");
assert.match(
  stripVTControlCharacters(failed.stdout + failed.stderr),
  /Direct\.res\s+Cannot import the class Triangle from "\.\/hidden\.js" relative to Hidden to recognize its instances: Hidden is not in the search path\./,
);

await unloadable.execClean();
