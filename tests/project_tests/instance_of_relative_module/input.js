// @ts-check

// A type with @instanceOf and a @module path relative to its own file can be
// a case of an untagged variant in a module of another directory. The class
// check there imports the class from the file the type's module names, not
// from a file at that path beside the module with the check. That file is
// the class: two types that name it are one class, however each writes the
// path, and the same path from another directory is another class.

import * as assert from "node:assert/strict";
import * as fs from "node:fs/promises";
import { createRequire } from "node:module";
import * as path from "node:path";
import { stripVTControlCharacters } from "node:util";
import { setup } from "#dev/process";

const { bsc, execBuildOrThrow, execClean } = setup(import.meta.dirname);
const rejected = setup(path.join(import.meta.dirname, "rejected"));

await execClean();
await execBuildOrThrow();

/**
 * The module specifiers that `js` imports or requires and that the compiled
 * ReScript modules are not at.
 *
 * @param {string} js
 */
function specifiers(js) {
  return [...js.matchAll(/(?:from |require\()"([^"]*)"/g)]
    .map(match => match[1])
    .filter(specifier => !/\.(mjs|cjs)$/.test(specifier));
}

/**
 * @param {string} file
 */
async function jsImports(file) {
  return specifiers(
    await fs.readFile(path.join(import.meta.dirname, file), "utf8"),
  );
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

// Shapes.res itself imports "./shapes.js", the path from its own directory,
// for its externals and its check, which share the imports of the named and
// the default exports
assert.deepEqual(await jsImports("src/shapes/Shapes.mjs"), [
  "./shapes.js",
  "./shapes.js",
]);

// Named exports, a default export and a scope; the same path from another
// directory, which is another file and so another class; a file of a
// dependency; a package and a global, which are written as they are
// everywhere
await check(
  "src/app/Classes.mjs",
  [
    "node:events",
    "../other/shapes.js",
    "../shapes/shapes.js",
    "../shapes/shapes.js",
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

// An abbreviation, an annotation restated by its path from there and as
// Shapes.res writes it, an abstract type of an interface
// and of a signature over a type of Shapes.res, a module alias and an
// included module, all of another directory, name the classes of Shapes.res
await check(
  "src/app/deep/ViaFacade.mjs",
  ["../../shapes/shapes.js"],
  [
    "circle",
    "circle",
    "circle",
    "circle",
    "shape",
    "plain",
    "shape",
    "plain",
    "circle",
    "shape",
    "plain",
  ],
);

// The package of a class is one that only a dependency depends on: the file
// is imported from that package, in an inlined check and in one written here
const triangleOrPlain = ["triangle", "plain"];
const hidden = ["shapes-hidden/src/hidden/hidden.js"];
await check("src/app/Transitive.mjs", hidden, triangleOrPlain);
await check("src/app/Direct.mjs", hidden, triangleOrPlain);

// Two modules of different directories name one file, each by its own path:
// one class, in one import
await check(
  "src/Both.mjs",
  ["./shapes/shapes.js"],
  ["square", "circle", "plain"],
);

// "." and ".." are relative paths, of a directory. The module that declares
// the type writes the path as it is, in the one import of its external and
// its check. Another directory imports the directory, once for the two
// modules that name it, and calls their externals through the modules, since
// "." is another directory there. Node only resolves a directory for
// CommonJS, so the ES modules are not run.
assert.deepEqual(await jsImports("src/shapes/Dir.mjs"), ["."]);
assert.deepEqual(await jsImports("src/shapes/sub/Up.mjs"), [".."]);
assert.deepEqual(await jsImports("src/app/Dirs.mjs"), ["../shapes/"]);

// The CommonJS output is not beside the sources, and neither is the
// dependency's: a file is imported from the output of its directory, where
// an external of that directory imports it
assert.deepEqual(await jsImports("lib/js/src/app/Classes.cjs"), [
  "node:events",
  "../other/shapes.js",
  "../shapes/shapes.js",
  "../shapes/shapes.js",
  "shapes-dep/lib/js/src/hex/dep_shapes.js",
]);
assert.deepEqual(await jsImports("lib/js/src/Top.cjs"), ["./shapes/shapes.js"]);
assert.deepEqual(await jsImports("lib/js/src/shapes/Dir.cjs"), ["."]);
assert.deepEqual(await jsImports("lib/js/src/shapes/sub/Up.cjs"), [".."]);
assert.deepEqual(await jsImports("lib/js/src/app/Dirs.cjs"), ["../shapes/"]);

// A source directory configured as "src/../extra" is that directory, for
// the outputs of both module systems. Its module imports are not, as on
// master, so these outputs are not run.
assert.deepEqual(await jsImports("extra/Extra.mjs"), [
  "../src/shapes/shapes.js",
  "shapes-dep/src/hex/dep_shapes.js",
]);
assert.deepEqual(await jsImports("lib/js/extra/Extra.cjs"), [
  "../src/shapes/shapes.js",
  "shapes-dep/lib/js/src/hex/dep_shapes.js",
]);

// With the module of the directory in that output, the checks run
const commonjsShapes = path.join(import.meta.dirname, "lib/js/src/shapes");
await fs.writeFile(
  path.join(commonjsShapes, "package.json"),
  '{ "type": "commonjs" }\n',
);
await fs.writeFile(
  path.join(commonjsShapes, "index.js"),
  "exports.Ring = class Ring {};\n",
);
const require = createRequire(import.meta.url);
const ringOrPlain = ["ring", "plain"];
assert.deepEqual(require("./lib/js/src/shapes/Dir.cjs").kinds, ringOrPlain);
assert.deepEqual(require("./lib/js/src/shapes/sub/Up.cjs").kinds, ringOrPlain);
assert.deepEqual(require("./lib/js/src/app/Dirs.cjs").kinds, [
  ...ringOrPlain,
  ...ringOrPlain,
]);

// A file that is compiled without a package leaves the path as it is
// written, also in the check of another file, and imports a file of a
// package from the sources of the package
const plain = path.join(import.meta.dirname, "lib/plain");
await fs.cp(path.join(import.meta.dirname, "plain"), plain, {
  recursive: true,
});

/**
 * The specifiers in the JavaScript that `bsc` prints for a file of `plain`.
 *
 * @param {string[]} args
 */
async function plainImports(args) {
  const result = await bsc(args, { cwd: plain });
  assert.equal(result.status, 0, result.stdout + result.stderr);
  return specifiers(result.stdout);
}

assert.deepEqual(await plainImports(["Plain.res"]), ["./shapes.js"]);
assert.deepEqual(
  await plainImports(["-I", ".", "-I", "../rescript", "Use.res"]),
  ["./shapes.js", "instance_of_relative_module/src/shapes/shapes.js"],
);

// Without a package, one relative path in two directories can name two
// classes. Their superclasses are not combined, so they do not contradict
// each other, also where one of them is a case, and the superclasses that
// the chains agree on still order the checks.
await plainImports(["left/Left.res"]);
await plainImports(["right/Right.res"]);
const twoMiddles = await bsc(["-I", "left", "-I", "right", "TwoMiddles.res"], {
  cwd: plain,
});
assert.equal(twoMiddles.status, 0, twoMiddles.stderr);
assert.match(twoMiddles.stdout, /if \(value instanceof Beta\)/);
assert.match(twoMiddles.stdout, /if \(crossed instanceof ShapesJs\.Middle\)/);

/**
 * `bsc` fails on a file of `plain` with `message`.
 *
 * @param {string[]} args
 * @param {string} message
 */
async function plainError(args, message) {
  const result = await bsc(args, { cwd: plain });
  assert.notEqual(result.status, 0, `bsc ${args.join(" ")} fails`);
  const stderr = stripVTControlCharacters(result.stderr).replace(/\s+/g, " ");
  assert.ok(stderr.includes(message), `${message}\n${stderr}`);
}

// With a package, the file of a relative path is found from the directory of
// the source, which a tool that runs the compiler has to pass: for the
// declaration, and for a check of a class of the same package
await plainError(
  ["-bs-package-name", "plain", "Plain.res"],
  '@module("./shapes.js") is relative to this file, but the compiler was not given the directory of this file in its package.',
);
await plainError(
  [
    "-I",
    ".",
    "-I",
    "../rescript",
    "-bs-package-name",
    "instance_of_relative_module",
    "Use.res",
  ],
  'Cannot import the class Circle from "instance_of_relative_module/src/shapes/shapes.js" to recognize its instances: the compiler was not given the directory of this file in its package.',
);

// A path that leaves the package is imported by the modules of the package,
// and has no path from elsewhere: a check there is an error, and a function
// with one is called, not inlined
assert.deepEqual(
  await plainImports([
    "-bs-package-name",
    "outside",
    "-bs-source-dir",
    ".",
    "-bs-project-root",
    ".",
    "-bs-package-output",
    "commonjs:.:.js",
    "-bs-no-version-header",
    "Outside.res",
  ]).then(() =>
    fs.readFile(path.join(plain, "Outside.js"), "utf8").then(specifiers),
  ),
  ["../outside.js"],
);
// A source directory is passed as configured, such as "sub/.." for the
// root: the check in the declaring module imports the file beside it
assert.deepEqual(
  await plainImports([
    "-bs-package-name",
    "plain",
    "-bs-source-dir",
    "sub/..",
    "-bs-project-root",
    ".",
    "-bs-package-output",
    "commonjs:.:.js",
    "-bs-no-version-header",
    "Plain.res",
  ]).then(() =>
    fs.readFile(path.join(plain, "Plain.js"), "utf8").then(specifiers),
  ),
  ["./shapes.js"],
);
await plainError(
  ["-I", ".", "UseOutside.res"],
  'Cannot import the class Outside from "outside/../outside.js" to recognize its instances: its file is outside its package, so only the modules of that package can import it.',
);
assert.deepEqual(await plainImports(["-I", ".", "CallOutside.res"]), [
  "outside/./Outside.js",
]);

// Mover.res names the shapes.js beside it. In the directory of Shapes.res
// that is another file, so the next build compiles the module that matches
// on its class again, with the import of that file.
const mover = path.join(import.meta.dirname, "src/moving/Mover.res");
const moved = path.join(import.meta.dirname, "src/shapes/Mover.res");
await check("src/app/Moves.mjs", ["../moving/shapes.js"], circleOrPlain);
await fs.rename(mover, moved);
try {
  await execBuildOrThrow();
  assert.deepEqual(await jsImports("src/app/Moves.mjs"), [
    "../shapes/shapes.js",
  ]);
} finally {
  await fs.rename(moved, mover);
  await fs.rm(path.join(import.meta.dirname, "src/shapes/Mover.mjs"), {
    force: true,
  });
}

await execClean();

// What a file-based class rejects, each at the declaration
const failed = await rejected.execBuild();
assert.notEqual(failed.status, 0, "the build of rejected fails");
const errors = stripVTControlCharacters(failed.stdout + failed.stderr);

/**
 * The build reports `message` for the file `file`.
 *
 * @param {string} file
 * @param {string} message
 */
function reports(file, message) {
  const start = errors.indexOf(file);
  assert.notEqual(start, -1, `an error in ${file}`);
  const end = errors.indexOf("We've found a bug for you!", start);
  const report = errors.slice(start, end === -1 ? undefined : end);
  assert.ok(
    report.replace(/\s+/g, " ").includes(message),
    `${file} reports: ${message}\n${report}`,
  );
}

// Two types of one file's class in a variant, declared in two files of a
// directory or by two paths from two directories
const twice =
  'At most one case can be an instance of Circle from "rejected/src/geo/shapes.js".';
reports(path.join("geo", "Twice.res"), twice);
reports(path.join("app", "Spelled.res"), twice);

// The same path from two directories is two files: a signature is not
// matched, and an annotation is not the abbreviated type's
reports(
  path.join("app", "OtherFile.res"),
  'Actual declaration: instances of Circle from "rejected/src/app/shapes.js" Expected declaration: instances of Circle from "rejected/src/geo/shapes.js"',
);
reports(
  path.join("app", "Restated.res"),
  'instances of Circle from "rejected/src/geo/shapes.js" cannot be used as instances of Circle from "rejected/src/app/shapes.js" without a coercion.',
);

// A coercion by class: the same path from another directory is another
// class, and a private abbreviation that restates its class names none
reports(
  path.join("app", "CoerceOther.res"),
  'Shapes.circle is the class Circle from "rejected/src/geo/shapes.js" and declares no superclass. circle is the class Circle from "rejected/src/app/shapes.js" and declares no superclass.',
);
reports(
  path.join("app", "CoerceRestated.res"),
  "Type Shapes.circle is not a subtype of restated",
);

await rejected.execClean();
