const assert = require("node:assert/strict");
const { rescript_compiler, rescript_analysis } = require("./packages/compiler-with-analysis.js");

// Both compiler and completion use only the ordinary compiler metadata.
// No generated JavaScript is run.
for (const name of [
  "compiler-builtins",
  "@rescript/belt",
  "@rescript/react",
  "@rescript/react-dom",
]) {
  require(`./packages/${name}/cmij.js`);
}
assert.equal(rescript_analysis.api_version, "1");
assert.equal(rescript_analysis.compiler_api_version, rescript_compiler.api_version);
const compiler = rescript_compiler.make();
const compileSource = "let nums = [1,2,3]\nlet updated = nums->Array.map(x => x + 1)";
const expectedCompile = compiler.rescript.compile(compileSource);
assert.equal(expectedCompile.type, "success");
function complete(source, openModules = [], experimentalFeatures = []) {
  const offset = source.indexOf("|");
  assert.notEqual(offset, -1);
  const prefix = source.slice(0, offset);
  const line = prefix.split("\n").length - 1;
  const character = prefix.split("\n").at(-1).length;
  return rescript_analysis.complete(
    source.replace("|", ""),
    line,
    character,
    openModules,
    experimentalFeatures,
    false,
  );
}
function candidate(result, name) {
  assert.ok(result, `No result for ${name}`);
  const item = result.items.find(item => item.label === name);
  assert.ok(item, `Missing ${name}: ${result.items.map(item => item.label).join(", ")}`);
  return item;
}
const array = complete("let a = Array.|");
assert.match(candidate(array, "map").detail, /array/);
assert.ok(!array.items.some(item => item.label === "getOrThrow"));
assert.match(candidate(complete("let a = Option.ma|"), "map").detail, /option/);
assert.match(candidate(complete("let a = List.ma|"), "map").detail, /list/);
assert.match(candidate(complete("let a = React.useSta|"), "useState").detail, /state/);
assert.match(candidate(complete("let a = Belt.Array.ma|"), "map").detail, /array/);
assert.equal(candidate(complete("let someValue = 42\nlet a = someV|"), "someValue").detail, "int");
assert.equal(candidate(complete('let someValue = "hello"\nlet a = someV|'), "someValue").detail, "string");
assert.ok(!complete("let notInScope = () => {let localOnly = 42; localOnly}\nlet a = localO|").items.some(item => item.label === "localOnly"));
assert.equal(candidate(complete('type person = {name: string, age: int}\nlet p = {name: "x", age: 2}\nlet a = p.na|'), "name").detail, "string");
assert.equal(candidate(complete("let f = () => {let? Some(number) = Some(42); Some(num|)}", [], ["LetUnwrap"]), "number").detail, "int");
assert.match(candidate(complete("let a = map|", ["Array"]), "map").detail, /array/);
assert.ok(!complete("let a = map|").items.some(item => item.label === "map"));
const middle = complete('let x = "😀"; let a = Array.ma|zz');
assert.match(candidate(middle, "map").detail, /array/);
assert.deepEqual(middle.range, {
  start: {line: 0, character: 28},
  end: {line: 0, character: 32},
});
assert.equal(complete('let x = "Array.ma|"'), null);
assert.equal(complete("// Array.ma|").items.length, 0);
assert.match(candidate(complete("let malformed = !!!\nlet a = Array.ma|"), "map").detail, /array/);
assert.match(candidate(complete("let a = Array.ma|\nlet incomplete = "), "map").detail, /array/);
for (const [module, name] of [["Dict", "get"], ["Promise", "then"], ["Date", "now"], ["Temporal.Instant", "fromString"], ["Intl.NumberFormat.Grouping", "parseJsValue"]]) {
  assert.ok(candidate(complete("let value = " + module + ".|"), name).detail);
}
for (const name of ["Dict", "Promise", "Date"]) {
  assert.ok(complete("let value = " + name + ".|").items.length > 10);
}
assert.deepEqual(compiler.rescript.compile(compileSource), expectedCompile);
compiler.setExperimentalFeatures(["LetUnwrap"]);
const featureSource = "let f = () => {let? Some(number) = Some(42); Some(number)}";
const expectedFeature = compiler.rescript.compile(featureSource);
assert.equal(expectedFeature.type, "success");
complete("let value = Array.ma|");
assert.deepEqual(compiler.rescript.compile(featureSource), expectedFeature);
console.log("Browser analysis completion tests passed");
