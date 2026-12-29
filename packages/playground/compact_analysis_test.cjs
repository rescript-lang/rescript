const assert = require("node:assert/strict");
const fs = require("node:fs");
const path = require("node:path");
const zlib = require("node:zlib");
const combined = process.argv[2] !== "compiler-only";
const root = __dirname;
const filename = combined ? "combined.js" : "compiler.js";
const {rescript_compiler, rescript_analysis} = require(path.join(root, filename));
for (const name of ["compiler-builtins", "@rescript/belt", "@rescript/react", "@rescript/react-dom"]) {
  require(path.join(root, "packages", name, "cmij.js"));
}
const compiler = rescript_compiler.make();
const source = "let nums = [1,2,3]\nlet updated = nums->Array.map(x => x + 1)";
const compile = () => {
  const result = compiler.rescript.compile(source);
  assert.equal(result.type, "success", JSON.stringify(result));
  return result.js_code;
};
const original = compile();
if (combined) {
  function complete(source, openModules = [], experimentalFeatures = []) {
    const cursor = source.indexOf("|");
    const prefix = source.slice(0, cursor);
    return rescript_analysis.complete(source.replace("|", ""), prefix.split("\n").length-1, prefix.split("\n").at(-1).length, openModules, experimentalFeatures, false);
  }
  function candidate(result, name) {
    const item = result?.items.find(i => i.label === name);
    assert.ok(item, "Missing " + name + ": " + JSON.stringify(result));
    return item;
  }
  const arr = complete("let v = Array.|");
  assert.match(candidate(arr,"map").detail,/array/);
  assert.equal(arr.items.length, 91);
  assert.ok(!arr.items.some(item=>item.label==="getOrThrow"));
  for (const [module,name] of [["Option","map"],["List","map"],["Dict","get"],["Promise","then"],["Date","now"],["React","useState"],["Belt.Array","map"]]) {
    const item=candidate(complete("let v = "+module+".|"),name);
    assert.ok(item.detail, module);
    console.log(module,name,item.detail,Boolean(item.documentation));
  }
  assert.equal(candidate(complete("let someValue = 42\nlet v = someV|"),"someValue").detail,"int");
  assert.equal(candidate(complete('let someValue = "str"\nlet v = someV|'),"someValue").detail,"string");
  assert.equal(candidate(complete('type person = {name: string, age: int}\nlet p={name:"x", age:2}\nlet v=p.na|'),"name").detail,"string");
  assert.ok(!complete("let f = () => {let localOnly = 42; localOnly}\nlet v = localO|").items.some(item=>item.label==="localOnly"));
  assert.equal(candidate(complete("let f=()=>{let? Some(number)=Some(42); Some(num|)}",[],["LetUnwrap"]),"number").detail,"int");
  assert.match(candidate(complete("let v=map|",["Array"]),"map").detail,/array/);
  assert.ok(!complete("let v=map|").items.some(item=>item.label==="map"));
  const middle=complete('let x = "😀"; let a = Array.ma|zz');
  assert.match(candidate(middle,"map").detail,/array/);
  assert.deepEqual(middle.range,{start:{line:0,character:28},end:{line:0,character:32}});
  assert.equal(complete('let x = "Array.ma|"'),null);
  assert.equal(complete("// Array.ma|").items.length,0);
  assert.match(candidate(complete("let malformed = !!!\nlet a = Array.ma|"),"map").detail,/array/);
  assert.match(candidate(complete("let a = Array.ma|\nlet incomplete = "),"map").detail,/array/);
  assert.equal(compile(),original);
  console.log("CMI-only completion tests passed");
}
for(let i=0;i<30;i++)compile();
const start=performance.now();for(let i=0;i<300;i++)compile();
console.log(JSON.stringify({mode:filename,elapsedMs:performance.now()-start,sourceBytes:Buffer.byteLength(source)}));
const compressed = p => { const b=fs.readFileSync(p); return {raw:b.length,gzip:zlib.gzipSync(b,{level:9}).length,brotli:zlib.brotliCompressSync(b,{params:{[zlib.constants.BROTLI_PARAM_QUALITY]:11}}).length}; };
console.log(JSON.stringify({mode:filename,script:compressed(path.join(root,filename)),metadata:compressed(path.join(root,"packages/compiler-builtins/cmij.js"))}));
