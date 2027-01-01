import fs from 'node:fs';
import path from 'node:path';
import {pathToFileURL} from 'node:url';
import os from 'node:os';
import {createHash} from 'node:crypto';
import {performance} from 'node:perf_hooks';
import {spawnSync} from 'node:child_process';
import assert from 'node:assert/strict';

const [labDir, baseline, candidate, outDir] = process.argv.slice(2).map(p=>path.resolve(p));
const {packedWorkload} = await import(pathToFileURL(path.join(labDir,'packed.mjs')));
const logicalN = Number(process.env.BENCH_LOGICAL_N ?? 2800);
const sizes = (process.env.BENCH_SIZES ?? '280,2800').split(',').map(Number);
const samples = Number(process.env.BENCH_SAMPLES ?? 4);
const nodeModules = path.join(labDir,'node_modules');
const binary = path.join(nodeModules,'@rescript/linux-x64/bin/rescript.exe');
const cli = path.join(nodeModules,'rescript/cli/rescript.js');
const digest = value=>createHash('sha256').update(value).digest('hex');
const name=i=>'M'+String(i).padStart(4,'0');
const parents=i=>i===1?[]:[...new Set([Math.floor(i/2),Math.floor(i/3)].filter(x=>x>=1))];
const shared = `type item = {id: int, label: string, weight: int}
type decision = Add(int) | Keep | Rename(string)
let apply = (value: item, decision: decision): item =>
  switch decision {
  | Add(n) => {...value, weight: value.weight + n}
  | Keep => value
  | Rename(label) => {...value, label}
  }
`;
assert(!fs.existsSync(outDir),'Use a new output directory');
fs.mkdirSync(outDir,{recursive:true});
const identity={baseline:digest(fs.readFileSync(baseline)),candidate:digest(fs.readFileSync(candidate))};
function expected(leaf=false){
 const rows=[];
 for(let i=1;i<logicalN;i++)for(let weight of [0,logicalN+7]){
  let w=weight>i?weight+i:weight;
  rows.push([i%13,'value-'+i,w,w+i+parents(i).reduce((s,p)=>s+i%13+p,0)+1+(leaf&&i===logicalN-1?1:0)]);
 }
 return digest(JSON.stringify(rows)+'\n');
}
function generate(n){
 const dir=path.join(outDir,'n'+n),src=path.join(dir,'src');
 fs.mkdirSync(src,{recursive:true});
 fs.symlinkSync(nodeModules,path.join(dir,'node_modules'),'dir');
 fs.writeFileSync(path.join(dir,'package.json'),JSON.stringify({name:'scale-rs-'+n,type:'module',dependencies:{rescript:'13.0.0-alpha.8','@rescript/runtime':'13.0.0-alpha.8'}}));
 fs.writeFileSync(path.join(dir,'rescript.json'),JSON.stringify({name:'scale-rs-'+n,sources:['src'],'package-specs':{module:'esmodule','in-source':true},suffix:'.res.mjs'}));
 let w=packedWorkload(n,logicalN,'rs',parents,name);
 fs.writeFileSync(path.join(src,'Shared.res'),shared);
 for(const [m,s] of w.sources)fs.writeFileSync(path.join(src,m+'.res'),s);
 fs.writeFileSync(path.join(dir,'verify.mjs'),w.verify);
 return {n,dir,src,lib:path.join(dir,'lib/rescript'),imports:w.imports,ref:expected(),leafRef:expected(true),baseline:null};
}
function run(dir,args){
 const env={...process.env};delete env.RESCRIPT_TRACE;delete env.OCAMLRUNPARAM;delete env.RESCRIPT_COMPILER_DOMAINS;
 const start=performance.now();
 const p=spawnSync(process.execPath,args,{cwd:dir,env,encoding:'utf8',maxBuffer:32*1024*1024});
 const ms=performance.now()-start;
 assert.equal(p.status,0,p.stdout+'\n'+p.stderr); return {ms,stdout:p.stdout,stderr:p.stderr};
}
function clean(p){
 fs.rmSync(path.join(p.dir,'lib'),{recursive:true,force:true});
 for(const f of fs.readdirSync(p.src).filter(x=>x.endsWith('.res.mjs')))fs.unlinkSync(path.join(p.src,f));
}
function hashFiles(dir,suffix){
 let files=fs.readdirSync(dir).filter(x=>x.endsWith(suffix)).sort(),h=createHash('sha256'),bytes=0,modes={};
 for(let f of files){let absolute=path.join(dir,f),b=fs.readFileSync(absolute),mode=fs.statSync(absolute).mode&0o777;h.update(f+'\0');h.update(b);bytes+=b.length;modes[mode]=(modes[mode]??0)+1}
 return {count:files.length,bytes,sha256:h.digest('hex'),modes};
}
function fingerprints(p){
 let res={source:hashFiles(p.src,'.res'),js:hashFiles(p.src,'.res.mjs')};
 for(let ext of ['.ast','.cmi','.cmj','.cmt'])res[ext]=hashFiles(p.lib,ext);
 for(let [k,v] of Object.entries(res))assert.equal(v.count,p.n,k);
 assert(!fs.readdirSync(p.lib).some(x=>x.startsWith('.rescript-write-')),'Leftover staging file');
 return res;
}
function verify(p,leaf=false){assert.equal(digest(run(p.dir,['verify.mjs']).stdout),leaf?p.leafRef:p.ref);}
function verifyGraph(p){
 for(let [module,imports] of p.imports){
  let s=fs.readFileSync(path.join(p.src,module+'.res.mjs'),'utf8');
  let actual=[...s.matchAll(/from "\.\/([A-Za-z0-9]+)(?:\.res)?\.mjs"/g)].map(m=>m[1]).sort();
  assert.deepEqual(actual,imports);
 }
}
function editFile(file,func,action){let prev=fs.readFileSync(file,'utf8'),next=func(prev);assert.notEqual(next,prev);fs.writeFileSync(file,next);try{action()}finally{fs.writeFileSync(file,prev)}}
function leafEdit(s){let at=s.lastIndexOf(' + 1');assert(at>=0);return s.slice(0,at)+' + 2'+s.slice(at+4);}
function measure(p, lane, phase, sample, cols){
 let r=run(p.dir,[cli,'build']),c=Number((r.stdout+'\n'+r.stderr).match(/Compiled (\d+) modules?/i)?.[1]);
 assert.equal(c,cols,r.stdout+'\n'+r.stderr);
 rows.push({n:p.n,lane,phase,sample,ms:r.ms,compiled:c});
 console.log(p.n,lane,phase,sample,r.ms.toFixed(1),c);
}
const rows=[],projects=sizes.map(generate);
for(let sample=1;sample<=samples;sample++)for(let p of sample%2?projects:[...projects].reverse()){
 for(let lane of sample%2?['baseline','candidate']:['candidate','baseline']){
  fs.copyFileSync(lane==='baseline'?baseline:candidate,binary);fs.chmodSync(binary,0o755);
  clean(p);measure(p,lane,'cold',sample,p.n);verify(p);verifyGraph(p);
  let current=fingerprints(p);
  if(p.baseline===null)p.baseline=current;else assert.deepEqual(current,p.baseline,'Compiler outputs differ');
  measure(p,lane,'warm-noop',sample,0);
  assert.deepEqual(fingerprints(p),p.baseline);
  editFile(path.join(p.src,name(p.n-1)+'.res'),leafEdit,()=>{measure(p,lane,'leaf-body-edit',sample,1);verify(p,true)});
  run(p.dir,[cli,'build']);assert.deepEqual(fingerprints(p),p.baseline);
  editFile(path.join(p.src,'Shared.res'),s=>s.replace('weight: int}', 'weight: int, note?: string}'),()=>{measure(p,lane,'shared-type-edit',sample,p.n);verify(p)});
  run(p.dir,[cli,'build']);assert.deepEqual(fingerprints(p),p.baseline);
 }
 fs.writeFileSync(path.join(outDir,'partial.json'),JSON.stringify({identity,rows},null,2));
}
const median=xs=>{let s=xs.slice().sort((a,b)=>a-b);return (s[(s.length-1)>>1]+s[s.length>>1])/2;};
const summary=[];
for(let n of sizes)for(let phase of ['cold','warm-noop','leaf-body-edit','shared-type-edit']){
 const get=lane=>rows.filter(r=>r.n===n&&r.phase===phase&&r.lane===lane).map(r=>r.ms);
 let a=get('baseline'),b=get('candidate');summary.push({n,phase,baseline:median(a),candidate:median(b),pairedRatio:median(a.map((x,i)=>b[i]/x)),baselineMin:Math.min(...a),baselineMax:Math.max(...a),candidateMin:Math.min(...b),candidateMax:Math.max(...b)});
}
assert.equal(rows.length,samples*sizes.length*2*4);
let result={identity,host:{cpu:os.cpus()[0]?.model,cpus:os.availableParallelism(),memory:os.totalmem(),node:process.version},samples,logicalN,projects:projects.map(p=>({n:p.n,artifacts:p.baseline,ref:p.ref,leafRef:p.leafRef})),rows,summary};
fs.writeFileSync(path.join(outDir,'results.json'),JSON.stringify(result,null,2));
console.table(summary);
