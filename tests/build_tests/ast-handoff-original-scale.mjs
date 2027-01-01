import fs from 'node:fs';
import path from 'node:path';
import os from 'node:os';
import assert from 'node:assert/strict';
import {createHash} from 'node:crypto';
import {spawnSync} from 'node:child_process';

const [lab, baseline, candidate, out] = process.argv.slice(2).map(p=>path.resolve(p));
const binary=path.join(lab,'node_modules/@rescript/linux-x64/bin/rescript.exe');
const digest=p=>createHash('sha256').update(fs.readFileSync(p)).digest('hex');
const identities={baseline:digest(baseline),candidate:digest(candidate)};
assert.notEqual(identities.baseline,identities.candidate,'Expect different native compiler binaries');
assert(!fs.existsSync(out));
fs.mkdirSync(out,{recursive:true});
const rows=[], runs=[];
let expectedSizes;
for(const pair of [1,2]){
  for(const compiler of pair===1?['baseline','candidate']:['candidate','baseline']){
    fs.copyFileSync(compiler==='baseline'?baseline:candidate,binary);
    fs.chmodSync(binary,0o755);
    const dir=path.join(out,'pair-'+pair+'-'+compiler);
    const nativeCompilerRef=compiler==='baseline'?process.env.BASE:process.env.CANDIDATE;
    assert.match(nativeCompilerRef,/^[0-9a-f]{40}$/);
    const env={...process.env,SIZES:'28,280,2800',SAMPLES:'2',OUT:dir,NATIVE_COMPILER_REF:nativeCompilerRef};
    delete env.PACKING;
    delete env.RESCRIPT_TRACE;
    delete env.OCAMLRUNPARAM;
    delete env.RESCRIPT_COMPILER_DOMAINS;
    console.log('Original scalability workload:',pair,compiler);
    const result=spawnSync(process.execPath,[path.join(lab,'scale.mjs')],{cwd:lab,env,stdio:'inherit'});
    assert.equal(result.status,0,result.error?.message??"Original benchmark process failed");
    const doc=JSON.parse(fs.readFileSync(path.join(dir,'results.json'),'utf8'));
    assert.equal(doc.binarySha256['@rescript/linux-x64/bin/rescript.exe'],identities[compiler]);
    assert.equal(doc.nativeCompilerVersion,'rescript '+process.env.NATIVE_VERSION);
    assert.equal(doc.nativeCompilerRef,nativeCompilerRef);
    assert.deepEqual(doc.sizes.map(x=>x.n),[28,280,2800]);
    assert.equal(doc.samples,2);
    assert.equal(doc.rows.filter(x=>x.status===0).length,72);
    assert.equal(doc.rows.filter(x=>x.status!==0).length,18);
    for(const row of doc.rows.filter(x=>x.status===0&&x.lane==='rs')){
      assert.equal(row.compiledModules,({cold:row.n,'warm-noop':0,'leaf-body-edit':1,'shared-type-edit':row.n})[row.phase]);
    }
    if(!expectedSizes)expectedSizes=doc.sizes;
    else assert.deepEqual(doc.sizes,expectedSizes,'Original source, graph, runtime and emitted JS fingerprints must match exactly');
    runs.push({pair,compiler,nativeCompilerVersion:doc.nativeCompilerVersion,nativeCompilerRef:doc.nativeCompilerRef,identity:doc.binarySha256,packages:doc.packages});
    rows.push(...doc.rows.map(row=>({...row,compiler,pair})));
    fs.writeFileSync(path.join(out,'partial.json'),JSON.stringify({identities,runs,rows},null,2));
  }
}
assert.equal(rows.filter(x=>x.status===0).length,288);
assert.equal(rows.filter(x=>x.status!==0).length,72);
const median=xs=>{let s=xs.slice().sort((a,b)=>a-b);return (s[(s.length-1)>>1]+s[s.length>>1])/2;};
const stat=xs=>({median:median(xs),min:Math.min(...xs),max:Math.max(...xs),samples:xs.length});
const summary=[];
for(let n of [28,280,2800])for(let phase of ['cold','warm-noop','leaf-body-edit','shared-type-edit']){
  const lane=(compiler,lane)=>rows.filter(r=>r.status===0&&r.n===n&&r.phase===phase&&r.compiler===compiler&&r.lane===lane);
  const a=lane('baseline','rs'),b=lane('candidate','rs');
  assert.equal(a.length,4);assert.equal(b.length,4);
  const match=(row,collection)=>collection.find(r=>r.sample===row.sample&&r.pair===row.pair).ms;
  const ts=lane('candidate','ts-emit');
  summary.push({n,phase,rsBaseline:stat(a.map(x=>x.ms)),rsCandidate:stat(b.map(x=>x.ms)),tsCheckBaseline:stat(lane('baseline','ts').map(x=>x.ms)),tsCheckCandidate:stat(lane('candidate','ts').map(x=>x.ms)),tsEmitBaseline:stat(lane('baseline','ts-emit').map(x=>x.ms)),tsEmitCandidate:stat(ts.map(x=>x.ms)),pairedCandidateOverBaseline:median(a.map(x=>match(x,b)/x.ms)),pairedCandidateOverTsEmit:median(b.map(x=>x.ms/match(x,ts)))});
}
const doc={identities,host:{cpu:os.cpus()[0]?.model,cpus:os.availableParallelism(),memory:os.totalmem(),node:process.version},runs,sizes:expectedSizes,rows,summary};
fs.writeFileSync(path.join(out,'results.json'),JSON.stringify(doc,null,2));
console.table(summary.map(x=>({n:x.n,phase:x.phase,rsBefore:x.rsBaseline.median.toFixed(1),rsAfter:x.rsCandidate.median.toFixed(1),tsEmitBeforeRuns:x.tsEmitBaseline.median.toFixed(1),tsEmitAfterRuns:x.tsEmitCandidate.median.toFixed(1),tsCheckAfterRuns:x.tsCheckCandidate.median.toFixed(1),pairedCandidateOverBaseline:x.pairedCandidateOverBaseline.toFixed(3)})));
