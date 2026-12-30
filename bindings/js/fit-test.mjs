import {fitControls} from './families.mjs';
import {modifierRoute} from './modifier-test-routes.mjs';
import {selectedFamily} from './test-register.mjs';
import test from './test-register.mjs';
import assert from 'node:assert/strict';
import {readFileSync,writeFileSync} from 'node:fs';
import create from '../../build/js/univariateML.mjs';
const m=await create();
const cases=JSON.parse(readFileSync(new URL('../../build/js/generated/fit-cases.json',import.meta.url)),(_,v)=>v==='Inf'||v==='Infinity'?Infinity:v==='-Inf'||v==='-Infinity'?-Infinity:v==='NaN'?NaN:v);
if(process.env.FIT_CAPTURE) {
 const selected=new Set(process.env.FIT_CAPTURE.split(','));
 const capture=cases.filter(c=>selected.has(c.id)).map(c=>({id:c.id,g:c.g,result:m['fit'+c.id](new Float64Array(c.g.data),c.held,c.control)}));
 writeFileSync('build/scratch/wasm-fit-capture.json',JSON.stringify(capture,null,2));
}
// TASK-151.1: the frozen tlambda sample still carries legacy estimates.
// Independent 50-digit reference; golden.json is owned by TASK-149.1.
// Evidence: dev/research/evaluations/2026-11-08-tlambda-speed-impl-data/golden-checks.json
const profileReferences={tlambda:{mu:0.04752470769410265657093355,sigma:1.098815160848591024380682,lambda:0.1844784658509907723491377}};
for(const c of cases) {
 if(!selectedFamily(c.id)) continue;
 if(process.env.FIT_FAMILY && !process.env.FIT_FAMILY.split(/[,|]/).includes(c.id)) continue;
 const fit=(held,control=c.control)=>m['fit'+c.id](new Float64Array(c.g.data),held,control);
 test(`${c.id} shared golden`,()=>{
  const r=fit(c.held);assert.equal(r.error,undefined,r.error);assert.equal(r.status,'Ok');
  const reference=profileReferences[c.id];
  for(const [k,v] of Object.entries(reference??c.g.estimates)) {
   const tolerance=reference?1e-10:(c.tolerances[k]??c.tol);
   assert.ok(r.estimates[k]===v || Math.abs(r.estimates[k]-v)<=tolerance*((c.tolerance_scales[k]??0)+Math.max(Math.abs(v),Math.abs(r.estimates[k]))),`${k}: ${r.estimates[k]} vs ${v} tolerance ${tolerance}`);
  }
  assert.ok(Math.abs(r.logLik-c.g.logLik)<=c.ll_tol*(c.ll_scale+Math.max(Math.abs(r.logLik),Math.abs(c.g.logLik))),`${r.logLik} vs ${c.g.logLik}`);
 });
 test(`${c.id} all held subsets`,()=>{
  const names=Object.keys(c.g.estimates);
  for(let mask=0;mask<1<<names.length;mask++) {
   const held=Object.fromEntries(names.filter((_,i)=>mask>>i&1).map(k=>[k,c.g.estimates[k]]));
   const r=fit(held);
   const rule=c.holds.find(h=>h.held.length===Object.keys(held).length && h.held.every(k=>k in held));
   if(rule) {
    const label=`${c.id} held ${rule.held.join('+') || 'none'}`;
    const [kind,reason]=rule.status==='no-mle' ? ['nomle','unbounded'] : ['unsupported','unsupported'];
    assert.ok(r.error,label);
    assert.equal(r.kind,kind,label);
    assert.equal(r.reason,reason,label);
    const invalid=m['fit'+c.id](new Float64Array(),held,c.control);
    assert.equal(invalid.kind,'invalid',label);
    assert.equal(invalid.reason,'invalid-input',label);
    continue;
   }
   if(r.error) {
    if(c.id==='cmb' && !('size' in held) && !('nu' in held) && /not implemented for this sample|not excluded|work budget/i.test(r.error)) continue;
    if(c.id==='bbinom' && mask===0 && c.g.data.some(x=>x!==0) && r.kind==='unsupported' && r.error.startsWith('Estimating size together with both shapes is not implemented.')) continue;
    if(c.id==='hyper' && (!Object.keys(held).length || (Object.keys(held).length===1 && ('m' in held || 'k' in held))) && /numerical failure|not excluded/i.test(r.error)) continue;
    const reasons=c.limits.map(l=>l.message||l.model&&`ml${l.model}`||l.name&&l.name.replace(/^shifted /,'').split(';')[0]||'').filter(Boolean);
    assert.ok(reasons.some(s=>r.error.toLowerCase().includes(s.toLowerCase())),`${JSON.stringify(held)}: ${r.error}`);
   } else {
    for(const [k,v] of Object.entries(held)) assert.equal(r.estimates[k],v);
    assert.ok(names.filter(k=>!(k in held)).every(k=>Number.isFinite(r.estimates[k])));
    assert.ok(r.logLik>=c.g.logLik-1e-6*c.g.n,`${JSON.stringify(held)}: logLik ${r.logLik}`);
   }
  }
 });
 test(`${c.id} held-value diagnostic`,()=>{
  for(const name of Object.keys(c.g.estimates)) {
   const held={...c.held,[name]:NaN};
   const r=fit(held);assert.ok(r.error,`${name}: ${JSON.stringify(r)}`);
  }
  for(const bad of [NaN,Infinity]) {
   const data=[...c.g.data];data[0]=bad;
   const invalid=m['fit'+c.id](new Float64Array(data),c.held,c.control);
   assert.ok(invalid.error,`${c.id} accepted nonfinite observations`);
  }
  if(c.integer) {
   const data=[...c.g.data];data[0]+=.5;
   const invalid=m['fit'+c.id](new Float64Array(data),c.held,c.control);
   assert.match(invalid.error,/representable finite integers/);
  }
 });
}

test('GB2 held power transfers non-unit conditional certificates and gamma witnesses',()=>{
 const y=new Float64Array([.03,.1,.3,.7,1,2,5,20]);
 const parent=m.fitbetapr(y,{shape1:2},{iterlim:1000});
 assert.equal(parent.error,undefined);
 for(const a of [.7,1,2]) {
  const x=y.map(v=>v**(1/a));
  const r=m.fitgb2(x,{shape2:a,shape3:2},{iterlim:1000});
  assert.equal(r.error,undefined,r.error);
  assert.ok(Math.abs(r.estimates.shape1/parent.estimates.shape2-1)<1e-6);
  assert.ok(Math.abs(r.estimates.scale/(parent.estimates.scale**(1/a))-1)<1e-6);
 }
 const r=m.fitgb2(new Float64Array(8).fill(2),{shape2:2,shape3:2},{});
 assert.equal(r.kind,'limit');assert.equal(r.model,'trgamma');
 assert.equal(r.estimates.shape1,2);assert.equal(r.estimates.shape2,2);
 const shifted=m.fitfpareto(new Float64Array(8).fill(4),{min:2,shape2:2,shape3:2},{});
 assert.equal(shifted.kind,'limit');assert.equal(shifted.model,'unavailable:shifted-trgamma');
 assert.equal(shifted.estimates.min,2);
});

test('Feller Pareto held-endpoint power face keeps its model identity',()=>{
 const r=m.fitfpareto(new Float64Array([3,3,2.5,2.25]),{min:2,shape1:1,scale:1},{});
 assert.equal(r.kind,'limit');assert.equal(r.model,'unavailable:shifted-power');
 assert.equal(r.estimates.min,2);
 assert.equal(r.estimates.alpha,1);assert.ok(r.estimates.beta>0);
});

test('scaled normal residuals preserve extreme units in every held subset',()=>{
 for(const unit of [1e-200,1e200]) for(let mask=0;mask<4;mask++) {
  const held={};if(mask&1)held.mean=0;if(mask&2)held.sd=unit;
  const mean=mask&1?0:1.5,sd=mask&2?1:mask&1?Math.sqrt(2.5):.5;
  const ll=-2*(Math.log(unit)+Math.log(sd)+.5*Math.log(2*Math.PI))-((1-mean)**2+(2-mean)**2)/(2*sd*sd);
  for(const [family,extra] of [['norm',{}],['tnorm',{a:-Infinity,b:Infinity}]]) {
   const r=family==='tnorm'?m.fitModifier('norm',new Float64Array([unit,2*unit]),[],held,'none',true,-Infinity,Infinity,false,1e-10,400):m['fit'+family](new Float64Array([unit,2*unit]),{...held,...extra},{});
   assert.equal(r.error,undefined,r.error);assert.equal(r.status,'Ok');
   assert.ok(Math.abs(r.estimates.mean/unit-mean)<1e-13);
   assert.ok(Math.abs(r.estimates.sd/unit-sd)<1e-13);
   assert.ok(Math.abs(r.logLik-ll)<1e-10);
  }
 }
 const collapsed=m.fitnorm(new Float64Array([0,0]),{mean:0},{});
 assert.ok(collapsed.error);
 assert.equal(m.fitnorm(new Float64Array([0,0]),{mean:0,sd:1e-200},{}).status,'Ok');
});

test('transformed normal and normalized scale families preserve extreme units',()=>{
 for(const unit of [1e-200,1e200]) {
  for(const [family,data,location,scale,jac] of [['lnorm',[1,1],'meanlog','sdlog',0],['logitnorm',[.5,.5],'mu','sigma',2*Math.log(4)]]) for(const held of [false,true]) {
   const args={[location]:unit};if(held)args[scale]=unit;
   const r=m['fit'+family](new Float64Array(data),args,{});
   assert.equal(r.error,undefined,r.error);assert.equal(r.status,'Ok');
   assert.ok(Math.abs(r.estimates[scale]/unit-1)<1e-13);
   assert.ok(Math.abs(r.logLik-(-2*(Math.log(unit)+.5*Math.log(2*Math.PI)+.5)+jac))<1e-10);
  }
  for(const [family,held] of [['hnorm',{mu:0}],['foldnorm',{mu:0}],['bhatt',{mu:0,a:0}]]) {
   const r=m['fit'+family](new Float64Array([unit,2*unit]),held,{});
   assert.equal(r.error,undefined,r.error);assert.equal(r.status,'Ok');
   assert.ok(Math.abs(r.estimates.sigma/unit-Math.sqrt(2.5))<1e-12);
   assert.ok(Number.isFinite(r.logLik));
  }
  const r=m.fitsnorm(new Float64Array([-1,...Array(10).fill(0),1].map(v=>v*unit)),{},{});
  assert.equal(r.error,undefined,r.error);assert.equal(r.status,'Ok');
  assert.ok(Math.abs(r.estimates.sd/unit-Math.sqrt(1/6))<1e-12);
 }
});

test('Gaussian face witnesses retain extreme residual scales',()=>{
 for(const unit of [1e-200,1e200]) for(const [family,data,held,sd] of [
  ['huber',[-unit,unit],{},1],['emg',[-unit,-2*unit],{mu:0},Math.sqrt(2.5)]]) {
  const r=m['fit'+family](new Float64Array(data),held,{});
  assert.equal(r.kind,'limit',JSON.stringify(r));assert.equal(r.model,'norm');
  assert.ok(Number.isFinite(r.limit_loglik));
  assert.ok(Math.abs(r.estimates.sd/unit-sd)<1e-12);
 }
});

test('sstd xi-only certificate, reflection, budget and half-t comparison',()=>{
 const x=new Float64Array([-2,-1,-.4,0,.2,.3,.5,1,2,5]);
 const a=m.fitsstd(x,{mean:0,sd:1,nu:5},{});
 assert.equal(a.error,undefined,a.error);
 const b=m.fitsstd(Float64Array.from(x,v=>-v*1e-20),{mean:0,sd:1e-20,nu:5},{});
 assert.equal(b.error,undefined,b.error);assert.ok(Math.abs(a.estimates.xi*b.estimates.xi-1)<1e-9);
 const budget=m.fitsstd(x,{mean:0,sd:1,nu:5},{iterlim:1});assert.equal(budget.kind,'budget');
 const tied=m.fitsstd(new Float64Array([-1,1]),{mean:0,sd:1,nu:5},{});assert.equal(tied.kind,'limit');assert.equal(tied.certified,false);assert.equal(tied.model,'unavailable:reflected-half-t');
 const face=m.fitsstd(new Float64Array([.5,1,1.5,2,2.5,3,10]),{mean:0,sd:1,nu:5},{});assert.equal(face.kind,'limit');assert.equal(face.model,'ht');assert.equal(face.estimates.nu,5);
 const reflected=m.fitsstd(new Float64Array([-.5,-1,-1.5,-2,-2.5,-3,-10]),{mean:0,sd:1,nu:5},{});
 assert.equal(reflected.kind,'limit');assert.equal(reflected.model,'unavailable:reflected-half-t');assert.equal(reflected.estimates.nu,5);
 const large=m.fitsstd(x,{mean:0,sd:1,nu:1e12},{});
 assert.equal(large.error,undefined,large.error);assert.equal(large.status,'Ok');
 assert.equal(large.estimates.nu,1e12);assert.ok(large.estimates.xi>0 && Number.isFinite(large.estimates.xi));
 const terms=m.dsstd(x,[0,1,1e12,large.estimates.xi],true,true);
 assert.ok(Math.abs([...terms].reduce((a,b)=>a+b,0)-large.logLik)<1e-11);
});

test('continuous fallback carries the per-fit certification flag',()=>{
 const x=new Float64Array([Math.exp(-1.1),Math.exp(-1)]);
 for(const [family,held] of [['burr',{scale:1}],['pareto4',{min:0,scale:1}]]) {
  const r=m['fit'+family](x,held,{});
  assert.equal(r.error,undefined,r.error);
  assert.equal(r.certified,false);
  assert.ok(Number.isFinite(r.logLik));
 }
});

test('unit beta-prime fallback keeps the scalar search beyond the generic shape guard', () => {
  const x=[1,1,1,1,6.00000001];
  for(const [data,held,name] of [[x,{shape1:1},'shape2'],[x.map(v=>1/v),{shape2:1},'shape1']]) {
    const f=m.fitbetapr(new Float64Array(data),held,{});
    assert.equal(f.error,undefined,f.error);
    assert.equal(f.status,'Ok');assert.equal(f.certified,false);
    assert.ok(f.estimates[name]>1e6);assert.ok(Number.isFinite(f.logLik));
  }
});

test('count fallback exposes per-fit certification',()=>{
 const limit=m.fithyper(new Float64Array([0,0,0,5,5,5]),{k:5},{});
 assert.equal(limit.kind,'limit');
 assert.equal(limit.model,'binom');
 assert.equal(limit.certified,true);
 assert.match(limit.error,/Use mlbinom/);
 assert.ok(Number.isFinite(limit.limit_loglik));
 assert.equal(limit.estimates.size,5);
 // Every urn visited loses to the Poisson limit.
 const r=m.fithyper(new Float64Array([0,100001]),{},{});
 assert.equal(r.kind,'budget');
 assert.match(r.error,/loses to the reachable Poisson face/);
 const f=m.fitModifier('binom',new Float64Array([1,2,2,3]),[],{size:5},'truncated',false,NaN,NaN,false,1e-10,200);
 assert.equal(f.status,'Ok');assert.equal(f.certified,true);
});

test('hyper held-design fallback retains its coefficient and certification flag',()=>{
 const x=new Float64Array([0,...Array(9).fill(1),2,2,2,3,3,3]);
 for(const coefficient of ['m','k']) {
  const r=m.fithyper(x,{[coefficient]:3},{});
  assert.equal(r.status,'Ok');
  assert.equal(r.error,undefined);
  assert.equal(r.certified,false);
  assert.equal(r.estimates[coefficient],3);
  assert.deepEqual(r.fixed,[coefficient]);
  assert.ok(Number.isFinite(r.logLik));
 }
});

test('hyper fallback exports the Poisson witness under its own model',()=>{
 const r=m.fithyper(new Float64Array([0,2]),{},{});
 assert.equal(r.status,'Ok');
 assert.equal(r.certified,false);
 const face=r.candidates.find(candidate=>candidate.model==='pois');
 assert.ok(face);
 assert.equal(face.lambda,1);
 assert.equal(face.m,undefined);
 assert.ok(face.loglik_lower>r.logLik);
});

test('hyper ledger exhaustion retains the rejected urn and the reachable face',()=>{
 for(const [x,urn,lambda] of [
  [[0,16],{m:31,N:174,k:47},8],
  [[0,0,0,0,1,2,2],{m:10,N:139,k:10},5/7]
 ]) {
  const r=m.fithyper(new Float64Array(x),{},{});
  assert.equal(r.kind,'budget');
  assert.equal(r.model,'pois');
  assert.deepEqual(r.estimates,{lambda});
  assert.match(r.error,/urn loses to the reachable Poisson face/);
  const rejected=r.candidates.find(candidate=>candidate.model==='hyper');
  assert.ok(rejected);
  for(const [name,value] of Object.entries(urn)) assert.equal(rejected[name],value);
  assert.ok(rejected.loglik_upper<r.limit_loglik);
  assert.equal(r.loglik_upper,Infinity);
 }
});

test('hyper support and held-population likelihoods at the binary64 count cap',()=>{
 const cap=Number.MAX_SAFE_INTEGER;
 for(const [x,held] of [
  [[1],{m:2**52+1,k:2**52}], [[0,1],{k:cap}], [[0,1],{m:cap}], [[0,cap],{}]
 ]) {
  const r=m.fithyper(new Float64Array(x),held,{});
  assert.equal(r.kind,'numerical');
  assert.match(r.error,/exceeds 2\^53 - 1/);
 }
 const n=cap-1;
 for(const [x,N,marks,draws,expected] of [
  [[cap-3,cap-2],cap,cap-2,cap-1,Math.log(2/cap)+Math.log1p(-2/cap)],
  [[n-2,n-1],n,n-1,n-1,-Math.log(n)+Math.log1p(-1/n)],
  [[n-8,n-8,n-7],n,n-4,n-4,Math.log(16/n)]
 ]) {
  const r=m.fithyper(new Float64Array(x),{N},{});
  assert.equal(r.status,'Ok');
  assert.equal(r.certified,true);
  assert.deepEqual(r.estimates,{m:marks,N,k:draws});
  assert.ok(Math.abs(r.logLik-expected)<1e-12);
 }
});

test('delegate follow-up keeps successful uncertified parent fits',()=>{
 const cases=[
  ['gb2',[Math.exp(-1.1),Math.exp(-1)],{shape3:1,scale:1}],
  ['fpareto',[Math.exp(-1.1),Math.exp(-1)],{min:0,shape3:1,scale:1}],
  ['sged',[.7321666961121761,2.2766042947262384,-.5491691631533211],{sd:1.0178559902092952,xi:1}],
  ['invparalogis',[.9998,.9999,1,1.0001,1.0003].map(v=>1/v),{}],
  ['pareto3',[1,1+Number.EPSILON],{min:0}]
 ];
 for(const [id,x,held] of cases){
  const requested={tol:id==='sged'?1e-8:1e-10,iterlim:1000};
  const control=Object.fromEntries(fitControls[id].map(name=>[name,requested[name]]));
  const r=m['fit'+id](new Float64Array(x),held,control);
  assert.equal(r.status,'Ok',id);assert.equal(r.certified,false,id);assert.ok(Number.isFinite(r.logLik),id);
 }
});
test('GEV and Frechet all-free fits expose per-fit certificate markers',()=>{
 const g=m.fitgev(new Float64Array([0,1,1,1,2,3,4]),{},{});
 assert.equal(g.error,undefined,g.error);assert.equal(g.certified,true);
 const x=Float64Array.from({length:50},(_,j)=>Math.pow(-Math.log((j+.5)/50),-.5));
 const f=m.fitfrechet(x,{},{});
 assert.equal(f.error,undefined,f.error);assert.equal(f.certified,true);
});

test('Frechet finite two-point cancellation retains an uncertified fit',()=>{
 const p=.45,mu=p*.1/(Math.sqrt(p*(1-p))+p);
 const f=m.fitfrechet(new Float64Array([...Array(9).fill(mu),...Array(11).fill(mu+1)]),{},{});
 assert.equal(f.error,undefined,f.error);assert.equal(f.certified,false);
 assert.ok(Math.abs(f.estimates.mu)<1e-12);
});

test('an unordered Frechet Gumbel comparison retains the finite search',()=>{
 const shape=.0041309589552387081;
 const x=Float64Array.from({length:80},(_,j)=>Math.expm1(-shape*Math.log(-Math.log((j+.5)/80)))/shape);
 const f=m.fitfrechet(x,{},{});
 assert.equal(f.error,undefined,f.error);assert.equal(f.certified,false);
 assert.ok(f.estimates.lambda>1e5);assert.ok(Number.isFinite(f.logLik));
});

test('GEV coupled support corners survive normalization and outer coverage',()=>{
 const cases=[[-.55225555774106538,1.2538261877399721,.35823280453135459],
  [1.696102873837644,-1.2511415791724954,-1.142128614350542],
  [36.78357020148276,62.016500801895056,79.137895173444065],
  [.47613503331464652,2.0186627711562051,1.3293650873876488]];
 for(const x of cases) {
  const f=m.fitgev(new Float64Array(x),{mu:0},{});
  assert.equal(f.error,undefined,f.error);assert.equal(f.certified,true);
  assert.equal(f.estimates.xi,-1);assert.equal(f.estimates.mu,0);
  assert.equal(f.estimates.sigma,Math.max(...x));
 }
});

test('Frechet held scale keeps coefficient accuracy at large shape',()=>{
 const data=new Float64Array([0,2.439431989742502e-10,3.8143577185678623e-10,4.835630784683076e-10,5.672827763092414e-10,6.39559960546876e-10,7.039885341342256e-10,7.626852482900404e-10,8.170100151971837e-10,8.678938678841064e-10,9.160041614109105e-10,9.618379426257206e-10,1.0057765731374957e-09,1.0481199241851868e-09,1.0891091362097427e-09,1.1289412737980342e-09,1.167780427913101e-09,1.2057650433661138e-09,1.2430135809538e-09,1.279628292216728e-09,1.3156989941975894e-09,1.3513048457980403e-09,1.3865166792470518e-09,1.4213985544131447e-09,1.4560084249382044e-09,1.4903998035720178e-09,1.5246223172837858e-09,1.5587222623736352e-09,1.5927433816287362e-09,1.6267270863679073e-09,1.6607136776869424e-09,1.6947413472578887e-09,1.7288476206189785e-09,1.763069801263839e-09,1.7974443045076782e-09,1.8320075456657037e-09,1.866796162097728e-09,1.9018474572973787e-09,1.937198734758283e-09,1.972889074330908e-09,2.008958221999535e-09,2.04544747806068e-09,2.082400141212304e-09,2.119861508553811e-09,2.157879541719865e-09,2.196504644835784e-09,2.2357909967851697e-09,2.2757963291653027e-09,2.316582592420957e-09,2.358217510156635e-09,2.4007736909581467e-09,2.4443308488386606e-09,2.488976247327912e-09,2.5348062537844385e-09,2.5819267834847892e-09,2.630456852337204e-09,2.6805287989262183e-09,2.732291171092527e-09,2.7859131668250825e-09,2.8415866326625405e-09,2.8995313927637767e-09,2.96000213229064e-09,3.0232943926122857e-09,3.0897556735354215e-09,3.159798533935998e-09,3.2339161348815537e-09,3.3127082188499912e-09,3.3969117518850567e-09,3.4874473309187692e-09,3.5854869073759232e-09,3.692554373380119e-09,3.810682325244841e-09,3.9426680809029335e-09,4.092513772313566e-09,4.266237030314812e-09,4.4735025683806384e-09,4.731339875441165e-09,5.074264231019754e-09,5.591473173360839e-09,6.696401322336953e-09]);
 const f=m.fitfrechet(data,{sigma:1},{});
 assert.equal(f.error,undefined,f.error);
 assert.ok(Math.abs(f.estimates.lambda/1008905594.239193-1)<1e-10);
 assert.ok(Math.abs(f.estimates.mu+.99999999837500435)<1e-10);
 assert.equal(f.estimates.sigma,1);
});

test('modifier knobs preserve zero fits, window likelihood and censoring', async () => {
  const api=await (await import("./index.mjs")).default();
  const x=new Float64Array([0,0,1,2,3,5]);
  const z=api.pois.fit(x,{}, {zero:'modified'});
  assert.ok(Math.abs(z.estimates.p0-1/3)<1e-14);
  const old=modifierRoute(api,'zmpois').fit(x);
  assert.ok(Math.abs(z.estimates.lambda/old.estimates.lambda-1)<1e-10);
  assert.deepEqual(api.pois.d(x,[z.estimates.lambda,z.estimates.p0],{zero:'modified'}),modifierRoute(api,'zmpois').d(x,[old.estimates.lambda,old.estimates.p0]));
  const pos=new Float64Array([1,1,2,3,5]);
  const a=api.pois.fit(pos,{}, {zero:'truncated'}),b=api.pois.fit(pos,{}, {truncate:[1,Infinity]});
  assert.equal(a.estimates.lambda,b.estimates.lambda);
  const c=api.pois.fit(pos,{}, {truncate:[1,5]});
  const mass=api.pois.d(new Float64Array([1,2,3,4,5]),[c.estimates.lambda],{truncate:[1,5]});
  assert.ok(Math.abs(Array.from(mass).reduce((a,b)=>a+b)-1)<1e-12);
  assert.deepEqual(Array.from(api.pois.q(new Float64Array([0,1]),[c.estimates.lambda],{truncate:[1,5]})),[1,5]);
  const censored={lower:new Float64Array([1,2,3,4]),upper:new Float64Array([1,Infinity,3,Infinity])};
  assert.equal(api.exp.fit(censored).estimates.rate,.2);
  assert.throws(()=>api.gamma.fit(censored),/censoring.*not implemented/);
  assert.throws(()=>api.cmp.fit(x,{}, {zero:'modified'}),/zero = "modified".*not implemented/);
  assert.throws(()=>api.pois.fit(x,{}, {zero:'modified',truncate:[0,5]}),/zero \+ truncate/);
});

test('conditional tails preserve tiny log complements and refuse unstable normalization', async () => {
  const api=await (await import('./index.mjs')).default();
  const x=new Float64Array([250]);
  const expected=api.geom.p(x,[.3],{log:true})[0];
  const actual=api.geom.p(x,[.3],{truncate:[0,Infinity],log:true})[0];
  assert.ok(actual<0);
  assert.ok(Math.abs(actual/expected-1)<1e-10);
  const first=api.geom.d([1e9],[.3],{truncate:[1e9,1e9+10]})[0];
  assert.ok(Math.abs(first/(.3/(1-.7**11))-1)<1e-12);
  assert.throws(()=>api.geom.d([1e9],[.3],{truncate:[1e9,1e9+256]}),/normalization.*floating-point accuracy/);
});

test('all remaining retirement routes preserve held coefficients and widened domains', async () => {
  const {default:createApi}=await import('./index.mjs');
  const api=await createApi();
  const x=new Float64Array([1,1,2,3,3]);
  const old=modifierRoute(api,'tbinom').fit(x,{a:0,b:5}),fit=api.binom.fit(x,{}, {truncate:[1,5]});
  assert.equal(fit.estimates.size,old.estimates.size);
  assert.equal(fit.estimates.prob,old.estimates.prob);
  assert.equal(fit.certified,old.certified);
  const counts=new Float64Array([0,1,1,2,4]);
  const log=api.lgser.fit(counts,{}, {zero:'modified'}),legacy=modifierRoute(api,'zmlogarithmic').fit(counts);
  assert.equal(log.estimates.theta,legacy.estimates.theta);
  assert.equal(log.estimates.p0,legacy.estimates.p0);
  assert.deepEqual(api.lgser.d(counts,[log.estimates.theta,log.estimates.p0],{zero:'modified'}),
    modifierRoute(api,'zmlogarithmic').d(counts,[legacy.estimates.theta,legacy.estimates.p0]));
  const data=new Float64Array([1,2,3,4,4,4]);
  const z=api.zeta.fit(data,{}, {truncate:[1,4]});
  assert.ok(z.estimates.s<0);
  const d=api.zeta.d(new Float64Array([1,2,3,4]),[z.estimates.s],{truncate:[1,4]});
  assert.ok(Math.abs(Array.from(d).reduce((a,b)=>a+b,0)-1)<1e-12);
  assert.deepEqual(Array.from(api.zeta.q(new Float64Array([0,1]),[-2],{truncate:[1,4]})),[1,4]);
});

test('binomial window iteration limits reach free and held size',async()=>{
  const {default:createApi}=await import('./index.mjs');
  const api=await createApi(),x=new Float64Array([1,1,2,3,3]);
  assert.throws(()=>api.binom.fit(x,{}, {truncate:[1,5],iterlim:1}),/budget|accuracy|precision/);
  assert.throws(()=>api.binom.fit(x,{size:12}, {truncate:[1,5],iterlim:1}),/budget|accuracy|precision/);
});

test('held windows and extreme finite zeta exponents bypass irrelevant searches',async()=>{
  const {default:createApi}=await import('./index.mjs');const api=await createApi();
  const p=api.pois.fit(new Float64Array([0,0]),{lambda:1e300},{truncate:[0,Infinity],iterlim:1});
  assert.equal(p.logLik,-2e300);
  const z=api.zeta.fit(new Float64Array([1,1]),{s:1e308},{truncate:[1,2147483647]});
  assert.equal(z.estimates.s,1e308);assert.ok(z.logLik===0);
});

test('finite zeta statistics retain accuracy for large uniform histograms',async()=>{
  const {default:createApi}=await import('./index.mjs');const api=await createApi();
  const x=new Float64Array(4000000);for(let k=0;k<4;k++)x.fill(k+1,k*1000000,(k+1)*1000000);
  const fit=api.zeta.fit(x,{}, {truncate:[1,4]});
  assert.ok(Math.abs(fit.estimates.s)<=1e-10);
  assert.ok(Math.abs(fit.logLik+x.length*Math.log(4))<=1e-10*x.length*Math.log(4));
});

test('explicit 512 work units retain the controlled binomial window solver',async()=>{
  const {default:createApi}=await import('./index.mjs');const api=await createApi();
  const fit=api.binom.fit(new Float64Array([0,1,2,3]),{size:1e308},{truncate:[0,Infinity],iterlim:512});
  assert.ok(Math.abs(fit.estimates.prob/(1.5e-308)-1)<1e-10);
  assert.ok(Math.abs(fit.logLik-(6*Math.log(1.5)-6-Math.log(12)))<1e-10);
});

test('finite zeta rounded score roots justify the requested tolerance',async()=>{
  const {default:createApi}=await import('./index.mjs');const api=await createApi();
  const x=new Float64Array([1,2,3,4]);let fit;
  try {fit=api.zeta.fit(x,{}, {truncate:[1,4],tol:1e-20});}
  catch(error) {assert.match(error.message,/accuracy/);}
  if(fit)assert.ok(Math.abs(fit.estimates.s)<=1e-20);
  assert.equal(api.zeta.fit(x,{s:0},{truncate:[1,4],tol:1e-20}).estimates.s,0);
});

test('discrete modifier windows use the conditional probability band in all modes', async()=>{
  const api=await (await import('./index.mjs')).default();
  for(const [id,p] of [['geom',[.5]],['nbinom',[2,.5]]])
    for(const truncate of [[2,5],[2,Infinity],[0,Infinity]])
      for(const lower of [true,false])for(const log of [false,true]) {
        const k=new Float64Array([2,3,4]);
        const flags={truncate,lower,log};
        const probability=api[id].p(k,p,flags),q=api[id].q(probability,p,flags);
        assert.deepEqual(Array.from(q),Array.from(k),`${id} ${truncate} ${lower} ${log}`);
      }
  for(const lower of [true,false])for(const log of [false,true]) {
    const p=Float64Array.from(lower?[8/15,12/15,14/15]:[7/15,3/15,1/15],v=>log?Math.log(v):v);
    assert.deepEqual(Array.from(api.geom.q(p,[.5],{truncate:[2,5],lower,log})),[2,3,4]);
  }
  const first=api.geom.q(new Float64Array([Math.log(1e-100)]),[1e-9],{truncate:[1e9,Infinity],log:true});
  assert.equal(first[0],1e9);
  assert.throws(()=>api.geom.q(new Float64Array([Math.log(2e-9)]),[1e-9],{truncate:[1e9,Infinity],log:true}),/quantile.*floating-point accuracy/);
  assert.ok(Number.isFinite(api.geom.q(new Float64Array([.8]),[1e-308],{truncate:[0,Infinity]})[0]));
});

test('modifier sampling inversion excludes the public conditional band', async()=>{
  const {modifierAPI}=await import('./modifiers.mjs');
  const module={
    pgeom:(x,p,lower,log)=>Float64Array.from(x,k=>{
      const ls=k<0?0:(Math.floor(k)+1)*Math.log1p(-p[0]);
      const v=lower?Math.log(-Math.expm1(ls)):ls;return log?v:Math.exp(v);
    }),
    dgeom:(x,p,log)=>Float64Array.from(x,k=>{const v=Math.log(p[0])+k*Math.log1p(-p[0]);return log?v:Math.exp(v);}),
    qgeom:()=>new Float64Array([Infinity]),
  };
  const modifier=modifierAPI(module,'geom',{zero:true,integer:true},{truncate:{status:'implemented'}});
  const u=new Float64Array([.5+Number.EPSILON]);
  assert.equal(modifier.evaluate('q',u,[.5],{truncate:[0,Infinity]})[0],0);
  assert.equal(modifier.sampleQuantile(u,[.5],{truncate:[0,Infinity]})[0],1);
  const zeta=modifierAPI(m,'zeta',{zero:false,integer:true},{truncate:{status:'implemented'}});
  for(const [N,s,k] of [[4,0,1],[8,-1,3]]) {
    const p=m.zetaWindow('p',[k],N,s,true,false)[0]+Number.EPSILON;
    assert.equal(zeta.evaluate('q',[p],[s],{truncate:[1,N]})[0],k);
    assert.equal(zeta.sampleQuantile([p],[s],{truncate:[1,N]})[0],k+1);
  }
});

test('Feller Pareto free power concentrates with both beta shapes held',()=>{
 const r=m.fitfpareto(new Float64Array(8).fill(4),{min:2,shape1:2,shape3:2},{});
 assert.equal(r.kind,'nomle');assert.equal(r.reason,'unbounded');
 assert.deepEqual(r.estimates,{});
});

test('hyperbolic holds preserve certification and change the admissible limits',()=>{
 const x=new Float64Array([-3,-1,0,.25,1,2,6]);
 const local=m.fithyperbolic(x,{delta:1},{});
 assert.equal(local.status,'Ok');assert.equal(local.certified,false);assert.equal(local.unique,null);
 assert.equal(local.estimates.delta,1);
 assert.ok(Math.abs(local.estimates.mu+.1798762793737)<1e-10);
 const direct=m.fithyperbolic(x,{delta:1,mu:0},{});
 assert.equal(direct.certified,true);assert.equal(direct.unique,true);
 const y=new Float64Array([0,0,0,1,3]);
 const endpoint=m.fithyperbolic(y,{},{});
 assert.equal(endpoint.model,'unavailable:translated-exponential');assert.equal(endpoint.certified,true);
 const side=m.fithyperbolic(y,{mu:-.1},{});
 assert.equal(side.model,'unavailable:translated-gig-one');assert.equal(side.certified,false);
 assert.equal(side.estimates.mu,-.1);
});

test('gig resolves reciprocal quantiles on a broad log scale',()=>{
 const z=9.260541887984375e-61, prob=Float64Array.of(1.6427283930225955e-7);
 const ref=5.912480851658113e-62;
 assert.ok(Math.abs(m.qgig(prob,[-z,z,z],true,false)[0]/ref-1)<1e-11);
 assert.ok(Math.abs(m.qgig(prob,[z,z,z],false,false)[0]*ref-1)<1e-11);
});

test('gig distinguishes reciprocal limits, a finite fit and an iteration cap',()=>{
 const x=new Float64Array([1,3,3,3]);
 const g=m.fitgig(x,{},{});
 const inv=m.fitgig(x.map(v=>1/v),{},{});
 assert.equal(g.model,'gamma');
 assert.equal(inv.model,'invgamma');
 assert.equal(g.certified,true);
 assert.equal(inv.certified,true);
 assert.ok(Math.abs(g.estimates.shape-inv.estimates.alpha)<1e-10);
 assert.ok(Math.abs(g.estimates.scale*inv.estimates.beta-1)<1e-10);
 const y=new Float64Array([.25,.5,1,2,4]);
 const fit=m.fitgig(y,{},{});
 assert.equal(fit.status,'Ok');
 assert.equal(fit.unique,true);
 assert.ok(Math.abs(fit.estimates.lambda)<1e-10);
 assert.ok(Math.abs(fit.estimates.chi-fit.estimates.psi)<1e-10);
 assert.match(m.fitgig(y,{},{iterlim:1}).error,/converge/);
 assert.equal(m.pgig(new Float64Array([2]),[0,4e100,1e100],true,false)[0],.5);
});

test('gh avoids overflow in the log-variance mode',()=>{
 const a=1.189927540977816e82, pars=[-a,a,-1.1899275409778158e82,a,-a];
 const x=Float64Array.of(-7.070762680948423e89), ref=-2.90405341369196146e127;
 assert.ok(Math.abs(m.dgh(x,pars,true,true)[0]/ref-1)<1e-11);
 assert.ok(Math.abs(m.pgh(x,pars,false,true)[0]/ref-1)<1e-11);
});

test('gh resolves quantiles far inside the initial scale',()=>{
 const z=3.5889952566836855e-73;
 const p=Float64Array.of(.546096186597905,.49148656793811457);
 const [lo,hi]=m.qgh(p,[z,2*z,z,z,-z],false,false);
 assert.ok(Math.abs(lo/(-2.26875961590729614e-60)-1)<1e-10);
 assert.ok(Math.abs(hi/9.00727407954652413e-71-1)<1e-10);
});

test('gh separates the unrestricted spike from conditional and fixed fits',()=>{
 const data=Float64Array.of(-1,0,0,0,1);
 for (const held of [{},{alpha:2,beta:0},{lambda:.5},{lambda:-.7,mu:0}]) {
  const r=m.fitgh(data,held,{});
  assert.match(r.error,/unbounded/);
  assert.equal(r.kind,"nomle");
  assert.equal(r.reason,"unbounded");
 }
 const edge=m.fitgh(Float64Array.of(0,1,2,3),{lambda:-1/6,alpha:2,beta:0,mu:0},{});
 assert.equal(edge.reason,'unbounded');
 assert.equal(m.fitgh(data,{lambda:.75},{}).reason,'unbounded');
 assert.equal(m.fitgh(Float64Array.of(0,0,1,2,3),{lambda:-.6},{}).reason,'unbounded');
 const same=Float64Array.of(1,1,1);
 assert.equal(m.fitgh(same,{lambda:2,delta:1,mu:0},{}).reason,'unbounded');
 const vg=m.fitgh(same,{lambda:2,alpha:2,mu:1},{});
 assert.equal(vg.certified,true);
 assert.equal(vg.model,'vg');
 assert.deepEqual(vg.estimates,{lambda:2,alpha:2,beta:0,mu:1});
 assert.ok(Math.abs(vg.limit_loglik+3*Math.log(2))<1e-12);
 for(const s of [-1,1]) {
  const limit=m.fitgh(Float64Array.of(0,s,2*s),{lambda:-2,alpha:2,delta:1,mu:0},{});
  assert.equal(limit.certified,true);
  assert.equal(limit.model,'unavailable:gh-skew-t');
  assert.deepEqual(limit.estimates,{lambda:-2,beta:2*s,delta:1,mu:0});
  assert.ok(Math.abs(limit.limit_loglik+4.086280720285978)<1e-12);
  const lost=m.fitgh(Float64Array.of(90*s,90*s,90*s),{lambda:-1.01,alpha:2,delta:1,mu:0},{});
  assert.match(lost.error,/interior/);
  assert.equal(lost.reason,'evaluation');
  const near=m.fitgh(Float64Array.of(1.9999998*s),{lambda:-1.5,alpha:2,delta:1,mu:0},{});
  assert.equal(near.certified,true);
  assert.equal(near.estimates.beta,s*(2-11*Number.EPSILON));
 }
 const location=m.fitgh(Float64Array.of(-2,-1,0,1,2),{lambda:2,alpha:2,beta:0,delta:1},{});
 assert.equal(location.certified,true);
 const tilt=m.fitgh(data,{lambda:2,alpha:2,delta:1,mu:0},{});
 assert.equal(tilt.status,'Ok');
 assert.equal(tilt.certified,true);
 assert.ok(Math.abs(tilt.estimates.beta)<1e-12);
 const reduced=m.fitgh(Float64Array.of(-1,1),{lambda:1,mu:0},{});
 assert.equal(reduced.model,'norm');
 const sample=Float64Array.of(-3,-1,0,.25,1,2,6);
 const parameters=Object.entries({alpha:2,beta:.5,delta:1,mu:0});
 for(let mask=0;mask<16;mask++) {
  const held=Object.fromEntries(parameters.filter((_,i)=>mask>>i&1));
  const direct=m.fithyperbolic(sample,held,{});
  const gh=m.fitgh(sample,{lambda:1,...held},{});
  assert.equal(gh.kind,direct.kind);
  assert.equal(gh.certified,direct.certified);
  if(direct.status==='Ok') {
   assert.deepEqual(gh.estimates,{lambda:1,...direct.estimates});
   assert.ok(Math.abs(gh.logLik-direct.logLik)<1e-11);
   assert.equal(gh.unique,direct.unique);
  } else {
   assert.equal(gh.kind,'limit');
   assert.equal(gh.model,direct.model);
   assert.deepEqual(gh.estimates,direct.estimates);
   assert.equal(gh.limit_loglik,direct.limit_loglik);
  }
 }
 const x=Float64Array.of(-100,-1,0,2,100);
 for (const [order,name] of [[-.5,'nig'],[1,'hyperbolic']]) {
  for (const op of ['d','p']) {
   assert.deepEqual(m[op+'gh'](x,[order,2,.5,1,0],true,true),
                    m[op+name](x,[2,.5,1,0],true,true));
  }
 }
});

test('vg reports singular fits and preserves conditional tilt and Laplace decisions',()=>{
 const data=Float64Array.of(-3,-1,1,3);
 for (const held of [{},{alpha:2,beta:0},{lambda:.5},{lambda:.25,mu:1},
                     {lambda:.75},{lambda:.75,mu:-3},{lambda:.75,mu:3}]) {
  const r=m.fitvg(data,held,{});
  assert.equal(r.kind,'nomle');
  assert.equal(r.reason,'unbounded');
 }
 assert.equal(m.fitvg(Float64Array.of(2,2),{mu:-1},{}).reason,'unbounded');
 for(const sign of [-1,1]) {
  const side=m.fitvg(data,{lambda:.75,mu:4*sign},{});
  assert.equal(side.certified,true);
  assert.equal(side.model,sign>0?'unavailable:reflected-gamma':'unavailable:translated-gamma');
  assert.deepEqual(side.estimates,{mu:4*sign,shape:.75,rate:.1875});
  const exp=m.fitvg(data,{lambda:1,mu:3*sign},{});
  assert.equal(exp.model,sign>0?'unavailable:reflected-exponential':'unavailable:translated-exponential');
  assert.equal(exp.estimates.rate,1/3);
 }
 for(const held of [{lambda:.75,alpha:2},{lambda:.75,alpha:2,beta:0},{lambda:.75,beta:0}]) {
  const pair=m.fitvg(Float64Array.of(3,-1,-1,3),held,{});
  assert.equal(pair.certified,true);
  assert.equal(pair.unique,false);
  assert.equal(pair.maximizers.length,2);
  assert.equal(pair.maximizer_set.pieces[0].kind,'points');
 }
 const tilt=m.fitvg(data,{lambda:2,alpha:2,mu:0},{});
 assert.equal(tilt.certified,true);
 assert.equal(tilt.estimates.beta,0);
 const laplace=m.fitvg(data,{lambda:1,beta:0},{});
 assert.equal(laplace.estimates.alpha,.5);
 assert.equal(laplace.estimates.mu,0);
 assert.equal(laplace.unique,false);
 assert.equal(m.dvg(Float64Array.of(0),[.5,2,0,0],true,true)[0],Infinity);
 assert.ok(Math.abs(m.pvg(Float64Array.of(0),[1,2,.5,0],true,false)[0]-.375)<1e-14);
});

test('sas distinguishes concentration, shape fits and the normal subfamily',()=>{
 const x=Float64Array.of(-3,-1,0,.25,1,2,6);
 for (const held of [{},{epsilon:1},{mu:.25},{mu:-1,epsilon:0}]) {
  const r=m.fitsas(x,held,{});
  assert.equal(r.kind,'nomle');
  assert.equal(r.reason,'unbounded');
 }
 const one=m.fitsas(Float64Array.of(2,2),{mu:-1,delta:1},{});
 assert.equal(one.model,'unavailable:translated-exp-asinh-normal');
 assert.equal(one.certified,true);
 assert.ok(Math.abs(one.estimates.log_median-Math.log(3))<1e-13);
 const limit=m.fitsas(Float64Array.of(-1,1),{mu:0},{});
 assert.equal(limit.model,'unavailable:asinh-normal');
 assert.equal(limit.certified,true);
 assert.ok(Math.abs(limit.estimates.scale-1.0121811951102258)<1e-12);
 const side=m.fitsas(Float64Array.of(-1,-1.1,-1.2),{mu:0,delta:1},{});
 assert.equal(side.model,'unavailable:reflected-exp-asinh-normal');
 assert.ok(Math.abs(side.estimates.log_median-.09116220971091267)<1e-12);
 const shapes=m.fitsas(x,{mu:0,sigma:1},{});
 assert.equal(shapes.certified,true);
 assert.equal(shapes.unique,true);
 assert.equal(m.fitsas(x,{epsilon:0,delta:1.2},{}).certified,true);
 const normal=m.fitsas(x,{epsilon:0,delta:1},{});
 const reference=m.fitnorm(x,{},{});
 assert.equal(normal.certified,true);
 assert.equal(normal.estimates.mu,reference.estimates.mean);
 assert.equal(normal.estimates.sigma,reference.estimates.sd);
 assert.deepEqual(m.dsas(x,[1,2,0,1],true,true),m.dnorm(x,[1,2],true,true));
 const lp=Float64Array.of(-.01,-2,-800,-10000);
 const p=[-1,2,.6,.7];
 for(const lower of [true,false]) {
  const back=m.psas(m.qsas(lp,p,lower,true),p,lower,true);
  for(let i=0;i<lp.length;++i) assert.ok(Math.abs(back[i]/lp[i]-1)<1e-11);
 }
});

test('sinexp reports a finite unattained bound or the whole progression',()=>{
 for (const x of [Float64Array.of(.25,.3,1.7),Float64Array.of(0,Number.MIN_VALUE),
                  Float64Array.of(900,901)]) {
  const e=m.fitsinexp(x,{},{});
  assert.equal(e.kind,'nomle');
  assert.equal(e.reason,'unattained');
  assert.equal(e.model,'');
  assert.ok(Math.abs(e.loglik_upper-(x.length*Math.LN2-x.reduce((a,b)=>a+b,0)))<1e-12);
 }
 for (const x of [0,Math.LN2,1,900]) {
  const fit=m.fitsinexp(Float64Array.of(x,x),{},{});
  assert.equal(fit.certified,true);
  assert.equal(fit.unique,false);
  const [piece]=fit.maximizer_set.pieces;
  assert.equal(piece.kind,'progression');
  assert.equal(piece.first,fit.estimates.freq);
  assert.equal(fit.maximizers.length,2);
  for (const k of [0,1,2]) {
   const ld=m.dsinexp(Float64Array.of(x),[piece.first+k*piece.spacing],true,true)[0];
   assert.ok(Math.abs(ld-(Math.LN2-x))<1e-12);
  }
 }
 assert.ok(Math.abs(m.dsinexp(Float64Array.of(.37),[1e308],true,true)[0]-.3140441470369262)<1e-12);
});

test('ferguson distinguishes numerical fits, narrow peaks and the uniform endpoint',()=>{
 const smooth=m.fitferguson(Float64Array.of(0),{},{});
 assert.ok(Math.abs(smooth.estimates.theta-.1340553660901163)<1e-11);
 assert.equal(smooth.certified,false);
 assert.equal(smooth.unique,null);
 const peak=m.fitferguson(Float64Array.of(-.2,.999,.999),{},{});
 assert.equal(peak.estimates.theta,.999);
 assert.equal(peak.certified,true);
 assert.ok(Number.isFinite(peak.logLik));
 assert.equal(m.fitferguson(Float64Array.of(-1,1),{},{}).estimates.theta,1);
 assert.equal(m.fitferguson(Float64Array.of(0),{},{iterlim:1}).kind,'budget');
 const [median,center]=m.qferguson(Float64Array.of(.5,(1+.999**2)/2),[.999],true,false);
 assert.equal(center,.999);
 assert.ok(Math.abs(median-.001/.999)<1e-15);
});

test('ssqnorm distinguishes a likelihood pole from a conditional fit',()=>{
 const x=Float64Array.of(-3,-1,0,5,9);
 for(const held of [{},{sigma:2},{mu:0},{mu:0,sigma:2}]) {
  const stop=m.fitssqnorm(x,held,{});
  assert.equal(stop.kind,'nomle');
  assert.equal(stop.reason,'unbounded');
 }
 const fit=m.fitssqnorm(x,{mu:2},{});
 assert.equal(fit.estimates.mu,2);
 assert.equal(fit.estimates.sigma,4);
 assert.equal(fit.unique,true);
 assert.equal(fit.certified,true);
 assert.deepEqual(fit.fixed,['mu']);
 const p=[2,4];
 assert.equal(m.dssqnorm(Float64Array.of(2),p,true,false)[0],Infinity);
 assert.equal(m.pssqnorm(Float64Array.of(2),p,false,false)[0],.5);
 for(const lower of [false,true]) {
  const lp=Float64Array.of(-.2,-5,-1000,-10000);
  const q=m.qssqnorm(lp,p,lower,true);
  const back=m.pssqnorm(q,p,lower,true);
  for(let i=0;i<lp.length;++i) assert.ok(Math.abs(back[i]/lp[i]-1)<1e-12);
 }
});
