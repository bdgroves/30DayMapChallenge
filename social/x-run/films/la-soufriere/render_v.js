const L=require('./lib.js'),fs=require('fs');const C=eval('('+fs.readFileSync('p6.txt','utf8')+')');
const ss=u=>{u=Math.max(0,Math.min(1,u));return u*u*(3-2*u);},N=1470;
const PK=[[31.2,0],[33.2,1],[34.8,1],[36.2,2],[36.8,2],[38,3],[38.6,3],[39.8,4],[40.4,4],[41.6,5],[60,5]];
const per=t=>{if(t<=PK[0][0])return 0;let i=0;while(PK[i+1][0]<=t)i++;const a=PK[i],b=PK[i+1];return a[1]+(b[1]-a[1])*(b[0]>a[0]?(t-a[0])/(b[0]-a[0]):0);};
(async()=>{const [A,Z]=process.argv.slice(2).map(Number);const {p,b,s}=await L.open(1080,1350,{K:C.K,sun:C.sun,cf:C.cf});fs.mkdirSync('fr',{recursive:true});const log=fs.openSync(`logv-${A}.jsonl`,'w');
console.log(await p.evaluate(q=>{const m={};q.forEach(k=>m[k]=1);let o=[];__fly.VU.sc.children.forEach(c=>{const g=c.geometry,P=g.attributes.position.array,I=g.index.array;let n=0;for(let i=0;i<I.length;i+=3){const v=I[i]*3;if(m[Math.floor(P[v]*10)+','+Math.floor(P[v+2]*10)]){I[n]=I[i];I[n+1]=I[i+1];I[n+2]=I[i+2];n+=3;}}g.index.needsUpdate=true;g.setDrawRange(0,n);o.push(I.length/3+' -> '+n/3);});return o.join(' | ');},JSON.parse(fs.readFileSync('seen.json'))));
await p.evaluate(()=>{const r=__fly.R;window.__r=r.render.bind(r);r.render=()=>{};__fly.S.play=false;});const st=Date.now();
for(let n=0;n<Math.min(Z,N);n++){const t=n/30,ring=ss((t-18.2)/1.1)*(1-ss((t-28.8)/1.8));const on=n>=A;if(n===A)await p.evaluate(()=>{__fly.R.render=window.__r;});
 const r=await p.evaluate(([t,per,ring,on])=>{const v=__fly.VU,i=Math.min(5,Math.floor(per)),j=Math.min(5,i+1);v.tA.value=v.tex[i];v.tB.value=v.tex[j];v.uMixC.value=per-i;v.uRing.value.set(6.75,-(1474680-1430000)/1000,.415,ring);__fly.set(t);__fly.S.play=false;__step(1000/30);return {d:on?__shot(.95):'',y:__fly.cam.position.y,x:__fly.cam.position.x,z:__fly.cam.position.z};},[t,per(t),ring,on]);
 if(on){fs.writeFileSync(`fr/${String(n).padStart(5,'0')}.jpg`,Buffer.from(r.d,'base64'));fs.writeSync(log,JSON.stringify({n,t,y:r.y,x:r.x,z:r.z})+'\n');if((n-A)%50===49)console.log(n,((Date.now()-st)/(n-A+1)).toFixed(0)+'ms');}}
console.log('DONE',A);await b.close();s.close();})().catch(e=>{console.log('FAIL',e);process.exit(1);});
