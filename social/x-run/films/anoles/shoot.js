// node shoot.js first last [W H DSF]   frames of the 45 s clip
const {chromium}=require('/opt/npm-tools/node_modules/playwright');const fs=require('fs');
const FPS=30,ss=u=>{u=Math.max(0,Math.min(1,u));return u*u*(3-2*u)},mix=(a,b,u)=>a+(b-a)*u;
// [seconds, from t, to t]  or  [seconds, 'map']
const SHOTS=[[6.6,77.5,89.5],[4.8,29,40],[3.7,127.5,134],[3.3,163,168],[3.3,186.5,190.5],[3.4,218.2,221.6],[3.3,236.4,240.4],[11.2,'map'],[6.4,343.2,351.8]];
let a=0;const S=SHOTS.map(s=>{const o={n0:a,n:Math.round(s[0]*FPS),s};a+=o.n;return o});const N=a;exports.N=N;
if(require.main===module)(async()=>{const [f0,f1,W,H,D]=[+process.argv[2]||0,Math.min(+process.argv[3]||N,N),+(process.argv[4]||900),+(process.argv[5]||1125),+(process.argv[6]||1.6)],every=+(process.env.EVERY||1),dir=process.env.DIR||'frames';fs.mkdirSync(dir,{recursive:true});
const b=await chromium.launch({args:['--use-gl=angle','--use-angle=swiftshader','--enable-unsafe-swiftshader','--ignore-gpu-blocklist']});const p=await b.newPage({viewport:{width:W,height:H},deviceScaleFactor:D});p.on('pageerror',e=>console.log('ERR',e.message));await p.route(/^https:/,r=>r.abort());
await p.addInitScript(()=>{window.requestAnimationFrame=()=>1;});await p.goto('http://localhost:8872/index.html');await p.waitForFunction(()=>window.__fly,null,{timeout:120000,polling:200});await p.addStyleTag({content:'body>*:not(#gl){display:none!important}'});
const settle=()=>p.evaluate(async()=>{const F=window.__fly,w=ms=>new Promise(r=>setTimeout(r,ms)),rr=F.R.render;F.R.render=()=>{};let c=0;for(let k=0;k<600;k++){F.step(.05);const n=Object.values(F.areas).some(x=>x&&x.busy);c=n?0:c+1;if(c>40)break;await w(n?60:1);}F.R.render=rr;});
const log=[];let cur=-1;const T=Date.now();let done=0;
for(let n=f0;n<f1;n++){if(n%every)continue;const i=S.findIndex(o=>n>=o.n0&&n<o.n0+o.n),o=S[i],u=(n-o.n0)/o.n,map=o.s[1]==='map',sec=(n-o.n0)/FPS;
 const st=map?{map:1,az:mix(.02,.16,ss(sec/11.2)),el:mix(1.02,.80,ss(sec/11.2)),d:mix(108,102,ss(sec/11.2)),sea:125*ss((sec-1.1)/5.6)}:{t:mix(o.s[1],o.s[2],u)};
 const put=x=>p.evaluate(x=>{const F=window.__fly;if(x.map){if(F.S.mode!=='explore'){F.explore(0);F.settle();F.S.play=false;}const q=F.orb;q.g=null;q.az=x.az;q.el=x.el;q.d=x.d;q.c.set(1.2,0,4);F.S.sea=x.sea;F.U.uSea.value=x.sea;}else{if(F.S.mode!=='fly'){F.fly(x.t);}F.S.play=false;F.S.t=x.t;}},x=st);
 let x=st;if(i!==cur){cur=i;await put(st);if(!map)await p.evaluate(t=>{__fly.set(t);__fly.S.play=false;},st.t);await settle();await put(st);}
 await put(st);const r=await p.evaluate(dt=>{const F=window.__fly;F.step(dt);return {d:F.R.domElement.toDataURL('image/jpeg',.95).slice(23),y:F.cam.position.y,w:F.R.domElement.width};},1/FPS);
 fs.writeFileSync(`${dir}/${String(n).padStart(5,'0')}.jpg`,Buffer.from(r.d,'base64'));fs.appendFileSync(`${dir}/log-${f0}.jsonl`,JSON.stringify({n,i,y:+r.y.toFixed(4)})+'\n');if(++done%60===0)console.log(n,r.w,((Date.now()-T)/done|0)+'ms');}
console.log('DONE',f0,f1,((Date.now()-T)/1000|0)+'s');await b.close();})().catch(e=>{console.log('FAIL',e);process.exit(1)});
