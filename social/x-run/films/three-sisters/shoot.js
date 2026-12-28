// node shoot.js first last [W H DSF]
const {chromium}=require('/opt/npm-tools/node_modules/playwright');const fs=require('fs');const FPS=30;
// [seconds, from t, to t, ground: 0 trees, 1 bare, 2 both (two pictures a frame, wiped together later)]
const SHOTS=[[7.5,54,64,2],[4.6,208,215,1],[5,87.5,95,0],[4.4,126,136,0],[4.6,161,171,0],[8.4,268,289,0]];
let a=0;const S=SHOTS.map(s=>{const o={n0:a,n:Math.round(s[0]*FPS),s};a+=o.n;return o});const N=a;
(async()=>{const [f0,f1,W,H,D]=[+process.argv[2]||0,Math.min(+process.argv[3]||N,N),+(process.argv[4]||900),+(process.argv[5]||1125),+(process.argv[6]||1.6)],every=+(process.env.EVERY||1),dir=process.env.DIR||'frames';fs.mkdirSync(dir,{recursive:true});
const b=await chromium.launch({args:['--use-gl=angle','--use-angle=swiftshader','--enable-unsafe-swiftshader','--ignore-gpu-blocklist']});const p=await b.newPage({viewport:{width:W,height:H},deviceScaleFactor:D});p.on('pageerror',e=>console.log('ERR',e.message));await p.route(/^https:/,r=>r.abort());
await p.addInitScript(()=>{window.__now=1000;window.requestAnimationFrame=c=>{window.__cb=c;return 1;};});await p.goto('http://localhost:8873/index.html');await p.waitForFunction(()=>window.__fly&&window.__cb,null,{timeout:120000,polling:200});await p.addStyleTag({content:'body>*:not(#gl){display:none!important}'});
await p.evaluate(()=>{window.__step=(t,bare,draw)=>{const F=window.__fly;if(F.S.mode!=='fly')F.set(t);F.S.play=false;F.S.t=t;F.S.yaw=F.S.pit=0;F.bare(bare);const rr=F.R.render;if(!draw)F.R.render=()=>{};window.__cb(window.__now+=33);F.R.render=rr;};});
let cur=-1,done=0;const T=Date.now();
for(let n=f0;n<f1;n++){if(n%every)continue;const i=S.findIndex(o=>n>=o.n0&&n<o.n0+o.n),o=S[i],t=k=>o.s[1]+(o.s[2]-o.s[1])*(k-o.n0)/o.n;
 if(i!==cur){cur=i;await p.evaluate(([t0,d])=>{window.__fly.set(t0);for(let k=90;k>0;k--)window.__step(t0-d*k,0,false);},[t(n),t(1)-t(0)]);}
 for(const k of o.s[3]===2?[0,1]:[o.s[3]]){const r=await p.evaluate(([t,k,again])=>{if(again)window.__now-=33;window.__step(t,k,true);return {d:window.__fly.R.domElement.toDataURL('image/jpeg',.95).slice(23),y:window.__fly.cam.position.y};},[t(n),k,o.s[3]===2&&k===1]);
  fs.writeFileSync(`${dir}/${String(n).padStart(5,'0')}${o.s[3]===2&&k?'b':''}.jpg`,Buffer.from(r.d,'base64'));if(k===0||o.s[3]===1)fs.appendFileSync(`${dir}/log-${f0}.jsonl`,JSON.stringify({n,i,y:+(r.y-1.6).toFixed(4)})+'\n');}
 if(++done%60===0)console.log(n,((Date.now()-T)/done|0)+'ms');}
console.log('DONE',N,f0,f1,((Date.now()-T)/1000|0)+'s');await b.close();})().catch(e=>{console.log('FAIL',e);process.exit(1)});
