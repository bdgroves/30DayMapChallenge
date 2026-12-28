const {chromium}=require('/opt/npm-tools/node_modules/playwright');const http=require('http'),fs=require('fs'),path=require('path');const RT='/home/claude/bdgroves.github.io';
const mt={'.html':'text/html','.js':'text/javascript','.json':'application/json','.png':'image/png','.jpg':'image/jpeg','.css':'text/css'};
http.createServer((q,r)=>{let u=decodeURIComponent(q.url.split('?')[0]);let f=path.join(RT,u);if(f.endsWith('/'))f+='index.html';fs.readFile(f,(e,b)=>{if(e){r.writeHead(404);r.end();return}
 if(u.endsWith('/mono-lake/app.js')){let s=b.toString();const a='/* ---------- wiring ---------- */';if(s.split(a).length!==2)throw 'hook';b=Buffer.from(s.replace(a,'window.__h={get cam(){return cam},get ctl(){return ctl},S:S,setView:setView,apply:apply,setT:setT,get R(){return R},get scene(){return scene},get U(){return U},THREE:THREE,level:level,get ready(){return ready},get slab(){return slab},stop:function(){ct=null}};\n'+a))}
 r.writeHead(200,{'content-type':mt[path.extname(f)]||'application/octet-stream'});r.end(b)})}).listen(8794);
const ST=process.env.STILLS;const L=(a,b,t)=>a+(b-a)*t,E=t=>{t=Math.max(0,Math.min(1,t));return t*t*(3-2*t)};
(async()=>{const b=await chromium.launch({args:['--use-gl=angle','--use-angle=swiftshader','--enable-unsafe-swiftshader','--ignore-gpu-blocklist']});const p=await b.newPage({viewport:{width:1080,height:1350}});p.on('pageerror',e=>console.log('ERR',e.message));
await p.addInitScript(()=>{let q=null;window.requestAnimationFrame=f=>{q=f;return 1};window.__step=dt=>{window.__now=(window.__now||1000)+dt;const f=q;q=null;f&&f(window.__now)};window.__has=()=>!!q});
await p.route(/googleapis|gstatic|cloudflare/,r=>r.abort());await p.goto('http://localhost:8794/mono-lake/');
await p.waitForFunction(()=>window.__h&&window.__h.ready&&window.__has(),null,{timeout:200000,polling:300});
await p.evaluate(()=>{const h=__h;__step(16);h.R.setPixelRatio(1);h.R.setSize(1080,1350,false);window.__shot=(v,yr,goal,c,t,fov,dt)=>{if(h.S.view!==v)h.setView(v,null,0);h.stop();h.S.goal=!!goal;if(!goal)h.setT(yr);h.U.uT.value=(window.__tt=(window.__tt||0)+dt);h.apply();const k=h.cam;k.clearViewOffset();k.aspect=.8;k.fov=fov;k.position.set(...c);k.up.set(0,1,0);k.lookAt(...t);k.updateProjectionMatrix();k.updateMatrixWorld();h.R.render(h.scene,k);return [h.R.domElement.toDataURL('image/jpeg',.95).slice(23),h.level()]}});
const N=600,lv=[];fs.mkdirSync('f',{recursive:true});const T0=Date.now();
for(let i=0;i<N;i++){if(ST&&![0,60,150,239,240,330,419,420,500,599].includes(i))continue;const s=i/30;let a;
 if(s<8){const u=E((s-.9)/6.3),d=E(s/8);a=['lake',1941+40*u,0,[L(17,13,d),L(20,17.5,d),L(33,29,d)],[L(-.7,-.4,d),L(-1.6,-1.2,d),1.2],38]}
 else if(s<14){const d=(s-8)/6,e=E(d);a=['missing',1981,0,[L(20,29,e),L(17.5,19,e),L(44,38,e)],[-1.2,L(3.6,4.2,e),1],38]}
 else{const d=E((s-14)/6);a=['lake',2026,s>16.6,[L(19,14,d),L(21,19,d),L(33,31,d)],[-.5,-1.4,1.2],38]}
 const r=await p.evaluate(a=>__shot(...a,1/30),a);fs.writeFileSync('f/'+String(i).padStart(4,'0')+'.jpg',Buffer.from(r[0],'base64'));lv.push([i,Math.round(a[1]),r[1]]);if(i%60===0)console.log(i,((Date.now()-T0)/1000).toFixed(0)+'s')}
fs.writeFileSync('lv.json',JSON.stringify(lv));await b.close();process.exit(0)})().catch(e=>{console.log('FAIL',e);process.exit(1)});
