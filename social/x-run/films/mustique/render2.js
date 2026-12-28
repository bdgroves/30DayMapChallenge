const L=require('./lib.js'),fs=require('fs');
const FPS=30,T0=248,T1=322,HOLD=306.5,HN=99; // HN = frames of the drag
const KN=[[248,1.7],[258,1.7],[271,1.8],[282,2],[287,3],[295,3],[300,1.8],[304.5,1.1],[309,1.2],[315,1.6],[322,1.6]];
const sp=t=>{let i=0;while(i<KN.length-2&&KN[i+1][0]<=t)i++;const a=KN[i],b=KN[i+1];let u=Math.max(0,Math.min(1,(t-a[0])/(b[0]-a[0])));u=u*u*(3-2*u);return a[1]+(b[1]-a[1])*u;};
const ss=u=>{u=Math.max(0,Math.min(1,u));return u*u*(3-2*u);};
// finger path, px at 1080 wide
const FX=n=>{const u=n/HN;return u<.12?720:u<.55?720-275*ss((u-.12)/.43):u<.62?445:445+290*ss((u-.62)/.34);};
const FY=n=>820-30*Math.sin(Math.PI*n/HN);
(async()=>{const [A,Z]=process.argv.slice(2).map(Number);const {p,b,s}=await L.open(1080,1350);const log=fs.openSync(`log2-${A}.jsonl`,'w');await p.evaluate(()=>{const r=__fly.R;window.__r=r.render.bind(r);r.render=()=>{};});
 await p.evaluate(t=>{__fly.set(t);},T0);for(let i=0;i<34;i++)await p.evaluate(()=>{__step(59);});
 await p.evaluate(()=>{__fly.S.play=true;});
 let n=0,held=0,ease=1;const start=Date.now();
 for(;;){let t=await p.evaluate(()=>__fly.S.t);if(t>=T1||n>=Z)break;if(n===A)await p.evaluate(()=>{__fly.R.render=window.__r;});
  let fing=null,step;
  if(t>=HOLD&&held<=HN){fing=[FX(held),FY(held)];const pr=held?[FX(held-1),FY(held-1)]:fing;step={play:false,dy:(fing[0]-pr[0])*.0032,dp:(fing[1]-pr[1])*.0026,sp:1};held++;ease=0;}
  else{ease=Math.min(1,ease+1/18);step={play:true,dy:0,dp:0,sp:sp(t)*(held?ss(ease):1)};}
  const r=await p.evaluate(o=>{const S=__fly.S;S.play=o.play;S.sp=o.sp;S.yaw+=o.dy;S.pit+=o.dp;__step(1000/30);return {d:o.w?__shot(.95):'',t:S.t,y:__fly.cam.position.y,yaw:S.yaw};},Object.assign(step,{w:n>=A}));
  if(n>=A)fs.writeFileSync(`frames2/${String(n).padStart(5,'0')}.jpg`,Buffer.from(r.d,'base64'));
  if(n>=A)fs.writeSync(log,JSON.stringify({n,t:+r.t.toFixed(3),y:+r.y.toFixed(4),yaw:+r.yaw.toFixed(4),f:fing})+'\n');n++;
  if(n%50===0&&n>A)console.log(n,r.t.toFixed(1),((Date.now()-start)/(n-A)).toFixed(0)+'ms');}
 fs.writeFileSync(`done2-${A}.txt`,String(n));console.log('DONE',n);await b.close();s.close();})().catch(e=>{console.log('FAIL',e);process.exit(1);});
