// same sound graph as the page (wind + surf made from noise), rendered offline against the clip's camera heights
const {chromium}=require('/opt/npm-tools/node_modules/playwright');const fs=require('fs');
const H=(fs.readFileSync('frames/log-0.jsonl','utf8')+fs.readFileSync('frames/log-560.jsonl','utf8')).trim().split('\n').map(l=>JSON.parse(l).y);
(async()=>{const b=await chromium.launch();const p=await b.newPage();
const d=await p.evaluate(async H=>{const dur=H.length/30,sr=48000,c=new OfflineAudioContext(2,Math.ceil(dur*sr),sr),n=sr*4,buf=c.createBuffer(2,n,sr);let sd=11;const rnd=()=>(sd=sd*16807%2147483647)/2147483647;
for(let ch=0;ch<2;ch++){const d=buf.getChannelData(ch);let q=0;for(let i=0;i<n;i++){q=.985*q+(rnd()*2-1)*.12;d[i]=q*Math.min(1,i/4000,(n-i)/4000);}}
const src=(r)=>{const s=c.createBufferSource();s.buffer=buf;s.loop=true;s.playbackRate.value=r;return s;},ss=(a,b,x)=>{x=Math.max(0,Math.min(1,(x-a)/(b-a)));return x*x*(3-2*x);};
const s=src(1),f=c.createBiquadFilter(),g=c.createGain(),s2=src(1.7),f2=c.createBiquadFilter(),g2=c.createGain(),m=c.createGain();f.type='lowpass';f.frequency.value=420;g.gain.value=.5;f2.type='bandpass';f2.frequency.value=900;f2.Q.value=.5;g2.gain.value=.4;m.gain.value=0;
s.connect(f);f.connect(g);g.connect(m);s2.connect(f2);f2.connect(g2);g2.connect(m);m.connect(c.destination);s.start();s2.start(0,1.3);
m.gain.setValueAtTime(0,0);m.gain.linearRampToValueAtTime(.5,1);m.gain.setValueAtTime(.5,dur-2);m.gain.linearRampToValueAtTime(0,dur);
H.forEach((y,i)=>{if(i%3)return;const t=i/30;g2.gain.setTargetAtTime((1-ss(.15,.9,y))*(.5+.4*Math.sin(t*.7)),t,.4);f.frequency.setTargetAtTime(260+ss(.1,2,y)*420,t,.5);});
const o=await c.startRendering(),L=o.getChannelData(0),R=o.getChannelData(1),x=new Float32Array(L.length*2);for(let i=0;i<L.length;i++){x[2*i]=L[i];x[2*i+1]=R[i];}
const u=new Uint8Array(x.buffer);let z='';for(let i=0;i<u.length;i+=32768)z+=String.fromCharCode.apply(null,u.subarray(i,i+32768));return btoa(z);},H);
fs.writeFileSync('a.f32',Buffer.from(d,'base64'));await b.close();})();
