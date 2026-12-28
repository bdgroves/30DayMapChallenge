const {chromium}=require('/opt/npm-tools/node_modules/playwright');const fs=require('fs');
(async()=>{const b=await chromium.launch();const p=await b.newPage({viewport:{width:500,height:900}});p.on('pageerror',e=>console.log('ERR',e.message));await p.goto('file:///home/claude/dakar-clip/guide.html');await p.waitForFunction(()=>{try{return isReady}catch(e){return false}},null,{timeout:60000});
console.log(await p.evaluate(()=>[days.length,days.map(d=>d.key).join(),render.length,String(render).slice(0,1500)]));
for(const [k,s] of [[0,1],[5,.55],[7,1],[10,1],[15,1],[3,1]]){const u=await p.evaluate(([k,s])=>{const c=document.createElement('canvas');setCanvas(c,true);render(c,k,true,s);return c.toDataURL('image/jpeg',.92).slice(23)},[k,s]);fs.writeFileSync(`s${k}.jpg`,Buffer.from(u,'base64'))}
await b.close()})()
