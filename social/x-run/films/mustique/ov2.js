const {chromium}=require('/opt/npm-tools/node_modules/playwright');const fs=require('fs');
const f=(p)=>'data:font/woff2;base64,'+fs.readFileSync('fonts/node_modules/@fontsource/'+p).toString('base64');
const C=[['mustique','Mustique','Where rock stars and a princess came to disappear.',132],['basils','Basil’s Bar','Princess Margaret, Jagger and Bowie all drank here.'],
['bowie','The rock stars','Bowie came to see Mick Jagger. The boat broke down, so he picked out a hillside and built a house.'],
['jolies','Les Jolies Eaux','Princess Margaret’s place. The only home she ever owned.'],['lights','Lights on','About 500 people live here all year.'],
['grab','Grab the view','It’s live 3D. Look anywhere you like.'],['end','Fly it yourself','brooksgroves.com/grenadines',116]];
(async()=>{const b=await chromium.launch();const p=await b.newPage({viewport:{width:1080,height:1350},deviceScaleFactor:4/3});
for(const [id,h,s,z] of C){await p.setContent(`<style>@font-face{font-family:CG;font-weight:600;src:url(${f('cormorant-garamond/files/cormorant-garamond-latin-600-normal.woff2')})}@font-face{font-family:J;font-weight:500;src:url(${f('jost/files/jost-latin-500-normal.woff2')})}
*{margin:0;box-sizing:border-box}body{width:1080px;height:1350px;position:relative;color:#fdf6ea}.t{position:absolute;left:72px;right:72px;top:92px}h1{font:600 ${z||104}px/.95 CG;letter-spacing:-.01em;margin-bottom:20px;text-shadow:0 2px 26px #07101acc,0 1px 4px #07101a88}p{font:500 44px/1.3 J;text-shadow:0 1px 14px #07101ae6,0 0 4px #07101a99;max-width:880px;text-wrap:balance}.c{position:absolute;left:72px;right:72px;bottom:54px;font:500 22px/1.4 J;color:#fdf6eacc;text-shadow:0 1px 6px #000}</style>
<div class=t><h1>${h}</h1><p>${s}</p></div>${id==='end'?'<div class=c>Real satellite pictures and terrain. Light, clouds, trees and boats drawn by the page.<br>Contains modified Copernicus Sentinel data 2022–2026. Copernicus DEM. Buildings © OpenStreetMap contributors.</div>':''}`);
await p.evaluate(()=>document.fonts.ready);await p.screenshot({path:`ov2/${id}.png`,omitBackground:true});}
await b.close();})();
