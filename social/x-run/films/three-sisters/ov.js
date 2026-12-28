const {chromium}=require('/opt/npm-tools/node_modules/playwright');const fs=require('fs');const R='/home/claude/gren-clip/fonts/node_modules/@fontsource/';
const f=p=>'data:font/woff2;base64,'+fs.readFileSync(R+p).toString('base64');
const C=[['hook','I took the trees off three volcanoes','Oregon’s Three Sisters, measured by laser from a plane.',104],
['rock','See the wrinkles?','Old lava, so stiff it folded like cold honey.'],
['cone','Rivers of lava','One on top of another, with the banks they built as they flowed.'],
['south','South Sister','10,358 feet, and the last one to erupt.'],
['middle','Middle Sister','The smallest, by only about 40 feet.'],
['glacier','Collier Glacier','Until about 1930 it reached all the way to that cinder cone.'],
['last','Faith, Hope and Charity','That’s what early settlers called them.',96],
['end','Fly it yourself','brooksgroves.com/three-sisters',116]];
(async()=>{const b=await chromium.launch();const p=await b.newPage({viewport:{width:1080,height:1350},deviceScaleFactor:4/3});
for(const [id,h,s,z] of C){const lab=/^l\d/.test(id);await p.setContent(`<style>@font-face{font-family:CG;font-weight:600;src:url(${f('cormorant-garamond/files/cormorant-garamond-latin-600-normal.woff2')})}@font-face{font-family:J;font-weight:500;src:url(${f('jost/files/jost-latin-500-normal.woff2')})}
*{margin:0;box-sizing:border-box}body{width:1080px;height:1350px;position:relative;color:#fdf6ea}.t{position:absolute;left:72px;right:72px;top:${lab?300:84}px}h1{font:600 ${z||104}px/.98 CG;letter-spacing:-.01em;margin-bottom:20px;text-wrap:balance;text-shadow:0 2px 26px #07101acc,0 1px 4px #07101a88}p{font:500 ${lab?52:44}px/1.3 J;text-shadow:0 1px 14px #07101ae6,0 0 4px #07101a99;max-width:900px;text-wrap:balance}.c{position:absolute;left:72px;right:72px;bottom:50px;font:500 21px/1.42 J;color:#fdf6eadd;text-shadow:0 1px 6px #000,0 0 3px #000}</style>
<div class=t>${h?`<h1>${h}</h1>`:''}${s?`<p>${s}</p>`:''}</div>${id==='end'?'<div class=c>Ground: USGS lidar and 3D Elevation Program. Photos: USDA NAIP. Sky, clouds and light drawn by the page.</div>':''}`);
await p.evaluate(()=>document.fonts.ready);await p.screenshot({path:`ov/${id}.png`,omitBackground:true});}
await b.close();})();
