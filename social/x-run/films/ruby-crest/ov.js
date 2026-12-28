const {chromium}=require('/opt/npm-tools/node_modules/playwright');const fs=require('fs');const R='/home/claude/gren-clip/fonts/node_modules/@fontsource/';
const f=p=>'data:font/woff2;base64,'+fs.readFileSync(R+p).toString('base64');
const C=[['hook','36.7 miles along the top of Nevada','The record is 6 hours, 12 minutes.',104],
['start','5:33 am','Harrison Pass. Cole Campbell starts running.',0,1],
['sun','First light','Six miles in, 53 minutes on the clock.',0,1],
['smith','South Smith Creek, 1:43','Two flasks filled, gone in about a minute.',92,1],
['overland','Overland Lake, 2:50','Fill up here. About 11 dry miles are coming.',98,1],
['wines','Wines Peak, 4:50','The high point, 27 miles in.',104,1],
['liberty','Liberty Pass, 5:47','All downhill from here.',104,1],
['end','Roads End, 6:12:22','The fastest known time.',104,1],
['last','Fly it yourself','brooksgroves.com/ruby-flyover',116]];
(async()=>{const b=await chromium.launch();const p=await b.newPage({viewport:{width:1080,height:1350},deviceScaleFactor:4/3});
for(const [id,h,s,z] of C){await p.setContent(`<style>@font-face{font-family:CG;font-weight:600;src:url(${f('cormorant-garamond/files/cormorant-garamond-latin-600-normal.woff2')})}@font-face{font-family:J;font-weight:500;src:url(${f('jost/files/jost-latin-500-normal.woff2')})}
*{margin:0;box-sizing:border-box}body{width:1080px;height:1350px;position:relative;color:#fdf6ea}.t{position:absolute;left:72px;right:72px;top:84px}h1{font:600 ${z||110}px/.98 CG;font-variant-numeric:lining-nums;letter-spacing:-.01em;margin-bottom:20px;text-wrap:balance;text-shadow:0 2px 26px #07101acc,0 1px 4px #07101a88}p{font:500 44px/1.3 J;text-shadow:0 1px 14px #07101ae6,0 0 4px #07101a99;max-width:900px;text-wrap:balance}.c{position:absolute;left:72px;right:72px;bottom:50px;font:500 21px/1.42 J;color:#fdf6eadd;text-shadow:0 1px 6px #000,0 0 3px #000}</style>
<div class=t><h1>${h}</h1><p>${s}</p></div>${id==='last'?'<div class=c>Ground: USGS lidar. Photos: USDA NAIP. Trail © OpenStreetMap contributors. Tree and stone scans: Poly Haven, EZ-Tree. Splits: Cole Campbell, fastestknowntime.com. Clouds and light drawn by the page.</div>':''}`);
await p.evaluate(()=>document.fonts.ready);await p.screenshot({path:`ov/${id}.png`,omitBackground:true});}
await p.setContent('<style>*{margin:0}body{width:1080px;height:1350px;background:linear-gradient(#07101a8c 0,#07101a4d 260px,#07101a00 520px,#07101a00 1130px,#07101a59 1350px)}</style>');await p.screenshot({path:'ov/shade.png',omitBackground:true});
await b.close();})();
