const {chromium}=require('/opt/npm-tools/node_modules/playwright');const fs=require('fs');
const f=(p)=>'data:font/woff2;base64,'+fs.readFileSync('/home/claude/gren-clip/fonts/node_modules/@fontsource/'+p).toString('base64');
const C=[['title','La Soufrière','The volcano on Saint Vincent, the way it looked before 2021.',132],
['dome','The lava dome','It rose here in 1979 and sat in the crater for four decades.'],
['boom','April 9, 2021','It blew apart. The new crater is about 800 meters wide and 300 deep.'],
['left','They got out in time','About 16,000 people had to leave home. The eruption killed nobody.'],
['y2021','2021','',150],['ash','&nbsp;','Gray with ash, all the way down the ravines.',150],['y2023','2023','',150],['y2024','2024','',150],['y2025','2025','',150],['y2026','2026','',150],['grow','&nbsp;','Then the green starts climbing back up.',150],
['end','Fly the islands','brooksgroves.com/grenadines',116]];
(async()=>{const b=await chromium.launch();const p=await b.newPage({viewport:{width:1080,height:1350},deviceScaleFactor:4/3});
for(const [id,h,s,z] of C){await p.setContent(`<style>@font-face{font-family:CG;font-weight:600;src:url(${f('cormorant-garamond/files/cormorant-garamond-latin-600-normal.woff2')})}@font-face{font-family:J;font-weight:500;src:url(${f('jost/files/jost-latin-500-normal.woff2')})}
*{margin:0;box-sizing:border-box}body{width:1080px;height:1350px;position:relative;color:#fdf6ea}.t{position:absolute;left:72px;right:72px;top:92px}h1{font:600 ${z||104}px/.95 CG;font-variant-numeric:lining-nums;letter-spacing:-.01em;margin-bottom:20px;text-shadow:0 2px 26px #07101acc,0 1px 4px #07101a88}p{font:500 44px/1.3 J;text-shadow:0 1px 14px #07101ae6,0 0 4px #07101a99;max-width:880px;text-wrap:balance}.c{position:absolute;left:72px;right:72px;bottom:50px;font:500 21px/1.4 J;color:#fdf6eae6;text-shadow:0 1px 6px #000,0 0 14px #000a}</style>
<div class=t><h1>${h}</h1><p>${s}</p></div>${id==='end'?'<div class=c>Shape from a 2014 survey, before the new crater. Colors from each year’s satellite pictures, with cloudy spots filled in from the years around them. Close-up plants, light and water are drawn.<br>Terrain: Grandin &amp; Delorme 2021 (CC BY-NC), Pléiades © CNES 2014, distributed by Airbus DS, © CCME 2018, Copernicus, EU and ESA. Contains modified Copernicus Sentinel data 2018–2026.</div>':''}`);
await p.evaluate(()=>document.fonts.ready);await p.screenshot({path:`ov/${id}.png`,omitBackground:true});}
await b.close();})();
