const {chromium}=require('/opt/npm-tools/node_modules/playwright');const fs=require('fs');const R='/home/claude/gren-clip/fonts/node_modules/@fontsource/';
const f=p=>'data:font/woff2;base64,'+fs.readFileSync(R+p).toString('base64');
const C=[['hook','See that little island?','It’s in the background of Death in Paradise. And it has its own kind of lizard.',112],
['des','Deshaies','They film the show here, in Guadeloupe.'],
['many','Nearly every island here has a different one','',96],
['l1','','Basse-Terre'],['l2','','Les Saintes'],['l3','','Marie-Galante'],['l4','','Petite Terre'],['l5','','La Désirade'],
['sea','Now drain the sea','About 20,000 years ago it stood some 410 feet lower.',112],
['join','Three of them were hills','The little island, Petite Terre and La Désirade were all part of Guadeloupe. Les Saintes and Marie-Galante never joined.',96],
['end','Fly it yourself','brooksgroves.com/Anole-watch',116]];
(async()=>{const b=await chromium.launch();const p=await b.newPage({viewport:{width:1080,height:1350},deviceScaleFactor:4/3});
for(const [id,h,s,z] of C){const lab=/^l\d/.test(id);await p.setContent(`<style>@font-face{font-family:CG;font-weight:600;src:url(${f('cormorant-garamond/files/cormorant-garamond-latin-600-normal.woff2')})}@font-face{font-family:J;font-weight:500;src:url(${f('jost/files/jost-latin-500-normal.woff2')})}
*{margin:0;box-sizing:border-box}body{width:1080px;height:1350px;position:relative;color:#fdf6ea}.t{position:absolute;left:72px;right:72px;top:${lab?300:84}px}h1{font:600 ${z||104}px/.98 CG;letter-spacing:-.01em;margin-bottom:20px;text-wrap:balance;text-shadow:0 2px 26px #07101acc,0 1px 4px #07101a88}p{font:500 ${lab?52:44}px/1.3 J;text-shadow:0 1px 14px #07101ae6,0 0 4px #07101a99;max-width:900px;text-wrap:balance}.c{position:absolute;left:72px;right:72px;bottom:50px;font:500 21px/1.42 J;color:#fdf6eadd;text-shadow:0 1px 6px #000,0 0 3px #000}</style>
<div class=t>${h?`<h1>${h}</h1>`:''}${s?`<p>${s}</p>`:''}</div>${id==='end'?'<div class=c>Lizards sculpted by me, and not to scale. Ground and photos: IGN LiDAR HD, RGE ALTI, BD ORTHO, BD TOPO (Open Licence 2.0). Sea floor: Shom 2018. Contains modified Copernicus Sentinel data 2021–2026. © OpenStreetMap contributors.</div>':''}`);
await p.evaluate(()=>document.fonts.ready);await p.screenshot({path:`ov/${id}.png`,omitBackground:true});}
await b.close();})();
