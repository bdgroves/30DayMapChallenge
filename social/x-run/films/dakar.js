// Films the tall Dakar clips from the site's own stage guide (bdgroves.github.io, Dakar-2027-Stage-Guide.html).
// Copy that page to guide.html beside this file, fix the path in goto(), and take out the Plage Blanche label on Stage 11:
// the special was cut from 455 to 339 km in December, and we couldn't confirm it still runs along the beach.
// node film.js KEY [KEY ...]   (STILLS=1 for a few frames only)
const {chromium}=require('/opt/npm-tools/node_modules/playwright');const fs=require('fs');
const D={ // timed km: FIM/FIA Supplementary Regulations, December 5, 2026
all:{headline:'The long way to Marrakech',story:'From a 24 km sprint in Portugal to a night in the desert without mechanics. The finish line is in Marrakech.'},
P:{timed:24,headline:'First on the clock',story:'Just 24 km against the clock around Portimão. A good run here helps set up the start of Stage 1.'},
1:{timed:110,headline:'Race first, ferry tonight',story:'The clock stops after 110 km. Then it’s a long drive to the port of Algeciras and an overnight ferry to Nador.'},
T:{},
2:{timed:368},
3:{timed:387,story:'Fast plateaus give way to rougher tracks after refueling. The cars and trucks get their first pit stop of the rally.'},
4:{timed:486},
5:{timed:374,story:'Around 50 km of dunes at Erg Chegaga, split by a rocky stretch. Crews have to get their tire pressures right twice.'},
6:{timed:356,headline:'Dunes, then the ocean',story:'Another 356 km against the clock, with roughly 50 km of dunes. Then it’s west to Agadir and a day off.'},
7:{timed:497,headline:'The big one',story:'The longest special of the rally comes straight after the rest day. Fast tracks leave little time to catch a wrong turn.'},
8:{timed:350,story:'The marathon starts here. Whatever breaks today, crews have to fix it at the refuge without their service teams.'},
9:{timed:379,story:'One dune crossing after another. By Smara, crews will have raced 729 km in two days with no team service in between.'},
10:{timed:470,story:'More than four kilometers in five are timed. Quick plateaus give way to dry riverbeds and sandy canyons.'},
11:{timed:339,headline:'The long road north',story:'The longest day. Its 339 km include a 55 km transfer. The first crews leave before sunrise, about twelve hours from Marrakech.'},
12:{timed:66,headline:'One last loop',story:'The finish is 66 km near Marrakech, at the foot of the High Atlas. Anyone still separated by seconds has one last chance.'}};
(async()=>{const b=await chromium.launch();const p=await b.newPage({viewport:{width:500,height:900}});await p.route(/^https?:/,r=>r.abort());p.on('pageerror',e=>console.log('ERR',e.message));
await p.goto('file:///home/claude/dakar-clip/guide.html');await p.waitForFunction(()=>{try{return isReady}catch(e){return false}},null,{timeout:90000});
await p.evaluate(D=>{for(const d of days)Object.assign(d,D[d.key]||{});
 const old=stats,num=d=>Math.round((new Date(d.date)-new Date('2027-01-09'))/864e5)+1;
 window.stats=d=>d.key==='all'?[['12','STAGES'],['15','DAYS'],['497','LONGEST KM']]:d.key==='T'?[['0','TIMED KM'],['NADOR','FERRY PORT'],[''+num(d),'OF 15 DAYS']]:[[''+d.timed,'TIMED KM'],[''+Math.round(d.timed*.621371),'TIMED MILES'],[''+num(d),'OF 15 DAYS']];
 for(const d of days)if(d.timed)d.total=d.timed;
 window.tall=(cv,i,sec)=>{const d=days[i];c=cv.getContext('2d',{alpha:false});c.save();c.lineJoin='round';c.lineCap='round';c.imageSmoothingEnabled=true;c.imageSmoothingQuality='high';portrait(d);
  if(d.date){box(40,1174,1000,7,'#61737d');box(40,1174,1000*num(d)/15,7,gold)}
  c.beginPath();c.rect(0,195,1080,874);c.clip();c.translate(0,176);c.scale(.84375,.84375);
  if(d.key==='all'){geo(d,Math.max(.001,ease((sec-.3)/9)),1);c.restore();return}
  const F=2.1,fly=ease((sec-.7)/1.5);
  if(sec<F+.4){const e=d.view,span=2110*Math.pow(e[2]/2110,fly),a=(2110-span)/(2110-e[2]||1),view=[mix(-110,e[0],a),mix(10,e[1],a),span];
   let map=drawBase(view,1280,1080,d.key);box(0,0,1280,1080,'#0710182a');
   for(const r of days.slice(1)){if(r.key===d.key||r.key==='R')continue;const pts=smooth(r.guide.map(map));line(pts,'#1017199c',10,r.key==='T'?[11,8]:[]);line(pts,r.key==='T'?blue:'#fff4d5b8',5,r.key==='T'?[11,8]:[])}
   const pts=smooth(d.guide.map(map));if(d.key==='T'){line(pts,ink,14,[13,10]);line(pts,blue,9,[13,10])}else{line(pts,'#2e1914',19);line(pts,hot,14);line(pts,gold,9)}
   for(const n of new Set([d.start,d.end])){const q=map(places[n]);circ(...q,13,gold,ink,4);circ(...q,21+17*(sec%1),null,'rgba(255,215,90,'+(1-(sec%1))+')',4)}}
  if(sec>=F){c.save();c.globalAlpha=Math.min(1,(sec-F)/.4);geo(d,Math.max(.001,ease((sec-F-.4)/4.6)),1);c.restore()}
  c.restore()};
 window.cv=document.createElement('canvas');setCanvas(cv,true)},D);
for(const k of process.argv.slice(2)){const i=await p.evaluate(k=>days.findIndex(d=>d.key===k),k),len=k==='all'?12:10,N=len*30,dir=`f/${k}`;fs.mkdirSync(dir,{recursive:true});const T=Date.now();
 const list=process.env.STILLS?(process.env.STILLS==='1'?[0,50,140,N-1]:[N-1]):[...Array(N).keys()];let last='';
 for(const n of list){const still=k==='all'?n>9.4*30:n>7.2*30;if(!(still&&last)||process.env.STILLS)last=await p.evaluate(([i,s])=>{tall(cv,i,s);return cv.toDataURL('image/jpeg',.95).slice(23)},[i,n/30]);fs.writeFileSync(`${dir}/${String(n).padStart(4,'0')}.jpg`,Buffer.from(last,'base64'))}
 console.log(k,list.length,((Date.now()-T)/list.length|0)+'ms');
 if(!process.env.STILLS)require('child_process').execFileSync('ffmpeg',['-v','error','-y','-framerate','30','-i',`${dir}/%04d.jpg`,'-vf','scale=out_color_matrix=bt709:out_range=tv,format=yuv420p','-c:v','libx264','-preset','slow','-crf','17','-colorspace','bt709','-color_primaries','bt709','-color_trc','bt709','-movflags','+faststart',`out/dakar-${k==='all'?'route':k==='P'?'prologue':k==='T'?'ferry':'stage-'+k}.mp4`])}
await b.close()})().catch(e=>{console.log('FAIL',e);process.exit(1)});
