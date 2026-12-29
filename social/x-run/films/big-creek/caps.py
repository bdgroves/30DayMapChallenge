import asyncio,base64,os,json,datetime as dt
from playwright.async_api import async_playwright
from path import *
b=lambda p:base64.b64encode(open('node_modules/@fontsource/'+p,'rb').read()).decode()
FF=''.join(f"@font-face{{font-family:{n};font-weight:{w};src:url(data:font/woff2;base64,{b(p)})}}" for n,w,p in [('PF',900,'playfair-display/files/playfair-display-latin-900-normal.woff2'),('DM',400,'dm-mono/files/dm-mono-latin-400-normal.woff2')])
CSS='''.b{position:absolute;left:0;right:0;bottom:0;padding:190px 60px 92px;background:linear-gradient(0deg,#0b1014b4,#0b101480 50%,#0b101400)}h1{font:900 86px/1.06 PF;color:#fff;letter-spacing:-.012em;text-shadow:0 2px 26px #000a;font-variant-numeric:lining-nums;text-wrap:balance}p{font:400 35px/1.38 DM;color:#fff;margin-top:18px;text-shadow:0 1px 10px #000b;text-wrap:balance}
.y{position:absolute;right:52px;top:52px;width:452px;padding:18px 32px 24px;background:#0b1014c8;border-radius:10px;text-align:right;color:#fff}.y b{font:900 100px/1.02 PF;font-variant-numeric:lining-nums tabular-nums;display:block;white-space:nowrap}.y b.w{font-size:80px}.y span{font:400 30px/1.36 DM;display:block;margin-top:4px;white-space:nowrap}
.c{position:absolute;right:30px;bottom:26px;font:400 22px/1 DM;color:#ffffffb8;text-shadow:0 1px 6px #0009}'''
T=lambda h,p:f'<div class="b"><h1>{h}</h1><p>{p}</p></div>'
N=[('m1',T('My hometown creek, in laser dots','Big Creek, near Groveland, California')),
   ('m2',T('The dark shape is a pool','Water soaks up the laser light')),
   ('m3',T('It goes dry for months','142 days with no flow in 2026')),
   ('m4',T('Then the rain comes back','And so does the creek')),
   ('m5',T('Now, one night in 2023','A warm storm, straight off the Pacific')),
   ('m6',T('It just keeps coming','Real USGS readings, every 15 minutes')),
   ('m7',T('Up four feet by 5:30 am','An Olympic pool every 30 seconds')),
   ('m8',T('Stand in it yourself','The water is live<br>brooksgroves.com/big-creek')),
   ('cr','<div class="c">© Brooks Groves</div>'),('dots','<div class="y"><b class="w">1.3 million</b><span>laser hits<br>June 2, 2022</span></div>')]
R=json.load(open('../page/data.json'))['record']
def read(seg,t):   # the nearest real reading, never one in between
    w=water(seg,t); o=R[w['k']]; d=dt.datetime.fromisoformat(w['d']); a=dt.datetime.fromisoformat(o['t0'].replace('Z','+00:00')); i=min(len(o['s'])-1,int(round((d-a).total_seconds()/60/o['step'])))
    e=(a+dt.timedelta(minutes=o['step']*i)).astimezone(PST); s,q=o['s'][i]/100,o['q'][i]
    if seg=='a': return ('No flow' if q<=0 else f'{s:.2f} ft', f'at the gage<br>{e:%b} {e.day}, {e.year}')
    return (f'{s:.2f} ft', f'{e.hour%12 or 12}:{e:%M} {"am" if e.hour<12 else "pm"}<br>March {e.day}, 2023')
async def m():
    async with async_playwright() as p:
        br=await p.chromium.launch(executable_path='/usr/bin/google-chrome',args=['--no-sandbox']); g=await br.new_page(viewport={'width':1080,'height':1350}); os.makedirs('c',exist_ok=True)
        async def one(n,h):
            await g.set_content(f'<style>{FF}*{{box-sizing:border-box;margin:0}}html,body{{width:1080px;height:1350px;background:transparent}}{CSS}</style>{h}'); await g.evaluate('document.fonts.ready'); await g.wait_for_timeout(30); await g.screenshot(path=f'c/{n}.png',omit_background=True)
        for n,h in N: await one(n,h)
        K={}; M={}
        for i in range(N_:=int(L*FPS)):
            t=i/FPS; s='a' if 6.2<=t<13.62 else 'b' if 13.62<=t<22.95 else None
            if s: k=read(s,t); M[i]=K.setdefault(k,f'n{len(K)}')
        for (a,c),n in K.items(): await one(n,f'<div class="y"><b{" class=w" if a=="No flow" else ""}>{a}</b><span>{c}</span></div>')
        json.dump(M,open('num.json','w')); print(len(K),'readouts',list(K)[0],list(K)[-1]); await br.close()
if __name__=='__main__': asyncio.run(m())
