import asyncio,base64,os
from playwright.async_api import async_playwright
b=lambda p:base64.b64encode(open('node_modules/@fontsource/'+p,'rb').read()).decode()
FF=''.join(f"@font-face{{font-family:{n};font-weight:{w};src:url(data:font/woff2;base64,{b(p)})}}" for n,w,p in [('PF',900,'playfair-display/files/playfair-display-latin-900-normal.woff2'),('DM',400,'dm-mono/files/dm-mono-latin-400-normal.woff2')])
CSS='''.b{position:absolute;left:0;right:0;bottom:0;padding:170px 60px 92px;background:linear-gradient(0deg,#0b1018d4,#0b10189c 50%,#0b101800)}h1{font:900 86px/1.06 PF;color:#fff;letter-spacing:-.012em;text-shadow:0 2px 22px #0008;font-variant-numeric:lining-nums;text-wrap:balance}p{font:400 35px/1.38 DM;color:#fff;margin-top:18px;text-shadow:0 1px 10px #000b;text-wrap:balance}
.y{position:absolute;right:52px;top:52px;padding:18px 32px 22px;background:#0b1018c0;border-radius:10px;text-align:right;color:#fff}.y b{font:900 104px/1 PF;font-variant-numeric:lining-nums tabular-nums;display:block}.y span{font:400 34px/1.3 DM}
.c{position:absolute;right:30px;bottom:26px;font:400 22px/1 DM;color:#ffffffb8;text-shadow:0 1px 6px #0009}
.d{position:absolute;left:0;top:0;font:400 32px/1 DM;color:#fff;background:#0b1018c8;border-radius:8px;padding:13px 18px 15px;white-space:nowrap}'''
T=lambda h,p:f'<div class="b"><h1>{h}</h1><p>{p}</p></div>'
N=[('m1',T('Crater Lake, Oregon','The deepest lake in the United States')),
   ('m2',T('So I pulled the plug','1,943 feet, all the way to the bottom')),
   ('m3',T('Wizard Island is just the tip','Most of that volcano hides under water')),
   ('m4',T('Then I put the mountain back','Mount Mazama, about 12,000 feet high')),
   ('m5',T('Then it blew','The biggest blast in the Cascades<br>in a million years')),
   ('m6',T('And the top fell in','The magma under it was gone')),
   ('m7',T('Rain and snow filled the hole','It took a few hundred years')),
   ('m8',T('Pull the plug yourself','brooksgroves.com/crater-lake')),
   ('cr','<div class="c">© Brooks Groves</div>'),('wiz','<div class="d">Wizard Island</div>'),('mer','<div class="d">Merriam Cone, a drowned volcano</div>'),
   ('ago','<div class="y"><b>7,700</b><span>years ago, give or take</span></div>')]
def num(v): return f'<div class="y"><b>{v:,}</b><span>feet deep</span></div>'
async def m():
    async with async_playwright() as p:
        br=await p.chromium.launch(executable_path='/usr/bin/google-chrome',args=['--no-sandbox']); g=await br.new_page(viewport={'width':1080,'height':1350}); os.makedirs('c',exist_ok=True)
        async def one(n,h,small=None):
            await g.set_content(f'<style>{FF}*{{box-sizing:border-box;margin:0}}html,body{{width:1080px;height:1350px;background:transparent}}{CSS}</style>{h}'); await g.evaluate('document.fonts.ready'); await g.wait_for_timeout(60)
            if small: await (await g.query_selector(small)).screenshot(path=f'c/{n}.png',omit_background=True)
            else: await g.screenshot(path=f'c/{n}.png',omit_background=True)
        for n,h in N: await one(n,h,'.d' if n in('wiz','mer') else None)
        import json; V=json.load(open('ft.json'))
        for v in sorted(set(V)): await one(f'n{v}',num(v))
        await br.close()
from path import at
import json
D=[at(i/30)['L'] for i in range(810)]; ft=[int(round(max(0,1943*(1+L/594.))/1)) for L in D]; ft=[1943 if L>-.5 else 0 if L<=-593 else v for L,v in zip(D,ft)]; json.dump(ft,open('ft.json','w')); print(len(set(ft)),'numbers')
asyncio.run(m())
