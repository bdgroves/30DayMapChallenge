import asyncio,base64,json,os
from playwright.async_api import async_playwright
b=lambda p:base64.b64encode(open('node_modules/@fontsource/'+p,'rb').read()).decode()
FF=''.join(f"@font-face{{font-family:{n};font-weight:{w};src:url(data:font/woff2;base64,{b(p)})}}" for n,w,p in [('PF',900,'playfair-display/files/playfair-display-latin-900-normal.woff2'),('DM',400,'dm-mono/files/dm-mono-latin-400-normal.woff2')])
CSS='''.b{position:absolute;left:0;right:0;bottom:0;padding:150px 64px 92px;background:linear-gradient(0deg,#0b1018cc,#0b101888 48%,#0b101800)}h1{font:900 86px/1.06 PF;color:#fff;letter-spacing:-.012em;text-shadow:0 2px 22px #0008;font-variant-numeric:lining-nums;text-wrap:balance}p{font:400 36px/1.38 DM;color:#fff;margin-top:18px;text-shadow:0 1px 10px #000b;text-wrap:balance}
.y{position:absolute;right:52px;top:52px;padding:18px 32px 22px;background:#0b1018c0;border-radius:10px;text-align:right;color:#fff}.y b{font:900 112px/1 PF;font-variant-numeric:lining-nums tabular-nums;display:block}.y span{font:400 34px/1.3 DM}
.c{position:absolute;right:30px;bottom:26px;font:400 22px/1 DM;color:#ffffffb8;text-shadow:0 1px 6px #0009}
.d{position:absolute;left:0;top:0;font:400 34px/1 DM;color:#fff;background:#0b1018c0;border-radius:8px;padding:14px 20px 16px}'''
T=lambda h,p:f'<div class="b"><h1>{h}</h1><p>{p}</p></div>'
N=[('m1',T('The Franklin River, Tasmania','Nobody had ever dammed it')),
   ('m2',T('1979: a plan for a dam','Right below the Franklin, to make electricity')),
   ('m3',T('This is the lake it would make','More than 20 miles of the Franklin, gone')),
   ('m4',T('About 2,500 people went to stop it','Police arrested more than 1,200 of them')),
   ('m5',T('July 1, 1983:<br>four judges to three','Australia’s High Court stops the dam')),
   ('m6',T('The lake that never was','The copper line is where its shore would be<br>brooksgroves.com')),('cr','<div class="c">© Brooks Groves</div>'),('dam','<div class="d">the dam</div>')]
N+=[(f'y{v}',f'<div class="y"><b>{v}</b><span>square mile{"" if v==1 else "s"} under water</span></div>') for v in range(33)]
async def m():
    async with async_playwright() as p:
        br=await p.chromium.launch(executable_path='/usr/bin/google-chrome',args=['--no-sandbox']); g=await br.new_page(viewport={'width':1080,'height':1350}); os.makedirs('c',exist_ok=True)
        for n,h in N:
            await g.set_content(f'<style>{FF}*{{box-sizing:border-box;margin:0}}html,body{{width:1080px;height:1350px;background:transparent}}{CSS}</style>{h}'); await g.evaluate('document.fonts.ready'); await g.wait_for_timeout(90)
            if n=='dam': await (await g.query_selector('.d')).screenshot(path='c/dam.png',omit_background=True)
            else: await g.screenshot(path=f'c/{n}.png',omit_background=True)
        await br.close()
asyncio.run(m())
