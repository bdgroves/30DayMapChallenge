"""caps.py: transparent caption pictures from HTML. caps(out_dir, [(name, html)], fonts)"""
import asyncio,base64,glob
from playwright.async_api import async_playwright
F='/home/claude/work/fonts/'
def b(p): return base64.b64encode(open(glob.glob(F+p)[0],'rb').read()).decode()
FF=''.join(f"@font-face{{font-family:{n};font-weight:{w};src:url(data:font/woff2;base64,{b(p)})}}" for n,w,p in [('CG',600,'*garamond*/package/files/cormorant-garamond-latin-600-normal.woff2'),('JO',400,'*jost*/package/files/jost-latin-400-normal.woff2'),('JO',500,'*jost*/package/files/jost-latin-500-normal.woff2'),('PF',900,'*playfair*/package/files/playfair-display-latin-900-normal.woff2'),('DM',400,'*dm-mono*/package/files/dm-mono-latin-400-normal.woff2')])
def caps(out,items,css):
    async def m():
        async with async_playwright() as p:
            br=await p.chromium.launch(); g=await br.new_page(viewport={'width':1080,'height':1350})
            for n,h in items:
                await g.set_content(f'<style>{FF}*{{box-sizing:border-box;margin:0}}html,body{{width:1080px;height:1350px;background:transparent}}{css}</style>{h}'); await g.evaluate('document.fonts.ready'); await g.wait_for_timeout(120); await g.screenshot(path=f'{out}/{n}.png',omit_background=True)
            await br.close()
    asyncio.run(m())
