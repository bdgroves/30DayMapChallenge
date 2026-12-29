import asyncio,base64,json,sys,time,os,http.server,threading,functools
from playwright.async_api import async_playwright
os.chdir('/home/claude/clip')
class Q(http.server.SimpleHTTPRequestHandler):
    def log_message(s,*a): pass
PORT=int(os.environ.get('PORT','8301')); srv=http.server.ThreadingHTTPServer(('127.0.0.1',PORT),Q); threading.Thread(target=srv.serve_forever,daemon=True).start()
exec(open('path.py').read())
async def main(frames,out):
    async with async_playwright() as p:
        b=await p.chromium.launch(executable_path='/usr/bin/google-chrome',args=['--no-sandbox','--use-gl=angle','--use-angle=swiftshader','--enable-unsafe-swiftshader','--ignore-gpu-blocklist'])
        g=await b.new_page(viewport=dict(width=1080,height=1350)); g.on('pageerror',lambda e:print('ERR',str(e)[:300])); g.on('console',lambda m:print('LOG',m.text[:400]) if m.type in('error','warning') and 'GPU stall' not in m.text else None)
        await g.add_init_script('window.damS=1;window.SS='+os.environ.get('SS','1')); await g.goto(f'http://127.0.0.1:{PORT}/page.html'); await g.wait_for_function('window.ready',timeout=180000); t0=time.time(); dm={}
        for k,f in enumerate(frames):
            if os.path.exists(f'{out}/{f:04d}.jpg') and out=='f': continue
            r=await g.evaluate('a=>shot(...a)',list(at(f/30))); open(f'{out}/{f:04d}.jpg','wb').write(base64.b64decode(r)); dm[f]=await g.evaluate('dam2d()')
            if k%60==0: print(f,round(time.time()-t0,1),'s',flush=True)
        json.dump(dm,open(f'{out}/dam_{frames[0]}.json','w')); await b.close()
a=sys.argv; os.makedirs(a[1],exist_ok=True)
fr=[int(x) for x in a[2].split(',')] if ',' in a[2] else list(range(*[int(x) for x in a[2].split(':')]))
asyncio.run(main(fr,a[1])); print('ok')
