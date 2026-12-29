import asyncio,base64,json,sys,time,os,http.server,threading
from playwright.async_api import async_playwright
os.chdir('/home/claude/crater')
class Q(http.server.SimpleHTTPRequestHandler):
    def log_message(s,*a): pass
PORT=int(os.environ.get('PORT','8311')); srv=http.server.ThreadingHTTPServer(('127.0.0.1',PORT),Q); threading.Thread(target=srv.serve_forever,daemon=True).start()
async def run(items,out):
    os.makedirs(out,exist_ok=True)
    async with async_playwright() as p:
        b=await p.chromium.launch(executable_path='/usr/bin/google-chrome',args=['--no-sandbox','--use-gl=angle','--use-angle=swiftshader','--enable-unsafe-swiftshader','--ignore-gpu-blocklist'])
        g=await b.new_page(viewport=dict(width=1080,height=1350)); g.on('pageerror',lambda e:print('ERR',str(e)[:600])); seen=[]; g.on('console',lambda m:(seen.append(1),print('LOG',m.text[:1100])) if m.type in('error','warning') and len(seen)<4 and 'GPU stall' not in m.text and 'INVALID_OP' not in m.text and '404' not in m.text else None)
        await g.add_init_script('window.SS='+os.environ.get('SS','1')); await g.goto(f'http://127.0.0.1:{PORT}/page.html'); await g.wait_for_function('window.ready',timeout=180000); t0=time.time(); P={}
        for k,(n,o) in enumerate(items):
            if out=='f' and os.path.exists(f'{out}/{n}.jpg'): continue
            r=await g.evaluate('o=>shot(o)',o); open(f'{out}/{n}.jpg.tmp','wb').write(base64.b64decode(r[0])); os.replace(f'{out}/{n}.jpg.tmp',f'{out}/{n}.jpg'); P[n]=r[1]
            if k%40==0 or out!='f': print(n,round(time.time()-t0,1),'s',flush=True)
        json.dump(P,open(f'{out}/pts_{items[0][0]}.json','w')); print('done',len(items),round(time.time()-t0,1)); await b.close()
if __name__=='__main__':
    a=sys.argv
    if a[2].endswith('.json'): items=json.load(open(a[2]))
    else:
        from path import at
        fr=[int(x) for x in a[2].split(',')] if ',' in a[2] else list(range(*[int(x) for x in a[2].split(':')])); items=[(f'{f:04d}',at(f/30)) for f in fr]
    asyncio.run(run(items,a[1]))
