# films the live creek page frame by frame. python3 film.py OUT seg a:b[:step] [W H]
import asyncio,sys,http.server,threading,os,time,base64
from playwright.async_api import async_playwright
sys.path.insert(0,'/home/claude/creek/clip'); from path import *
os.chdir('/home/claude/creek/page'); O='/home/claude/creek/clip/'
class Q(http.server.SimpleHTTPRequestHandler):
    def log_message(s,*a): pass
    def translate_path(s,p): return super().translate_path(p.replace('/reel-1/big-creek/','/').replace('/big-creek/','/'))
srv=http.server.ThreadingHTTPServer(('127.0.0.1',0),Q); PORT=srv.server_address[1]; threading.Thread(target=srv.serve_forever,daemon=True).start()
async def main(out,seg,fr,w,h):
    os.makedirs(O+out,exist_ok=True)
    async with async_playwright() as p:
        b=await p.chromium.launch(executable_path='/usr/bin/google-chrome',args=['--no-sandbox','--use-gl=angle','--use-angle=swiftshader','--enable-unsafe-swiftshader','--ignore-gpu-blocklist'])
        g=await b.new_page(viewport=dict(width=w,height=h)); g.on('pageerror',lambda e:print('ERR',str(e)[:900]))
        await g.route('**/*',lambda r: r.continue_() if '127.0.0.1' in r.request.url else r.abort()); await g.add_init_script('window.__keep=1'); await g.goto(f'http://127.0.0.1:{PORT}/index.html'); await g.wait_for_function('window.ready',timeout=240000); await g.wait_for_timeout(600); t0=time.time(); n=0
        for i in fr:
            fn=f'{O}{out}/{seg}{i:04d}.jpg'
            if os.path.exists(fn): continue
            t=i/FPS; o=dict(water(seg,t),**cam(t),T=40+t)
            r=await g.evaluate("""o=>{const c=creek;c.at(o.k,c.idx(o.k,o.d));c.C.p.set(...o.p);c.C.yaw=o.yaw;c.C.pitch=o.pitch;c.C.z=1;c.U.uT.value=o.T;c.draw();let m=null;for(const e of document.querySelectorAll('canvas'))if(!m||e.width*e.height>m.width*m.height)m=e;return m.toDataURL('image/jpeg',.95)}""",o)
            open(fn+'.t','wb').write(base64.b64decode(r.split(',')[1])); os.replace(fn+'.t',fn); n+=1
            if n%30==0: print(seg,i,round((time.time()-t0)/n,2),'s a frame',flush=True)
        print('done',seg,n,round(time.time()-t0),'s'); await b.close()
if __name__=='__main__':
    a=sys.argv; r=[int(x) for x in a[3].split(':')]; asyncio.run(main(a[1],a[2],range(*r),*(map(int,a[4:6]) if len(a)>4 else (1080,1350))))
