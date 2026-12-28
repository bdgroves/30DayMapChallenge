"""python film.py [frame,frame,...]  tall clip, one jpg a frame"""
import asyncio,time,sys,base64,os
from playwright.async_api import async_playwright
# name, day, start s, start mile, end mile, view, flow, (az, el, d) from->to for orbit
SH=[('A',0,6.6,'d2',-23.425,-23.338,'raft',0,None),('B',6.6,11.2,'d2',-23.37,-23.300,'auto',0,None),('C',11.2,15.8,'d2',-21.134,-21.128,'orbit',0,((1.2,.16,15),(2.0,.22,12))),('D',15.8,20.4,'d2',-23.37,-23.300,'auto',1,None),('E',20.4,27,'d5a',-.30,-.02,'fly',0,None)]
N=810; ST=[int(x) for x in sys.argv[1].split(',')] if len(sys.argv)>1 else None
async def main():
    async with async_playwright() as p:
        b=await p.chromium.launch(args=['--use-gl=angle','--use-angle=swiftshader','--enable-unsafe-swiftshader','--ignore-gpu-blocklist']); pg=await b.new_page(viewport=dict(width=1080,height=1350)); pg.on('pageerror',lambda e:print('ERR',e)); await pg.add_init_script("window.__hold=true"); await pg.goto('http://localhost:8130/salmon-river/'); await pg.wait_for_function('window.__r',timeout=90000); cur=None; T=time.time()
        await pg.evaluate("""()=>{const r=__r;window.at=m=>{let lo=0,hi=r.D.end+900;for(let i=0;i<40;i++){const q=(lo+hi)/2;r.mileAt(q)<m?lo=q:hi=q}return lo};
          window.pre=(a,z,v,f,o)=>{const s0=at(a);window.R0=[s0,at(z),o];r.flow(f);r.U.uT.value=20;r.set(s0,v);r.S.play=false;if(o){Object.assign(r.S.ex,{az:o[0][0],el:o[0][1],d:o[0][2]})}for(let i=0;i<45;i++){r.S.s=s0-(45-i)*.05;r.S.k=1;r.step(1/30,i==0)}};
          window.go=(u,sh)=>{const e=u*u*(3-2*u),w=R0,o=w[2];r.S.s=w[0]+(w[1]-w[0])*u;r.S.k=1;if(o){['az','el','d'].forEach((k,i)=>r.S.ex[k]=o[0][i]+(o[1][i]-o[0][i])*e)}r.step(1/30,false);r.S.play=false;window.CU=o?u:-1};
          window.shoot=()=>{if(CU>=0&&r.sw){const p=r.sw.position,h=r.boats[0].head,d=h+Math.PI-.55+.45*CU,D=5.6-1.0*CU;r.cam.position.set(p.x+Math.cos(d)*D,p.y+1.7,p.z+Math.sin(d)*D);r.cam.up.set(0,1,0);r.cam.lookAt(p.x+Math.cos(h)*4,p.y+1.0,p.z+Math.sin(h)*4);r.cam.updateMatrixWorld();r.tiles().forEach(t=>{if(t.st===2)t.m.visible=true})}r.R.render(r.scene,r.cam);return r.R.domElement.toDataURL('image/jpeg',.95)}}""")
        async def tiles():
            for k in range(300):
                await pg.evaluate("__r.want()")
                if await pg.evaluate("__r.busy()==0") and k>0: break
                await pg.wait_for_timeout(50)
        for i in range(N):
            t=i/30; s=next((x for x in SH if x[1]<=t<x[2]),SH[-1]); nm,t0,t1,day,m0,m1,v,f,o=s; u=(t-t0)/(t1-t0)
            if ST:
                w=[j for j in ST if t0<=j/30<t1]; 
                if not w or i>max(w): continue
            if nm!=cur:
                cur=nm; await pg.evaluate("d=>__r.day===d?0:__r.open(d)",day); await pg.evaluate("a=>pre(...a)",[m0,m1,v,f,o]); 
                for _ in range(3): await tiles()
            await pg.evaluate("u=>go(u)",u)
            if ST and i not in ST: continue
            if ST or i%6==0: await tiles()
            if os.path.exists(f'film/f/{i:04d}.jpg') and not ST: continue
            d=await pg.evaluate("shoot()"); open(f"film/{'st' if ST else 'f/'}{i:04d}.jpg",'wb').write(base64.b64decode(d.split(',')[1]))
            if i%30==0: print(i,round(time.time()-T),flush=True)
        await b.close()
asyncio.run(main())
