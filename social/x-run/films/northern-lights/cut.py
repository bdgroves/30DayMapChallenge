import sys,subprocess,cv2,numpy as np,os; sys.path.insert(0,'/home/claude/work'); from caps import caps
O='/home/claude/work/nl'; css='''.t{position:absolute;left:74px;top:70px;width:932px;color:#fff;text-shadow:0 2px 22px #000a,0 0 4px #0009}h1{font:600 104px/1.0 CG;letter-spacing:-.01em}p{font:500 43px/1.32 JO;margin-top:20px;max-width:880px}.c{position:absolute;left:74px;bottom:44px;width:930px;color:#ffffffe0;font:400 23px/1.38 JO;text-shadow:0 1px 6px #000c}
.s{position:absolute;left:60px;bottom:64px;width:960px;height:214px;background:#040b12b8;border-radius:10px}.s b{position:absolute;left:24px;top:14px;font:500 28px JO;color:#c8ffe4}.s i{position:absolute;right:24px;top:14px;font:400 28px JO;color:#cfe3dd;font-style:normal}.s img{position:absolute;left:20px;top:58px;width:920px;height:138px;border-radius:4px;object-fit:fill}'''
import base64; sp=base64.b64encode(open('/home/claude/bdgroves/northern-lights/c0022.jpg','rb').read()).decode()
T=lambda h,p='':f'<div class="t"><h1>{h}</h1><p>{p}</p></div>'
caps(O,[('c1',T('Turn the sound on','NASA recorded these chirps in space, in the middle of this storm.')),
('c2',T('12:22 am,<br>March 2, 2017','A NASA probe was 18,900 miles up with its radio receiver running.')),
('c3',T('It sounds like birds','They’re radio waves, at their real speed and pitch. Scientists call it chorus.')),
('c4',T('The two of us were<br>standing under it','Outside Reykjavík. We had no idea.')),
('c5',T('Come stand in it','brooksgroves.com/northern-lights')+'<div class="c">The sky is a simulation that follows that night’s measurements: Leirvogur Observatory, DMSP SSUSI, Suomi NPP. Chirps: Van Allen Probes EMFISIS, University of Iowa and NASA, with the hiss cleaned up. Crackles re-created. Land: ArcticDEM (Polar Geospatial Center), Landsat 8, Copernicus. © OpenStreetMap contributors.</div>'),
('sp',f'<div class="s"><b>The recording</b><i>higher notes ↑</i><img src="data:image/jpeg;base64,{sp}"></div>')],css)
C={k:cv2.imread(f'{O}/{k}.png',-1).astype(np.float32) for k in('c1','c2','c3','c4','c5','sp')}
for k in C: C[k]=(C[k][:,:,:3],C[k][:,:,3:]/255.)
TM=[('c1',-1,4.9),('c2',5.7,11.0),('c3',11.8,18.2),('c4',20.6,24.6),('c5',25.0,28.1)]; E=lambda x:float(np.clip(x,0,1))**1*1.0
def a(s,x,y,f=.45,g=.4): v=min((s-x)/f,(y-s)/g,1); v=max(0,v); return v*v*(3-2*v)
yy=np.arange(1350)[:,None,None]; top=np.clip(1-yy/520,0,1)**1.25*.62; bot=np.clip((yy-1090)/160,0,1)*.62
stills=[int(x) for x in sys.argv[1].split(',')] if len(sys.argv)>1 else None
if not stills: ff=subprocess.Popen(['ffmpeg','-v','error','-y','-f','rawvideo','-pix_fmt','rgb24','-s','1080x1350','-r','30','-i','-','-i',O+'/mix2.wav','-vf','scale=out_color_matrix=bt709:out_range=tv,format=yuv420p','-c:v','libx264','-preset','slow','-crf','19','-maxrate','14M','-bufsize','24M','-colorspace','bt709','-color_primaries','bt709','-color_trc','bt709','-c:a','aac','-b:a','192k','-t','28','-movflags','+faststart',O+'/northern-lights.mp4'],stdin=subprocess.PIPE)
for i in (stills or range(840)):
    s=i/30; im=cv2.imread(f'{O}/f/{i:04d}.jpg').astype(np.float32); al=[(k,a(s,x,y,.45 if k!='c1' else .3)) for k,x,y in TM]; m=max(v for _,v in al)
    im*=1-top*max(m,.35)
    for k,v in al:
        if v>0:
            if k=='c5': im*=1-bot*v
            q=C[k]; im=im*(1-q[1]*v)+q[0]*q[1]*v
    v=a(s,6.4,19.9,.6,.7)
    if v>0:
        q=C['sp']; im=im*(1-q[1]*v)+q[0]*q[1]*v; x=int(80+920*(3.2+s)/23.58); 
        for d,w in((-1,.5),(0,1),(1,1),(2,.5)): im[1350-64-214+58:1350-64-18,x+d]=im[1350-64-214+58:1350-64-18,x+d]*(1-v*w)+np.array([255,255,255])*v*w
    if s>27.5: im*=max(0,1-(s-27.5)/.5*.0)
    im=np.clip(im,0,255).astype(np.uint8)
    if stills: cv2.imwrite(f'{O}/st{i}.jpg',im,[1,88])
    else: ff.stdin.write(cv2.cvtColor(im,cv2.COLOR_BGR2RGB).tobytes())
if not stills: ff.stdin.close(); ff.wait()
