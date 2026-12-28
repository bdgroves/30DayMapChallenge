import sys,subprocess,cv2,numpy as np,os; sys.path.insert(0,'/home/claude/work'); from caps import caps
O='/home/claude/work/salmon/film'; css='''.t{position:absolute;left:74px;top:70px;width:950px;color:#fff;text-shadow:0 2px 22px #000a,0 0 4px #0009}h1{font:600 104px/1.0 CG;letter-spacing:-.01em}p{font:500 43px/1.32 JO;margin-top:20px;max-width:880px}.c{position:absolute;left:74px;bottom:44px;width:930px;color:#ffffffe0;font:400 23px/1.38 JO;text-shadow:0 1px 6px #000c}'''
T=lambda h,p='':f'<div class="t"><h1>{h}</h1><p>{p}</p></div>'
caps(O,[('c1',T('Did I fall out<br>of the boat here?','Snowhole Rapid, Idaho, August 2022.<br>I honestly can’t remember.')),
('c2',T('So I asked my watch','It cooled off three degrees. That’s a splash.')),
('c3',T('This is me<br>actually swimming','88° to 72° in about a minute.')),
('c4',T('Same rapid,<br>that June','With 13 times the water.')),
('c5',T('Get in the boat','brooksgroves.com/salmon-river')+'<div class="c">Canyon: USGS lidar. Photo: USDA NAIP, recolored for August. Route and times: my GPS watch. Flows: USGS gauges. The waves, boulders, boats and people are drawn by the page, and the June water height is an estimate.</div>')],css)
C={k:cv2.imread(f'{O}/{k}.png',-1).astype(np.float32) for k in('c1','c2','c3','c4','c5')}
for k in C: C[k]=(C[k][:,:,:3],C[k][:,:,3:]/255.)
TM=[('c1',-1,6.2),('c2',6.9,11.0),('c3',11.6,15.6),('c4',16.1,20.2),('c5',21.0,27.1)]
def a(s,x,y,f=.4,g=.35): v=max(0,min((s-x)/f,(y-s)/g,1)); return v*v*(3-2*v)
yy=np.arange(1350)[:,None,None]; top=np.clip(1-yy/540,0,1)**1.2*.60; bot=np.clip((yy-1090)/160,0,1)*.62; N=810; CUT=[6.6,11.2,15.8,20.4]
stills=[int(x) for x in sys.argv[1].split(',')] if len(sys.argv)>1 else None
if not stills: ff=subprocess.Popen(['ffmpeg','-v','error','-y','-f','rawvideo','-pix_fmt','rgb24','-s','1080x1350','-r','30','-i','-','-i',O+'/mix.wav','-vf','scale=out_color_matrix=bt709:out_range=tv,format=yuv420p','-c:v','libx264','-preset','medium','-crf','20','-maxrate','14M','-bufsize','24M','-colorspace','bt709','-color_primaries','bt709','-color_trc','bt709','-c:a','aac','-b:a','192k','-t','27','-movflags','+faststart',O+'/lower-salmon.mp4'],stdin=subprocess.PIPE)
for i in (stills or range(N)):
    s=i/30; im=cv2.imread(f'{O}/f/{i:04d}.jpg').astype(np.float32); al=[(k,a(s,x,y)) for k,x,y in TM]; m=max(v for _,v in al); im*=1-top*max(m,.25)
    for k,v in al:
        if v>0:
            if k=='c5': im*=1-bot*v
            q=C[k]; im=im*(1-q[1]*v)+q[0]*q[1]*v
    im=np.clip(im,0,255).astype(np.uint8)
    if stills: cv2.imwrite(f'{O}/ct{i}.jpg',im,[1,88])
    else: ff.stdin.write(cv2.cvtColor(im,cv2.COLOR_BGR2RGB).tobytes())
if not stills: ff.stdin.close(); ff.wait()
