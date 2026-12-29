import json,subprocess,sys,numpy as np
from PIL import Image,ImageDraw
from path import at
A=sys.argv[1:]; N=810; W,H=1080,1350; ft=json.load(open('ft.json')); OUT='crater-lake.mp4'
C={}
def cap(k):
    if k not in C: C[k]=Image.open(f'c/{k}.png').convert('RGBA')
    return C[k]
CAP=[('m1',.25,2.85),('m2',3.15,7.15),('m3',7.5,10.1),('m4',10.5,15.0),('m5',15.65,18.1),('m6',18.4,21.5),('m7',21.9,24.8),('m8',25.05,28)]
fade=lambda t,a,b,d=.3: max(0,min(1,(t-a)/d,(b-t)/d))
def put(im,c,al,xy=(0,0)):
    if al<=0: return
    if al<1: c=c.copy(); c.putalpha(c.getchannel('A').point(lambda v:int(v*al)))
    im.alpha_composite(c,xy)
import math
def proj(o,p,HALF=13.0,CC=.02,EX=1.5):
    x,y,m=p; v=np.array([(x+.5)*CC-HALF,m/1000*EX,(y+.5)*CC-HALF]); c=np.array(o['c']); f=np.array(o['l'])-c; f/=np.linalg.norm(f); s=np.cross(f,[0,1,0]); s/=np.linalg.norm(s); u=np.cross(s,f); d=v-c; z=d@f; k=1/math.tan(math.radians(o['fov']/2)); return (1+d@s/z*k/(W/H))*W/2,(1-d@u/z*k)*H/2
def tag(im,k,o,p,al,dx,dy):
    if al<=0: return
    x,y=proj(o,p); c=cap(k); w,h=c.size; lx=int(min(max(24,x+dx-w/2),W-24-w)); ly=int(y+dy-h); L=Image.new('RGBA',(W,H)); ax=min(max(x,lx+20),lx+w-20); ImageDraw.Draw(L).line([(ax,ly+h),(x,y-4)],fill=(255,255,255,235),width=3); put(im,L,al); put(im,c,al,(lx,ly))
yy,xx=np.mgrid[0:H,0:W]; vig=(1-.16*np.clip((((xx/W-.5)*1.25)**2+((yy/H-.48)*1.05)**2)*2.1,0,1))[...,None].astype('f4')
def frame(i):
    t=i/30; o=at(t); a=np.asarray(Image.open(f'f/{i:04d}.jpg').resize((W,H),Image.LANCZOS),'f4')/255
    g=a.mean(2,keepdims=True); a=g+(a-g)*1.10; a=np.clip(a,0,1); a=a*(1-.14)+.14*(a*a*(3-2*a)); a=a*vig*1.10
    im=Image.fromarray((np.clip(a,0,1)*255+.5).astype('u1')).convert('RGBA')
    tag(im,'wiz',o,o['pts'][0],fade(t,7.45,10.0),-10,-92); tag(im,'mer',o,o['pts'][1],fade(t,7.45,10.0),110,-120)
    put(im,cap(f'n{ft[i]}'),fade(t,3.0,7.6)); put(im,cap('ago'),fade(t,10.5,15.35)); put(im,cap(f'n{ft[i]}'),fade(t,21.9,28))
    for k,a0,b0 in CAP: put(im,cap(k),fade(t,a0,b0))
    put(im,cap('cr'),1); return im.convert('RGB')
if A and A[0]=='still': [frame(int(k)).save(f'still_{k}.jpg',quality=92) for k in A[1:]]; sys.exit()
p=subprocess.Popen(['ffmpeg','-v','error','-y','-f','rawvideo','-pix_fmt','rgb24','-s',f'{W}x{H}','-r','30','-i','-','-i','mix.wav','-vf','scale=out_color_matrix=bt709:out_range=tv,format=yuv420p','-c:v','libx264','-preset','slow','-crf','19','-maxrate','9M','-bufsize','18M','-colorspace','bt709','-color_primaries','bt709','-color_trc','bt709','-c:a','aac','-b:a','160k','-t','27','-movflags','+faststart',OUT],stdin=subprocess.PIPE)
for i in range(N): p.stdin.write(frame(i).tobytes())
p.stdin.close(); p.wait(); print('done')
