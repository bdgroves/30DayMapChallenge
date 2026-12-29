import json,glob,subprocess,sys,numpy as np
from PIL import Image,ImageDraw
A=sys.argv[1:]; N=780; W,H=1080,1350
dam={}; [dam.update(json.load(open(p))) for p in glob.glob('f/dam_*.json')]
st=json.load(open('meta.json'))['st']; hx=[s[0] for s in st]; ar=[s[1]*.386102 for s in st]; exec(open('path.py').read())
C={k:Image.open(f'c/{k}.png').convert('RGBA') for k in ['m1','m2','m3','m4','m5','m6','cr','dam']+[f'y{v}' for v in range(33)]}
CAP=[('m1',.3,4.1),('m2',4.5,8.1),('m3',8.6,13.7),('m4',14.4,18.6),('m5',19.0,22.0),('m6',22.4,27)]
fade=lambda t,a,b,d=.35: max(0,min(1,(t-a)/d,(b-t)/d))
def put(im,c,al,xy=(0,0)):
    if al<=0: return
    if al<1: c=c.copy(); c.putalpha(c.getchannel('A').point(lambda v:int(v*al)))
    im.alpha_composite(c,xy)
yy,xx=np.mgrid[0:H,0:W]; vig=(1-.20*np.clip((((xx/W-.5)*1.25)**2+((yy/H-.48)*1.05)**2)*2.1,0,1))[...,None].astype('f4')
def frame(i):
    t=i/30; a=np.asarray(Image.open(f'f/{i:04d}.jpg').resize((W,H),Image.LANCZOS),'f4')/255
    g=a.mean(2,keepdims=True); a=g+(a-g)*1.13; a=np.clip(a,0,1); a=a*(1-.16)+.16*(a*a*(3-2*a)); a=a*vig*1.03
    im=Image.fromarray((np.clip(a,0,1)*255+.5).astype('u1')).convert('RGBA')
    al=fade(t,5.2,8.7)
    if al>0:
        x,y=dam[str(i)]; w,h=C['dam'].size; lx=int(max(24,x-w/2)); ly=int(y-h-58); L=Image.new('RGBA',(W,H)); ImageDraw.Draw(L).line([(x,ly+h),(x,y-6)],fill=(255,255,255,230),width=3); put(im,L,al); put(im,C['dam'],al,(lx,ly))
    v=int(round(min(32,np.interp(at(t)[4],hx,ar)))); put(im,C[f'y{v}'],fade(t,7.4,21.6))
    for k,a0,b0 in CAP: put(im,C[k],fade(t,a0,b0))
    put(im,C['cr'],1); return im.convert('RGB')
if A and A[0]=='still': [frame(int(k)).save(f'still_{k}.jpg',quality=92) for k in A[1:]]; sys.exit()
p=subprocess.Popen(['ffmpeg','-v','error','-y','-f','rawvideo','-pix_fmt','rgb24','-s',f'{W}x{H}','-r','30','-i','-','-i','mix.wav','-vf','scale=out_color_matrix=bt709:out_range=tv,format=yuv420p','-c:v','libx264','-preset','slow','-crf','19','-colorspace','bt709','-color_primaries','bt709','-color_trc','bt709','-c:a','aac','-b:a','160k','-t','26','-movflags','+faststart','tasmania.mp4'],stdin=subprocess.PIPE)
for i in range(N): p.stdin.write(frame(i).tobytes())
p.stdin.close(); p.wait(); print('done')
