import json,subprocess,sys,os,numpy as np
from PIL import Image
from scipy import ndimage as nd
from path import *
A=sys.argv[1:]; W,H=1080,1350; M={int(k):v for k,v in json.load(open('num.json')).items()}; OUT='big-creek.mp4'; C={}
def cap(k):
    if k not in C: C[k]=Image.open(f'c/{k}.png').convert('RGBA')
    return C[k]
CAP=[('m1',-1,3.1),('m2',3.3,6.45),('m3',7.3,10.0),('m4',10.35,13.3),('m5',13.95,16.8),('m6',17.05,20.0),('m7',20.3,22.55),('m8',23.1,99)]
fade=lambda t,a,b,d=.28: max(0,min(1,(t-a)/d,(b-t)/d))
def put(im,c,al):
    if al<=0: return
    if al<1: c=c.copy(); c.putalpha(c.getchannel('A').point(lambda v:int(v*al)))
    im.alpha_composite(c)
rd=lambda f: np.asarray(Image.open(f).convert('RGB'),'f4')/255
def scene(seg,i):
    a=rd(f'f/{seg}{i:04d}.jpg'); g=a.mean(2,keepdims=True); a=g+(a-g)*1.08
    if seg=='b':
        a=np.clip(a,0,1)**.84   # the real rise was at night: pull the light down as the evening goes on, but keep it readable
        n=ss(13.9,17.5,i/FPS); a=a*(1-n*np.array([.16,.115,.05],'f4'))
    return np.clip(a,0,1)
def body(i):
    t=i/FPS
    if t<6.4: return np.clip(rd(f'dt/{i:04d}.jpg')*mix(1.28,1.,ss(1.8,4.6,t)),0,1)
    if t<8.1:      # the picture grows out of the dots
        d=rd(f'dt/{i:04d}.jpg'); s=scene('a',i); on=d.max(2)>.30; r=nd.distance_transform_edt(~on[::2,::2])*2; r=np.asarray(Image.fromarray(r.astype('f4')).resize((W,H),Image.BILINEAR)); u=(t-6.4)/1.7; R=1.5*(np.exp(u*6.1)-1); m=np.clip((R-r)/(8+R*.35),0,1)[...,None]*min(1,u*3.2)
        return d*(1-m)+s*m
    if t<13.35: return scene('a',i)
    if t<13.95: m=ss(13.35,13.95,t); return scene('a',i)*(1-m)+scene('b',i)*m
    if t<22.65: return scene('b',i)
    if t<23.25: m=ss(22.65,23.25,t); return scene('b',i)*(1-m)+scene('c',i)*m
    return scene('c',i)
yy,xx=np.mgrid[0:H,0:W]; vig=(1-.15*np.clip((((xx/W-.5)*1.25)**2+((yy/H-.48)*1.05)**2)*2.1,0,1))[...,None].astype('f4')
def frame(i):
    t=i/FPS; a=np.clip(body(i),0,1); a=a*(1-.12)+.12*(a*a*(3-2*a)); a=a*vig*1.07; im=Image.fromarray((np.clip(a,0,1)*255+.5).astype('u1')).convert('RGBA')
    put(im,cap('dots'),fade(t,-1,6.4))
    if i in M: put(im,cap(M[i]),max(0,min(1,(t-7.2)/.28)) if t<13 else 1 if t<22.4 else fade(t,0,22.8))
    for k,a0,b0 in CAP: put(im,cap(k),fade(t,a0,b0))
    put(im,cap('cr'),1); return im.convert('RGB')
if A and A[0]=='still': os.makedirs('st',exist_ok=True); [frame(int(k)).save(f'st/{int(k):04d}.jpg',quality=92) for k in A[1:]]; sys.exit()
p=subprocess.Popen(['ffmpeg','-v','error','-y','-f','rawvideo','-pix_fmt','rgb24','-s',f'{W}x{H}','-r','30','-i','-','-i','mix.wav','-vf','scale=out_color_matrix=bt709:out_range=tv,format=yuv420p','-c:v','libx264','-preset','slow','-crf','19','-maxrate','10M','-bufsize','20M','-colorspace','bt709','-color_primaries','bt709','-color_trc','bt709','-c:a','aac','-b:a','160k','-t',str(L),'-movflags','+faststart',OUT],stdin=subprocess.PIPE)
for i in range(N): p.stdin.write(frame(i).tobytes())
p.stdin.close(); p.wait(); print('done')
