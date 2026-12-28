import cv2, json, glob, subprocess, sys, numpy as np
log=[json.loads(l) for l in sum([list(open(f'log2-{k}.jsonl')) for k in (0,700)],[])]; N=len(log)
tm=lambda t: next((r['n'] for r in log if r['t']>=t),N)/30
drag=[r['n']/30 for r in log if r['f']]; d0,d1=drag[0],drag[-1]
C=[('mustique',.0,3.5),('basils',3.8,7.6),('bowie',7.9,tm(271.5)),('jolies',tm(272.5),tm(286)),('lights',tm(298.5),d0-.5),('grab',d0-.1,d1+1.0),('end',tm(313),99)]
print([(c,round(a,1),round(b,1)) for c,a,b in C],'len',N/30)
OV={c:cv2.imread(f'ov2/{c}.png',cv2.IMREAD_UNCHANGED) for c,_,_ in C}
pre={}
for c,o in OV.items():
    ys=np.where(o[...,3].max(1)>0)[0]; bands=[(0,720)]+([(1533,1800)] if ys.max()>1533 else [])
    pre[c]=[(a,b,o[a:b,:,:3].astype(np.float32),o[a:b,:,3:4].astype(np.float32)/255) for a,b in bands]
yy=np.arange(720,dtype=np.float32)[:,None,None]; GR=.40*np.clip(1-yy/693,0,1)**1.2; INK=np.array([26,16,7],np.float32)
sm=lambda u:(lambda u:u*u*(3-2*u))(min(1,max(0,u)))
only=[int(x) for x in sys.argv[1:]]
def frame(i):
    im=cv2.imread(f'frames2/{i:05d}.jpg'); t=i/30; al={c:min(1 if a<=0 else sm((t-a)/.45),sm((b-t)/.45)) for c,a,b in C}; g=max(al.values())
    if t<2: g=max(g,al['mustique'])
    if g>0:
        z=im[:720].astype(np.float32); k=GR*g; im[:720]=z*(1-k)+INK*k
    for c,a in al.items():
        if a<=0: continue
        for y0,y1,rgb,A in pre[c]:
            z=im[y0:y1].astype(np.float32); k=A*a; im[y0:y1]=np.clip(z*(1-k)+rgb*k,0,255)
    f=log[i]['f']
    if f:
        u=(i/30-d0); a=min(sm(u/.2),sm((d1-i/30)/.25)); o=im.copy(); p=(int(f[0]*64/3),int(f[1]*64/3)); r=int((46-8*sm(u/.35))*64/3)
        cv2.circle(o,p,r,(234,246,253),-1,cv2.LINE_AA,4); im=cv2.addWeighted(o,.38*a,im,1-.38*a,0); o=im.copy(); cv2.circle(o,p,r,(255,255,255),5,cv2.LINE_AA,4); im=cv2.addWeighted(o,.9*a,im,1-.9*a,0)
    return im
if only:
    for i in only: cv2.imwrite(f'chk-{i:05d}.jpg',frame(i),[1,90])
    sys.exit()
p=subprocess.Popen(['ffmpeg','-v','error','-y','-f','rawvideo','-pix_fmt','rgb24','-s','1440x1800','-r','30','-i','-','-f','f32le','-ar','48000','-ac','2','-i','a.f32','-vf','scale=out_color_matrix=bt709:out_range=tv,format=yuv420p','-af','loudnorm=I=-20:TP=-2:LRA=9,aresample=48000','-c:v','libx264','-preset','slow','-crf','18','-maxrate','28M','-bufsize','50M','-profile:v','high','-colorspace','bt709','-color_primaries','bt709','-color_trc','bt709','-c:a','aac','-b:a','160k','-shortest','-movflags','+faststart','mustique-flight-hd.mp4'],stdin=subprocess.PIPE)
for i in range(N): p.stdin.write(cv2.cvtColor(frame(i),cv2.COLOR_BGR2RGB).tobytes())
p.stdin.close(); print('ffmpeg',p.wait())
