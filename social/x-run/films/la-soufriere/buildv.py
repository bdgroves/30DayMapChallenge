import cv2, json, subprocess, sys, numpy as np
N=1470
C=[('title',0,4.8),('dome',10.0,16.6),('boom',18.0,24.6),('left',25.1,30.7),('y2021',32.2,35.2),('ash',32.2,35.2),('y2023',35.6,37.3),('y2024',37.3,39.1),('y2025',39.1,40.9),('y2026',40.9,43.2),('grow',35.6,43.2),('end',43.8,99)]
OV={c:cv2.imread(f'ov/{c}.png',cv2.IMREAD_UNCHANGED) for c,_,_ in C}; pre={}
for c,o in OV.items():
    ys=np.where(o[...,3].max(1)>0)[0]; bands=[(0,720)]+([(1400,1800)] if ys.max()>1400 else [])
    pre[c]=[(a,b,o[a:b,:,:3].astype(np.float32),o[a:b,:,3:4].astype(np.float32)/255) for a,b in bands]
yy=np.arange(720,dtype=np.float32)[:,None,None]; GR=.46*np.clip(1-yy/700,0,1)**1.1; INK=np.array([26,16,7],np.float32)
y2=np.arange(500,dtype=np.float32)[:,None,None]; GB=.62*np.clip(y2/420,0,1)**1.3
x=np.arange(256)/255.; k=x+.16*(x-.46)*4*x*(1-x); LUT=np.stack([np.clip(k*.985,0,1),np.clip(k*.992,0,1),np.clip(k*1.012,0,1)],1); LUT=(LUT*255+.5).astype(np.uint8).reshape(1,256,3)
sm=lambda u:(lambda u:u*u*(3-2*u))(min(1,max(0,u)))
def frame(i):
    im=cv2.LUT(cv2.imread(f'fr/{i:05d}.jpg'),LUT); t=i/30; al={}
    for c,a,b in C:
        d=.22 if c[0]=='y' and c[1]=='2' else .45; al[c]=min(1 if a<=0 else sm((t-a)/d),sm((b+(.12 if d<.4 else 0)-t)/d))
    g=max(al.values())
    if 32<t<43: g=max(g,sm((t-32.2)/.45)*sm((43.2-t)/.45))
    if g>0: z=im[:720].astype(np.float32); q=GR*g; im[:720]=z*(1-q)+INK*q
    if al['end']>0: z=im[1300:].astype(np.float32); q=GB*al['end']; im[1300:]=z*(1-q)+INK*q
    for c,a in al.items():
        if a<=0: continue
        for y0,y1,rgb,A in pre[c]:
            z=im[y0:y1].astype(np.float32); q=A*a; im[y0:y1]=np.clip(z*(1-q)+rgb*q,0,255)
    return im
if len(sys.argv)>1:
    for i in sys.argv[1:]: cv2.imwrite(f'chk-{int(i):05d}.jpg',frame(int(i)),[1,90])
    sys.exit()
p=subprocess.Popen(['ffmpeg','-v','error','-y','-f','rawvideo','-pix_fmt','rgb24','-s','1440x1800','-r','30','-i','-','-f','f32le','-ar','48000','-ac','2','-i','a.f32','-vf','scale=out_color_matrix=bt709:out_range=tv,format=yuv420p','-af','loudnorm=I=-20:TP=-2:LRA=9,aresample=48000','-c:v','libx264','-preset','medium','-crf','18','-maxrate','28M','-bufsize','50M','-profile:v','high','-colorspace','bt709','-color_primaries','bt709','-color_trc','bt709','-c:a','aac','-b:a','160k','-shortest','-movflags','+faststart','soufriere-flight.mp4'],stdin=subprocess.PIPE)
for i in range(N): p.stdin.write(cv2.cvtColor(frame(i),cv2.COLOR_BGR2RGB).tobytes())
p.stdin.close(); print('ffmpeg',p.wait())
