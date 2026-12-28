import subprocess,sys,cv2,numpy as np,json,os
# shots: 0-225 both, 225-363 bare, 363-513 south, 513-645 middle, 645-783 glacier, 783-1035 last
C=[('hook',.0,4.5),('rock',4.8,7.5),('cone',7.9,11.8),('south',12.4,16.8),('middle',17.4,21.2),('glacier',21.8,25.8),('last',26.4,29.6),('end',30.0,34.6)]
C=[c for c in C if c[1]<90]
W0,W1=2.0,4.6   # the line that takes the trees off crosses left to right between these seconds
def wipe():
    os.makedirs('f2',exist_ok=True)
    for n in range(1035):
        p=f'f2/{n:05d}.jpg'; q=f'frames/{n:05d}.jpg'
        if n<225:
            u=min(1,max(0,(n/30-W0)/(W1-W0))); u=u*u*(3-2*u); a=cv2.imread(q); b=cv2.imread(q.replace('.jpg','b.jpg')); w=a.shape[1]; x=int(round(u*w))
            a[:,:x]=b[:,:x]
            if 0<x<w: cv2.line(a,(x,0),(x,a.shape[0]),(234,246,253),5,cv2.LINE_AA)
            cv2.imwrite(p,a,[1,95])
        else:
            if os.path.lexists(p): os.remove(p)
            os.symlink('../'+q,p)
if not os.path.exists('f2/01034.jpg'): wipe()
out=sys.argv[1]; T='34.5'
cmd=['ffmpeg','-v','error','-y','-framerate','30','-i','f2/%05d.jpg','-loop','1','-framerate','30','-t',T,'-i','ov/shade.png']
f=['[1:v]scale=1080:1350[sh];[0:v][sh]overlay=format=gbrp:eof_action=pass[v0]']
for k,(n,a,b) in enumerate(C):
    d=b-a; cmd+=['-loop','1','-framerate','30','-t',f'{d:.3f}','-i',f'ov/{n}.png']; fi='' if a==0 else 'fade=in:st=0:d=0.4:alpha=1,'; fo='' if n=='end' else f'fade=out:st={d-.4:.3f}:d=0.4:alpha=1,'
    f.append(f'[{k+2}:v]scale=1080:1350:flags=lanczos,format=rgba,{fi}{fo}setpts=PTS+{a}/TB[o{k}];[v{k}][o{k}]overlay=format=gbrp:eof_action=pass[v{k+1}]')
f.append(f'[v{len(C)}]scale=out_color_matrix=bt709:out_range=tv,format=yuv420p,setparams=colorspace=bt709:color_primaries=bt709:color_trc=bt709[v]')
cmd+=['-f','f32le','-ar','48000','-ac','2','-i','a.f32']; f.append(f'[{len(C)+2}:a]loudnorm=I=-20:TP=-2:LRA=9,aresample=48000[a]')
subprocess.run(cmd+['-filter_complex',';'.join(f),'-map','[v]','-map','[a]','-c:v','libx264','-preset','slow','-crf','18','-maxrate','14M','-bufsize','28M','-profile:v','high','-c:a','aac','-b:a','160k','-t',T,'-movflags','+faststart',out],check=True)
