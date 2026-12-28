import subprocess,sys
S=[('hook',5.0),('start',3.4),('sun',3.6),('smith',3.4),('overland',5.2),('wines',3.8),('liberty',4.0),('end',4.2),('last',5.2)]
T=sum(s for _,s in S); out=sys.argv[1]; test=sys.argv[2:] ; cmd=['ffmpeg','-v','error','-y']
for n,_ in S: cmd+=['-i',f'shots/{n}.mp4']
cmd+=['-loop','1','-framerate','30','-t',f'{T}','-i','ov/shade.png']; k0=len(S)
f=[''.join(f'[{i}:v]' for i in range(k0))+f'concat=n={k0}:v=1,format=gbrp[c]',f'[{k0}:v]scale=1080:1350[sh];[c][sh]overlay=format=gbrp:eof_action=pass[v0]']; a=0
for k,(n,d0) in enumerate(S):
    s=a+(0 if k==0 else .25); d=d0-(0 if k==0 else .25)-(0 if n=='last' else .1); cmd+=['-loop','1','-framerate','30','-t',f'{d:.3f}','-i',f'ov/{n}.png']
    fi='' if k==0 else 'fade=in:st=0:d=0.35:alpha=1,'; fo='' if n=='last' else f'fade=out:st={d-.35:.3f}:d=0.35:alpha=1,'
    f.append(f'[{k0+1+k}:v]scale=1080:1350:flags=lanczos,format=rgba,{fi}{fo}setpts=PTS+{s}/TB[o{k}];[v{k}][o{k}]overlay=format=gbrp:eof_action=pass[v{k+1}]'); a+=d0
f.append(f'[v{k0}]scale=out_color_matrix=bt709:out_range=tv,format=yuv420p,setparams=colorspace=bt709:color_primaries=bt709:color_trc=bt709[v]')
cmd+=['-f','f32le','-ar','48000','-ac','2','-i','a.f32']; f.append(f'[{2*k0+1}:a]loudnorm=I=-20:TP=-2:LRA=9,aresample=48000[a]')
subprocess.run(cmd+['-filter_complex',';'.join(f),'-map','[v]','-map','[a]','-c:v','libx264','-preset','slow','-crf','18','-maxrate','14M','-bufsize','28M','-profile:v','high','-c:a','aac','-b:a','160k','-t',f'{T}','-movflags','+faststart',out],check=True)
