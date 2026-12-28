"""python3 cut.py out.mp4 [t0 len]  : captions over the frames, wind and surf underneath."""
import subprocess,sys
C=[('hook',.0,6.3),('des',6.9,11.1),('many',11.7,28.1),('l1',12.1,14.9),('l2',15.3,18.2),('l3',18.6,21.5),('l4',21.9,24.9),('l5',25.3,28.1),('sea',28.7,34.2),('join',34.6,39.3),('end',40.0,46.2)]
out=sys.argv[1]; still=len(sys.argv)>2
cmd=['ffmpeg','-v','error','-y','-framerate','30','-i','frames/%05d.jpg','-loop','1','-framerate','30','-t','46','-i','ov/shade.png']
f=['[0:v][1:v]overlay=format=gbrp:shortest=0:eof_action=pass[v0]']
for k,(n,a,b) in enumerate(C):
    cmd+=['-loop','1','-framerate','30','-t',f'{b-a:.3f}','-i',f'ov/{n}.png']; d=b-a; fi='' if a==0 else 'fade=in:st=0:d=0.4:alpha=1,'; fo='' if n=='end' else f'fade=out:st={d-.4:.3f}:d=0.4:alpha=1,'
    f.append(f'[{k+2}:v]format=rgba,{fi}{fo}setpts=PTS+{a}/TB[o{k}]'); f.append(f'[v{k}][o{k}]overlay=format=gbrp:eof_action=pass[v{k+1}]')
f.append(f'[v{len(C)}]scale=out_color_matrix=bt709:out_range=tv:flags=lanczos,format=yuv420p,setparams=colorspace=bt709:color_primaries=bt709:color_trc=bt709[v]')
if still:
    subprocess.run(cmd+['-filter_complex',';'.join(f),'-map','[v]','-ss',sys.argv[2],'-frames:v','1','-c:v','mjpeg','-q:v','3',out],check=True)
else:
    n=len(C)+2; cmd+=['-f','f32le','-ar','48000','-ac','2','-i','a.f32']; f.append(f'[{n}:a]loudnorm=I=-20:TP=-2:LRA=9,aresample=48000[a]')
    subprocess.run(cmd+['-filter_complex',';'.join(f),'-map','[v]','-map','[a]','-c:v','libx264','-preset','slow','-crf','18','-maxrate','28M','-bufsize','50M','-profile:v','high','-c:a','aac','-b:a','160k','-t','46','-movflags','+faststart',out],check=True)
