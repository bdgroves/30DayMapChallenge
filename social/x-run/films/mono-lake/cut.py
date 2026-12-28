import sys,json,subprocess; sys.path.insert(0,'/home/claude/work'); from caps import caps
O='/home/claude/work/ml2'
css='''.b{position:absolute;left:0;right:0;bottom:0;padding:190px 64px 92px;background:linear-gradient(0deg,#0b1018d8,#0b1018a8 50%,#0b101800)}h1{font:900 88px/1.06 PF;color:#fff;letter-spacing:-.012em;text-shadow:0 2px 22px #0008}p{font:400 36px/1.38 DM;color:#fff;margin-top:18px;text-shadow:0 1px 10px #000b}
.y{position:absolute;right:52px;top:52px;padding:18px 32px 22px;background:#0b1018c0;border-radius:10px;text-align:right;color:#fff}.y b{font:900 112px/1 PF;font-variant-numeric:lining-nums tabular-nums;display:block}.y span{font:400 38px/1.3 DM}'''
T=lambda h,p:f'<div class="b"><h1>{h}</h1><p>{p}</p></div>'
s=open('/home/claude/bdgroves.github.io/mono-lake/data.js',encoding='utf8').read(); L=json.JSONDecoder().raw_decode(s[s.index('window.MONO=')+12:].strip())[0]['levels']
yr=range(1941,1982)
caps(O,[('m1',T('Mono Lake, California','Los Angeles starts taking its creeks')),('m2',T('The red is the water that left','Half the lake was gone by 1981')),('m3',T('It’s coming back, slowly','This is the lake today')),('m4',T('About 10 feet to go','brooksgroves.com/mono-lake'))]+[(f'y{v}',f'<div class="y"><b>{v}</b><span>{round(L[v-1850]):,} ft</span></div>') for v in yr],css)
lv=json.load(open(O+'/lv.json')); y={i:v for i,v,_ in lv}
open(O+'/yr.txt','w').write(''.join(f"file 'y{y[i]}.png'\nduration {1/30:.6f}\n" for i in range(240)))
W=[('m1',.2,3.6),('m2',8.3,13.7),('m3',14.3,16.5),('m4',16.9,22)]
f=['[1]fps=30,format=rgba[y]',"[0]scale=in_range=pc:out_range=pc,format=gbrp[bg];[bg][y]overlay=enable='lt(t,7.99)':eof_action=pass:format=gbrp[v0]"]
for k,(n,a,b) in enumerate(W): f+=[f'[{k+2}]format=rgba,fade=in:st={a}:d=0.35:alpha=1,fade=out:st={b-.35:.2f}:d=0.35:alpha=1[o{k}]',f'[v{k}][o{k}]overlay=eof_action=pass:format=gbrp[v{k+1}]']
f.append('[v4]scale=out_color_matrix=bt709:out_range=tv,format=yuv420p[v]')
f.append('[6]lowpass=f=420,highpass=f=60,tremolo=f=0.13:d=0.45,loudnorm=I=-20:TP=-2,afade=in:d=1,afade=out:st=18.5:d=1.5,aresample=48000,pan=stereo|c0=c0|c1=c0[s]')
c=['ffmpeg','-v','error','-y','-framerate','30','-i',O+'/f/%04d.jpg','-f','concat','-safe','0','-i',O+'/yr.txt']
for n,_,_ in W: c+=['-loop','1','-framerate','30','-t','20.3','-i',f'{O}/{n}.png']
c+=['-f','lavfi','-i','anoisesrc=color=brown:amplitude=0.5:seed=9:d=20','-filter_complex',';'.join(f),'-map','[v]','-map','[s]','-c:v','libx264','-preset','slow','-crf','20','-colorspace','bt709','-color_primaries','bt709','-color_trc','bt709','-c:a','aac','-b:a','160k','-t','20','-movflags','+faststart',O+'/mono-lake.mp4']
subprocess.run(c,check=True)
