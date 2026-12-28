import numpy as np,subprocess
from scipy.signal import fftconvolve,butter,sosfilt
sr=48000;L=28;n=sr*L;t=np.arange(n)/sr;r=np.random.default_rng(12)
raw=subprocess.run(['ffmpeg','-v','error','-i','/home/claude/bdgroves/northern-lights/c0022.mp3','-f','f32le','-ac','1','-ar',str(sr),'-'],capture_output=True).stdout
c=np.frombuffer(raw,np.float32).astype(float); off=int(3.2*sr); c=c[off:]; cl=len(c)/sr; print('chirps run',cl)
env=np.minimum(1,np.arange(len(c))/(.10*sr))*np.clip((len(c)-np.arange(len(c)))/(1.6*sr),0,1)**1.3; ch=np.zeros(n); ch[:len(c)]=c*env
ir=np.stack([r.uniform(-1,1,4*sr)*np.power(1-np.arange(4*sr)/(4*sr),2.6) for _ in 'LR']); ir/=np.sqrt((ir**2).sum(1,keepdims=True))
rv=lambda x:np.stack([fftconvolve(x,ir[k])[:n] for k in(0,1)])
bed=np.interp(t,[0,1.5,cl-2.5,cl+.8,26.6,28],[0,.30,.30,1,1,0])
chord=sum(v*(.55+.45*np.sin(2*np.pi*s*t+p))*(np.sin(2*np.pi*f*t)+.5*2/np.pi*np.arcsin(np.sin(2*np.pi*f*1.003*t))) for (f,v),s,p in zip([(73.42,.08),(110,.055),(146.83,.038),(220,.022),(277.18,.012),(329.63,.010)],r.uniform(.05,.12,6),r.uniform(0,6,6)))
w=sosfilt(butter(2,[180,560],'band',fs=sr,output='sos'),np.cumsum(r.normal(0,1,n)*.02)-0); w/=np.std(w); wind=.022*w*(1+.45*np.sin(.7*t)+.25*np.sin(1.9*t+1))
cr=np.zeros((2,n)); T=cl-1.5
while T<27:
    T+=r.exponential(.42); pop=r.random()<.3; q=1 if pop else r.integers(6,26); pan=r.uniform(.15,.85); a0=r.uniform(.03,.10)
    for e in range(q):
        st=int((T+(0 if pop else r.random()**1.4*.6))*sr); d=(.011 if pop else .0009+.0035*r.random())*sr; m=int(d*7); 
        if st+m>=n: continue
        i=np.arange(m); f=(700+500*r.random()) if pop else 1800+3800*r.random(); g=a0*(1 if pop else .2+.8*r.random()**2)*np.exp(-i/d)*(.55*np.sin(2*np.pi*f*i/sr)+.45*r.uniform(-1,1,m)); cr[0,st:st+m]+=g*(1-pan); cr[1,st:st+m]+=g*pan
cr*=np.interp(t,[0,cl-2,cl,28],[0,0,1,.8])
o=np.stack([ch,ch])*.62+rv(ch)*.055+rv(chord*2.4*bed)*.9+wind*bed+cr*2.2+np.stack([fftconvolve(cr[k],ir[k])[:n] for k in(0,1)])*.3
o*=np.interp(t,[0,26.8,28],[1,1,0]); o=np.tanh(o*1.15)/1.15; print('peak',abs(o).max(),[round(20*np.log10(np.sqrt((o[:,int(a*sr):int((a+4)*sr)]**2).mean())),1) for a in range(0,28,4)])
subprocess.run(['ffmpeg','-v','error','-y','-f','f32le','-ac','2','-ar',str(sr),'-i','-','-af','loudnorm=I=-16:TP=-1.5:LRA=9','-ar','48000','mix.wav'],input=o.T.astype(np.float32).tobytes())
