import numpy as np,subprocess
from scipy.signal import butter,sosfilt
sr=48000;L=27;n=sr*L;t=np.arange(n)/sr;r=np.random.default_rng(7)
def nz(lo,hi,p=0): x=sosfilt(butter(2,[lo,hi],'band',fs=sr,output='sos'),r.normal(0,1,n)); return x/np.std(x)
def lfo(f,d): x=sosfilt(butter(1,f,'low',fs=sr,output='sos'),r.normal(0,1,n)); return 1+d*x/np.std(x)
k=lambda p,v:np.interp(t,p,v)
# how loud the white water is, shot by shot
w=k([0,1.5,4.2,6.4,6.6,8.5,11.0,11.35,15.6,15.95,17.6,20.2,20.6,25.5,27],[.22,.32,.85,.95,.95,1.0,.9,.05,.05,1.05,1.2,1.1,.10,.07,0])
q=k([0,1.5,11.0,11.4,15.6,16,20.2,20.7,26,27],[.6,.6,.6,1,1,.7,.7,1,.8,0])
o=[]
for c in 'LR':
    roar=nz(45,260)*lfo(.7,.18)*.9+nz(250,1400)*lfo(1.6,.25)*.55; hiss=nz(1500,8500)*lfo(2.5,.4)*.30
    lap=nz(180,700)*np.clip(lfo(1.1,.9)-.6,0,None)**2*.35
    x=(roar*.75+hiss)*w*.30+(nz(60,400)*.5*lfo(.4,.25)+lap)*q*.055
    o.append(x)
o=np.array(o)
def drop(at,g):  # water gulps when he goes in and when the bow hits
    i=int(at*sr); m=int(.9*sr); e=np.exp(-np.arange(m)/(.16*sr)); b=sosfilt(butter(2,[70,900],'band',fs=sr,output='sos'),r.normal(0,1,m)); b/=b.std()
    for c in(0,1): o[c,i:i+m]+=b*e*g*(1 if c==0 else .85)
for a,g in((4.35,.22),(5.7,.26),(8.3,.2),(11.5,.10),(13.4,.05),(17.0,.26),(18.8,.24)): drop(a,g)
o*=np.interp(t,[0,.25,26,27],[0,1,1,0]); o=np.tanh(o*1.2)
subprocess.run(['ffmpeg','-v','error','-y','-f','f32le','-ac','2','-ar',str(sr),'-i','-','-af','loudnorm=I=-17:TP=-1.5:LRA=11','-ar','48000','film/mix.wav'],input=o.T.astype(np.float32).tobytes()); print([round(20*np.log10(np.sqrt((o[:,int(a*sr):int((a+3)*sr)]**2).mean())),1) for a in range(0,27,3)])
