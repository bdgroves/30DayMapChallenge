import numpy as np,subprocess
from scipy.signal import butter,sosfilt
sr=48000;L=26;n=sr*L;t=np.arange(n)/sr;r=np.random.default_rng(11)
def nz(lo,hi): x=sosfilt(butter(2,[lo,hi],'band',fs=sr,output='sos'),r.normal(0,1,n)); return x/np.std(x)
def lfo(f,d): x=sosfilt(butter(1,f,'low',fs=sr,output='sos'),r.normal(0,1,n)); return 1+d*x/np.std(x)
k=lambda p,v:np.interp(t,p,v)
# the river talks, goes quiet as the lake covers it, and comes back
riv=k([0,1,4.5,7.2,10.5,13.5,18.8,20.2,21.6,24.8,26],[0,.75,.8,.8,.30,.03,.02,.35,1.0,1.0,0])
lake=k([0,7,11,14.5,18.6,20.4,26],[0,0,.55,1,1,.1,0])
low=k([0,6.6,9,13.8,15.2,18.6,19.6,26],[0,0,.55,1,.55,.45,.0,0])
drain=k([0,18.7,19.4,20.6,21.8,26],[0,0,1,.8,0,0])
o=[]
for c in 'LR':
    roar=nz(60,320)*lfo(.6,.2)*.75+nz(300,1500)*lfo(1.8,.28)*.55; hiss=nz(1600,8000)*lfo(3,.45)*.26; burb=nz(420,1150)*np.clip(lfo(7,.9)-.35,0,None)**2*.30
    lap=nz(150,620)*np.clip(lfo(.8,.9)-.55,0,None)**2*.55; wind=nz(110,520)*lfo(.18,.5)*.35+nz(500,1400)*lfo(.25,.6)*.07
    x=(roar+hiss+burb)*riv*.20+(lap*.8+wind)*lake*.105+wind*.020+(nz(120,900)*lfo(4,.3)*.8+nz(900,5000)*.25)*drain*.13
    o.append(x)
o=np.array(o)
hum=(np.sin(2*np.pi*55*t)+.6*np.sin(2*np.pi*82.4*t+.4)+.35*np.sin(2*np.pi*110.3*t))*low*.050*(1+.12*np.sin(2*np.pi*.23*t)); o+=hum
def bird(at,g,pan,seq):
    p=at
    for f0,f1,d in seq:
        m=int(d*sr); u=np.arange(m)/m; ph=2*np.pi*np.cumsum(f0+(f1-f0)*u)/sr; e=np.sin(np.pi*u)**1.4; s=np.sin(ph)*e*g; i=int(p*sr); m=min(m,n-i)
        if m>0: o[0,i:i+m]+=s[:m]*(1-pan); o[1,i:i+m]+=s[:m]*pan
        p+=d+.05
for a,g,pn,q in ((1.4,.030,.3,[(2600,3100,.12),(3100,2500,.16),(2700,3300,.14)]),(3.3,.022,.7,[(3400,2900,.1),(3400,2900,.1),(3500,2800,.14)]),(22.3,.032,.65,[(2600,3100,.12),(3100,2500,.16),(2700,3300,.14)]),(24.0,.024,.3,[(3400,2900,.1),(3400,2900,.1),(3500,2800,.14)])): bird(a,g,pn,q)
o*=np.interp(t,[0,.4,24.6,26],[0,1,1,0]); o=np.tanh(o*1.15)
subprocess.run(['ffmpeg','-v','error','-y','-f','f32le','-ac','2','-ar',str(sr),'-i','-','-af','loudnorm=I=-18:TP=-1.5:LRA=14','-ar','48000','mix.wav'],input=o.T.astype(np.float32).tobytes(),check=True)
print([round(float(20*np.log10(np.sqrt((o[:,int(a*sr):int((a+2)*sr)]**2).mean()))),1) for a in range(0,26,2)])
