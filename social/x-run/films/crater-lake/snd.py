import numpy as np,subprocess
from scipy.signal import butter,sosfilt
sr=48000;L=27;n=sr*L;t=np.arange(n)/sr;r=np.random.default_rng(21)
def nz(lo,hi): x=sosfilt(butter(2,[lo,hi],'band',fs=sr,output='sos'),r.normal(0,1,n)); return x/np.std(x)
def lfo(f,d): x=sosfilt(butter(1,f,'low',fs=sr,output='sos'),r.normal(0,1,n)); return 1+d*x/np.std(x)
k=lambda p,v:np.interp(t,p,v)
lake=k([0,.4,3,4.4,22.8,24.8,26.4,27],[0,1,1,0,0,1,1,0]); wind=k([0,3,7,8,10,13,14.6,15.4,15.6,21.3,22.3,24,27],[.25,.25,.2,.75,.5,.4,.9,.8,.1,.25,.7,.3,.25])
drain=k([0,2.9,3.6,6.2,7.1,7.6,27],[0,0,.8,1,.7,0,0]); rise=k([0,9.8,11,13.2,13.9,14.5,27],[0,0,.45,1,.7,0,0])
blast=k([0,15.44,15.5,16.4,18,20.2,21.4,22.4,27],[0,0,1,.80,.9,.85,.35,0,0]); fall=k([0,17.8,18.6,20.4,21.2,21.7,27],[0,0,.6,1,.8,0,0]); rain=k([0,21.6,22.3,23.8,25,27],[0,0,.9,1,0,0])
o=[]
for c in 'LR':
    lap=nz(150,640)*np.clip(lfo(.8,.9)-.55,0,None)**2*.6; w=nz(110,520)*lfo(.18,.5)*.42+nz(500,1500)*lfo(.25,.6)*.10
    gur=nz(90,420)*lfo(1.2,.3)*.55+nz(380,1100)*np.clip(lfo(6,.9)-.3,0,None)**2*.42+nz(1200,5200)*lfo(3,.4)*.16
    rum=nz(28,110)*lfo(3,.35)*.95+nz(100,420)*np.clip(lfo(9,1.)-.5,0,None)**2*.30
    roar=nz(26,95)*lfo(2.4,.3)*.95+nz(90,520)*lfo(4,.35)*.75+nz(500,2600)*lfo(6,.45)*.30+nz(2500,9000)*lfo(8,.5)*.09
    rock=nz(180,1800)*np.clip(lfo(16,1.)-1.0,0,None)**2*.55+nz(30,120)*lfo(3,.4)*.7
    rn=nz(1800,9500)*lfo(2,.12)*.30+nz(500,1800)*np.clip(lfo(22,.9)-.8,0,None)**1.5*.16
    o.append(lap*lake*.036+w*wind*.055+gur*drain*.17+rum*rise*.20+roar*blast*.27+rock*fall*.16+rn*rain*.27)
o=np.array(o)
def sweep(a,b,f0,f1,g,p=1.):
    m=(t>=a)&(t<b); u=(t[m]-a)/(b-a); f=f0*(f1/f0)**u; ph=2*np.pi*np.cumsum(f)/sr; o[:,m]+=np.sin(ph)*g*np.sin(np.pi*u**p)
sweep(3.0,7.4,190,62,.055,1.4); sweep(9.9,14.2,34,68,.16,1.3); sweep(17.8,21.6,74,29,.20,1.1)
m=t>=15.46; u=t[m]-15.46; o[:,m]+=(np.sin(2*np.pi*(46*u+18*(1-np.exp(-u*7))))*np.exp(-u*2.0)*.62)   # the thump
def bird(at,g,pan,seq):
    p=at
    for f0,f1,d in seq:
        m=int(d*sr); u=np.arange(m)/m; ph=2*np.pi*np.cumsum(f0+(f1-f0)*u)/sr; e=np.sin(np.pi*u)**1.4; s=np.sin(ph)*e*g; i=int(p*sr); m=min(m,n-i)
        if m>0: o[0,i:i+m]+=s[:m]*(1-pan); o[1,i:i+m]+=s[:m]*pan
        p+=d+.06
A=[(3300,3900,.09),(3900,3100,.12),(3300,4000,.10)]; B=[(2900,2500,.13),(2900,2500,.13)]
bird(.9,.030,.3,A); bird(2.1,.022,.7,B); bird(25.2,.030,.65,A); bird(26.0,.020,.3,B)
o*=np.interp(t,[0,.4,26,27],[0,1,1,0]); ref=np.sqrt((o[:,16*sr:20*sr]**2).mean()); o*=10**(-13/20)/ref; o=np.where(abs(o)>.55,np.sign(o)*(.55+.33*np.tanh((abs(o)-.55)/.33)),o)
subprocess.run(['ffmpeg','-v','error','-y','-f','f32le','-ac','2','-ar',str(sr),'-i','-','-ar','48000','mix.wav'],input=o.T.astype(np.float32).tobytes(),check=True)
import scipy.io.wavfile as W
q,x=W.read('mix.wav'); x=x/32768; print([round(float(20*np.log10(np.sqrt((x[int(a*q):int((a+1)*q)]**2).mean())+1e-9)),1) for a in range(27)],'peak',round(float(abs(x).max()),3))
