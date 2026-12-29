# all made here from noise and tones; the river's loudness follows the real flow
import numpy as np,subprocess,json,datetime as dt
from scipy.signal import butter,sosfilt
from path import *
sr=48000; n=int(sr*L); t=np.arange(n)/sr; r=np.random.default_rng(11)
def nz(lo,hi): x=sosfilt(butter(2,[lo,hi],'band',fs=sr,output='sos'),r.normal(0,1,n)); return x/np.std(x)
def lfo(f,d): x=sosfilt(butter(1,f,'low',fs=sr,output='sos'),r.normal(0,1,n)); return 1+d*x/np.std(x)
k=lambda p,v:np.interp(t,p,v)
R=json.load(open('../page/data.json'))['record']
def flow(tt):
    s='a' if tt<13.65 else 'b' if tt<22.95 else 'c'
    if tt<6.6: return 0
    if s=='c': return 4.85
    w=water(s,tt); o=R[w['k']]; i=(dt.datetime.fromisoformat(w['d'])-dt.datetime.fromisoformat(o['t0'].replace('Z','+00:00'))).total_seconds()/60/o['step']; return float(np.interp(i,range(len(o['q'])),o['q']))
fr=np.arange(0,L,.05); q=np.array([flow(x) for x in fr]); q=np.convolve(np.pad(q,6,'edge'),np.ones(13)/13,'valid'); l=np.log10(q+1)/np.log10(2951); river=np.interp(t,fr,l)
print('flow heard at',[(x,round(float(np.interp(x,fr,q)),1)) for x in (8,11,13,15,17,19,20.5,22,24)])
trick=np.clip(np.interp(t,fr,q)*2.2,0,1)*(1-np.clip((river-.35)/.25,0,1)); roar=np.clip((river-.38)/.62,0,1)**1.5
rain=k([0,13.4,14.2,22.4,23.2,L],[0,0,1,1,0,0]); birds=k([0,6.6,7.6,10.2,11.2,L],[0,0,1,1,0,0]); hush=k([0,.5,5.8,7.,8.,L],[0,1,1,.5,0,0]); wind=k([0,6.4,8,10.4,13.2,14.4,22.6,24,L],[.12,.2,.4,.6,.5,.8,.7,.35,.2])
o=[]
for c in 'LR':
    w=nz(110,520)*lfo(.2,.5)*.42+nz(500,1500)*lfo(.25,.6)*.12
    tr=nz(420,1500)*np.clip(lfo(7,.9)-.35,0,None)**2*.42+nz(1400,4200)*np.clip(lfo(11,.9)-.5,0,None)**2*.20+nz(180,520)*lfo(1.4,.4)*.22
    ro=nz(28,120)*lfo(1.6,.3)*.95+nz(110,620)*lfo(3,.3)*.85+nz(600,2600)*lfo(5,.4)*.34+nz(2500,8500)*lfo(7,.45)*.10+nz(60,260)*np.clip(lfo(4,1.)-1.1,0,None)**2*.6
    rn=nz(1800,9500)*lfo(2,.12)*.30+nz(500,1800)*np.clip(lfo(22,.9)-.8,0,None)**1.5*.14
    hu=nz(70,240)*lfo(.4,.4)*.5
    o.append(w*wind*.075+tr*trick*.19+ro*roar*.27+rn*rain*(.13+.05*roar)+hu*hush*.085)
o=np.array(o)
# the dots: a soft scatter of high pings, thick at first, then gathering as the picture forms
for j in range(520):
    a=r.uniform(0.05,7.4)**1.0; g=(.019 if a<5.6 else .028)*r.uniform(.4,1); f=r.choice([1174.7,1318.5,1568,1760,2093,2349,2637,3136]); d=r.uniform(.10,.30); m=int(d*sr); i=int(a*sr); m=min(m,n-i); u=np.arange(m)/sr; s=np.sin(2*np.pi*f*u)*np.exp(-u*22)*np.minimum(1,u*400)*g; p=r.uniform(); o[0,i:i+m]+=s*(1-p); o[1,i:i+m]+=s*p
def sweep(a,b,f0,f1,g,p=1.):
    m=(t>=a)&(t<b); u=(t[m]-a)/(b-a); f=f0*(f1/f0)**u; o[:,m]+=np.sin(2*np.pi*np.cumsum(f)/sr)*g*np.sin(np.pi*u**p)
sweep(1.2,7.0,150,58,.05,1.3); sweep(6.3,8.1,60,120,.05,.8)
def bird(at,g,pan,seq):
    p=at
    for f0,f1,d in seq:
        m=int(d*sr); u=np.arange(m)/m; s=np.sin(2*np.pi*np.cumsum(f0+(f1-f0)*u)/sr)*np.sin(np.pi*u)**1.4*g*1.9; i=int(p*sr); m=min(m,n-i)
        if m>0: o[0,i:i+m]+=s[:m]*(1-pan); o[1,i:i+m]+=s[:m]*pan
        p+=d+.06
A=[(3300,3900,.09),(3900,3100,.12),(3300,4000,.10)]; B=[(2900,2500,.13),(2900,2500,.13)]; Cc=[(4200,4600,.05)]*4
bird(7.5,.034,.3,A); bird(8.5,.026,.72,B); bird(9.2,.022,.2,Cc); bird(9.8,.026,.6,A); bird(23.7,.032,.65,A); bird(24.8,.024,.3,B); bird(25.5,.018,.7,Cc)
o*=np.interp(t,[0,.15,L-1.0,L],[0,1,1,0]); ref=np.sqrt((o[:,int(20*sr):int(22.4*sr)]**2).mean()); o*=10**(-13.5/20)/ref; o=np.where(abs(o)>.55,np.sign(o)*(.55+.33*np.tanh((abs(o)-.55)/.33)),o)
subprocess.run(['ffmpeg','-v','error','-y','-f','f32le','-ac','2','-ar',str(sr),'-i','-','mix.wav'],input=o.T.astype(np.float32).tobytes(),check=True)
import scipy.io.wavfile as WV
s,x=WV.read('mix.wav'); x=x/32768; print([round(float(20*np.log10(np.sqrt((x[int(a*s):int((a+1)*s)]**2).mean())+1e-9)),1) for a in range(26)],'peak',round(float(abs(x).max()),3))
