# the clip's timeline: where the camera is and what the water is doing, t in seconds
import math, numpy as np
L=26.5; FPS=30; N=int(L*FPS)
def ss(a,b,x): u=min(1,max(0,(x-a)/(b-a))); return u*u*u*(u*(u*6-15)+10)
mix=lambda a,b,f:a+(b-a)*f
UP=np.array([46.6,None,-16.6],object); 
G=None
def ground(x,z):
    global G
    if G is None:
        from scipy import ndimage as nd; f=np.load('/home/claude/creek/fine.npz')['fine']; G=lambda x,z: float(nd.map_coordinates(f,[[(z+41)/.25-.5],[(x+93)/.25-.5]],order=1,mode='nearest')[0])
    return G(x,z)
def cam(t):
    k=ss(1.2,7.0,t); d=ss(6.0,26.5,t)
    e=np.array([46.6+.9*d,0,-16.6-.25*d]); e[1]=ground(46.6,-16.6)+1.75
    tg=np.array([66.,1.9+.15*d,-22.2-.9*d])
    a=np.array([54.-3*ss(0,7,t),50.,12.]); ta=np.array([74.,0.,-24.])
    h=math.exp(mix(math.log(a[1]),math.log(e[1]+3),k))-3*k if k<1 else e[1]
    z=1-ss(-2.5,5.6,t)   # a slow drift from the first frame, gone before the bank
    p=np.array([mix(a[0],e[0],k)-11*z,h+7*z,mix(a[2],e[2],ss(1.2,6.2,t))+5*z]); q=mix(ta,tg,ss(1.6,7.0,t))
    v=q-p; return dict(p=p.tolist(),yaw=math.atan2(v[0],-v[2]),pitch=math.atan2(v[1],math.hypot(v[0],v[2])))
import datetime as dt
PST=dt.timezone(dt.timedelta(hours=-8)); iso=lambda *a: dt.datetime(*a,tzinfo=PST)
A0,A1,A2=iso(2026,8,15,14),iso(2026,11,29,12),iso(2026,12,29,9); B0,B1=iso(2023,3,9,18),iso(2023,3,10,5,30)
SEG={'a':(6.2,14.0),'b':(13.3,23.3),'c':(22.6,L)}
def lerp(a,b,u): return a+(b-a)*u
def water(seg,t):
    if seg=='a':
        d=A0 if t<8.7 else lerp(A0,A1,ss(8.7,10.7,t)*1.0) if t<10.4 else None
        if t>=8.7:
            u=[8.7,9.1,10.3,10.9,12.9]; v=[0,.03,.72,.80,1.0]; f=float(np.interp(t,u,v)); d=lerp(A0,A2,f)
        return dict(k='year',d=d.isoformat())
    if seg=='b':
        u=min(1,max(0,(t-13.9)/6.5)); u=u*.93+.07*ss(0,1,u); return dict(k='flood',d=lerp(B0,B1,u).isoformat())
    return dict(k='week',d='end')
