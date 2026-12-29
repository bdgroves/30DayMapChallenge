import numpy as np
from scipy.interpolate import PchipInterpolator
DUR=27
E=lambda t:(lambda u:u*u*(3-2*u))(min(1.,max(0.,t)))
#      s     camera x,y,z        look x,y,z        lens
KEY=[(0,   -6.95,3.10,5.75,  -.62,-.10,-.40, 46),
     (2.6, -6.72,2.98,5.55,  -.60,-.12,-.40, 46),
     (7.4, -6.05,3.16,5.85,  -.55,-.30,-.32, 45),
     (9.8, -5.95,3.24,6.40,  -.50,-.20,-.25, 45),
     (13.8,-8.10,3.20,12.5,  -.12,1.35, .00, 42),
     (15.4,-8.45,3.02,13.3,  -.10,1.75, .00, 43),
     (17.6,-8.60,2.75,14.2,  -.10,3.20, .00, 48),
     (19.4,-7.95,3.75,11.9,  -.15,1.75, .00, 47),
     (21.5,-7.20,3.95,8.70,  -.35, .25,-.10, 46),
     (24.8,-6.98,3.30,6.15,  -.60,-.08,-.36, 46),
     (27,  -6.95,3.10,5.75,  -.62,-.10,-.40, 46)]
K=np.array(KEY,float); S=PchipInterpolator(K[:,0],K[:,1:])
from scipy.ndimage import gaussian_filter1d
_t=np.arange(0,DUR+1e-6,1/60); _v=gaussian_filter1d(S(_t),26,axis=0,mode='nearest')
_L=PchipInterpolator([0,2.7,3.2,7.0,7.5,21.7,22.2,24.6,25.1,27],[0,0,-6,-560,-600,-600,-585,-14,0,0])
R=np.random.default_rng(4); _n=gaussian_filter1d(R.normal(0,1,(len(_t),2)),3,axis=0); _n/=_n.std()
def lvl(t): return float(_L(t))
def at(t):
    v=np.array([np.interp(t,_t,_v[:,i]) for i in range(7)]); L=lvl(t)
    sh=.011*E((t-16)/1.2)*(1-E((t-20)/1.6)); v[3]+=sh*np.interp(t,_t,_n[:,0]); v[4]+=sh*np.interp(t,_t,_n[:,1])
    if t<9.8: D=3000.
    elif t<14: D=2380*(1-E((t-9.8)/4.1))
    elif t<17.9: D=0.
    else: D=2450*min(1,max(0,(t-17.9)/3.3))**1.55
    if D>=2440: D=3000.
    gr=1. if t<14.6 else E((t-21.9)/2.35)
    fr=(t-15.5)/1.5; lo=(t-20.3)/2.6
    pl=E((t-15.45)/.25)*(1-E((t-21.2)/1.6))
    return dict(c=[float(x) for x in v[:3]],l=[float(x) for x in v[3:6]],fov=float(v[6]),t=float(t),L=L if L>-599 else -600.,D=float(D),gr=float(gr),
        ash=.95*E((t-16.2)/3.2)*(1-E((t-21.9)/3.0)),dk=.86*E((t-15.5)/1.8)*(1-E((t-21.0)/3.0)),ct=E((t-3.1)/1.)*(1-E((t-9.9)/1.6)),
        pl=float(pl),ring=E((t-17.7)/1.9),fr=float(fr),lo=float(lo),pts=[[482.7,683.1,236],[680,552,-140]])
