import numpy as np
from scipy.interpolate import CubicSpline, PchipInterpolator
DUR=26
E=lambda t:(lambda u:u*u*(3-2*u))(min(1,max(0,t)))
# seconds, camera x,y,z (km; y is stretched height), look x,y,z, lens
KEY=[(0,  1.9,1.00,4.6,  .55,.05,-4.0, 46),
     (4.6,2.0,1.30,5.6,  .55,.05,-3.6, 45),
     (8.6,2.2,2.55,8.0,  .75,.0,-4.0, 44),
     (14, 2.3,4.0,10.0,  1.1,.0,-4.8, 44),
     (18.2,2.3,4.1,9.4,  1.3,.0,-5.6, 44),
     (22, 2.1,2.1,1.6,   2.2,.1,-9.5, 45),
     (26, 2.05,1.45,-2.4,2.9,.2,-15, 46)]
K=np.array(KEY,float); S=CubicSpline(K[:,0],K[:,1:],bc_type='clamped')
hh=PchipInterpolator([0,6.8,8.6,11.4,13.8,14.8,18.8,21.2,26],[5,5,14,44,67,69.7,69.7,5,5])
def at(t):
    v=S(t); h=float(hh(t)); on=1 if 6.8<t<21.2 else 0
    line=E((t-14.6)/1.2)*.95 if t<18.8 else .95
    op=.92*E((t-4.5)/1.1)*(1-E((t-18.7)/1.4))
    return [list(map(float,v[:3])),list(map(float,v[3:6])),float(v[6]),float(t),h,on,float(line),float(op)]
