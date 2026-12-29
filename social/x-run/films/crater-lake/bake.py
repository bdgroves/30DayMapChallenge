# real ground + two rebuilt ones: M = the lost mountain (a sketch), Z0 = caldera floor before the young volcanoes
import json,re,numpy as np
from PIL import Image
from scipy.ndimage import gaussian_filter,distance_transform_edt,map_coordinates,label
from numba import njit
R='/home/claude/bdgroves.github.io/crater-lake/'; s=open(R+'data.js').read(); D=json.JSONDecoder().raw_decode(s[s.index('window.CRATER=')+14:])[0]
a=np.asarray(Image.open(R+'height.png').convert('RGB')).astype(np.float64); z=(a[...,0]*256+a[...,1])/16+1200; lake=a[...,2]>127; N=1300
z=gaussian_filter(z,.6); print('z',z.min(),z.max(),'lake km2',lake.sum()*4e-4)
yy,xx=np.mgrid[0:N,0:N].astype(float); cx,cy=D['cx'],D['cy']; dx,dy=xx-cx,yy-cy; r=np.hypot(dx,dy)*20; rr=np.array(D['rimr'],float); rh=np.array(D['rimh'],float)
q=(np.arctan2(dy,dx)+np.pi)/(2*np.pi)*180-.5; ip=lambda A:np.interp(q%180,np.arange(181),np.append(A,A[0]))
Rm=ip(rr); Hr=ip(rh); T=np.clip(1-r/Rm,0,1); PEAK=3660
rng=np.random.default_rng(7)
def fbm(sc,oc=5,seed=0):
    g=np.random.default_rng(seed); o=np.zeros((N,N)); am=1
    for k in range(oc): o+=am*gaussian_filter(g.normal(0,1,(N,N)),sc/2**k,mode='wrap')*(sc/2**k)*3.5; am*=.52
    return o/o.std()
# a cluster of cones, not one: main summit, two shoulders, all inside the rim
def peak(px,py,h,w,p): d=np.hypot(xx-px,yy-py)*20; return h*np.clip(1-d/w,0,1)**p
base=Hr+(PEAK-Hr)*T**1.14*.90
M=np.maximum(base,Hr*0+base+0); M+=peak(cx-28,cy+10,330,1900,1.5)+peak(cx+78,cy+52,270,1500,1.3)+peak(cx-92,cy-62,250,1500,1.3)
M+=fbm(34,5,3)*46*np.clip(T*4,0,1)*np.clip(1.25-T,0,1)+fbm(9,4,5)*13*np.clip(T*5,0,1)
M=np.where(T>0,M,z)
@njit(cache=True)
def erode(h,n,seed,mask):
    np.random.seed(seed); H,W=h.shape; ps=np.argwhere(mask)
    for k in range(n):
        j=np.random.randint(ps.shape[0]); y=ps[j,0]+np.random.random(); x=ps[j,1]+np.random.random(); vx=vy=0.; sp=1.; wa=1.; sd=0.
        for i in range(90):
            iy,ix=int(y),int(x)
            if iy<2 or ix<2 or iy>H-4 or ix>W-4: break
            fy,fx=y-iy,x-ix; a,b,c,d=h[iy,ix],h[iy,ix+1],h[iy+1,ix],h[iy+1,ix+1]
            gx=(b-a)*(1-fy)+(d-c)*fy; gy=(c-a)*(1-fx)+(d-b)*fx; h0=a*(1-fx)*(1-fy)+b*fx*(1-fy)+c*(1-fx)*fy+d*fx*fy
            vx=vx*.12-gx*.88; vy=vy*.12-gy*.88; l=(vx*vx+vy*vy)**.5
            if l<1e-6: break
            vx/=l; vy/=l; nx,ny=x+vx,y+vy; jy,jx=int(ny),int(nx)
            if jy<2 or jx<2 or jy>H-4 or jx>W-4: break
            gy2,gx2=ny-jy,nx-jx; h1=h[jy,jx]*(1-gx2)*(1-gy2)+h[jy,jx+1]*gx2*(1-gy2)+h[jy+1,jx]*(1-gx2)*gy2+h[jy+1,jx+1]*gx2*gy2; dh=h1-h0
            cap=max(-dh/20,.01)*sp*wa*26
            if sd>cap or dh>0:
                de=min(dh,sd) if dh>0 else (sd-cap)*.25
                sd-=de; h[iy,ix]+=de*(1-fx)*(1-fy); h[iy,ix+1]+=de*fx*(1-fy); h[iy+1,ix]+=de*(1-fx)*fy; h[iy+1,ix+1]+=de*fx*fy
            else:
                er=min((cap-sd)*.22,-dh)
                sd+=er
                for oy in range(-1,3):
                    for ox in range(-1,3):
                        w=max(0.,1.9-((oy-fy)**2+(ox-fx)**2)**.5)/7.6; h[iy+oy,ix+ox]-=er*w
            sp=max(.2,(sp*sp+max(-dh,-1.)/20*3)**.5); sp=min(sp,2.4); wa*=.975; y,x=ny,nx
    return h

@njit(cache=True)
def carve(h,mask,K,m,dt,steps,kd,dx):
    """stream-power erosion (implicit, D8) plus slope creep. Rim cells stay put."""
    H,W=h.shape; n=H*W; oy=np.array([-1,-1,-1,0,0,1,1,1]); ox=np.array([-1,0,1,-1,1,-1,0,1]); dl=np.array([2**.5,1,2**.5,1,1,2**.5,1,2**.5])*dx
    h=h.copy(); f=h.ravel(); mk=mask.ravel()
    for s in range(steps):
        np.random.seed(s); rec=np.arange(n); L=np.ones(n)
        for i in range(n):
            if not mk[i]: continue
            y,x=i//W,i%W; best=0.
            for k in range(8):
                j=(y+oy[k])*W+x+ox[k]; g=(f[i]-f[j])/dl[k]*(.72+.56*np.random.random())
                if g>best: best=g; rec[i]=j; L[i]=dl[k]
        o=np.argsort(f); A=np.full(n,dx*dx)
        for q in range(n-1,-1,-1):
            i=o[q]
            if rec[i]!=i: A[rec[i]]+=A[i]
        for q in range(n):
            i=o[q]
            if mk[i] and rec[i]!=i:
                F=K*dt*max(A[i]-45*dx*dx,0.)**m/L[i]; v=(f[i]+F*f[rec[i]])/(1+F); f[i]=v
        for rep in range(2):
            g=f.copy()
            for i in range(n):
                if mk[i]: f[i]+=kd*((g[i-1]+g[i+1]+g[i-W]+g[i+W])*.8+(g[i-W-1]+g[i-W+1]+g[i+W-1]+g[i+W+1])*.2-4*g[i])
    return h
inside=T>0; dist,(iy,ix)=distance_transform_edt(inside,return_indices=True)
near=np.where(inside,z[iy,ix],z); near=np.where(inside,gaussian_filter(near,14),z)   # rim height, real ground
A0=near+(PEAK-near)*T**1.42; bump=peak(cx+62,cy+50,300,1500,1.5)+peak(cx-80,cy-40,270,1500,1.5)+peak(cx+24,cy-74,190,1200,1.5)
A0=A0+(bump+fbm(30,4,3)*48+fbm(9,3,5)*10)*np.clip(T*3.2,0,1)
A0=np.where(inside,A0+np.abs(fbm(11,3,17))*42*T**2,z)
M=carve(A0,inside,5.5e-5,.5,1500.,46,.13,20.); print('cut',(A0-M)[inside].max(),(A0-M)[inside].mean())
M=np.where(inside,gaussian_filter(M,.6)+fbm(3,2,9)*2.6*np.clip(T*5,0,1)-np.abs(fbm(7,4,19))*34*np.clip(T*1.5-.35,0,1)+peak(cx-1,cy+3,170,420,1.1)+peak(cx+17,cy+13,95,300,1.1),z); k=M[inside].max(); M=np.where(inside&(M>2500),2500+(M-2500)*(PEAK-2500)/(k-2500),M)
print('summit',k,'->',M.max(),np.unravel_index(M.argmax(),M.shape),'lost rock km3',np.clip(M-z,0,None)[inside].sum()*4e-7)
ring=np.exp(-((distance_transform_edt(inside)+distance_transform_edt(~inside))/7.)**2); M=M*(1-ring)+gaussian_filter(M,5)*ring
# floor without Wizard Island, the central platform and Merriam Cone
lb,n=label(lake|((z<2200)&(r<4200))); body=lb==lb[int(cy),int(cx)]; d=distance_transform_edt(lake|((np.hypot(xx-482.7,yy-683.1)<62)&(z>1870)))*20
young=(np.hypot(xx-505,yy-690)<150)|(np.hypot(xx-680,yy-552)<62)|(np.hypot(xx-600,yy-700)<75)
E=np.linspace(0,d.max(),46); q0=[np.percentile(z[(d>=E[i])&(d<E[i+1])&lake&~young] if ((d>=E[i])&(d<E[i+1])&lake&~young).sum()>40 else [np.nan],50) for i in range(45)]
q0=np.array(q0); c=(E[1:]+E[:-1])/2; ok=~np.isnan(q0); bowl=np.interp(d,c[ok],np.minimum.accumulate(q0[ok])); wy=gaussian_filter(young.astype(float),9)
z0=np.where(d>0,np.minimum(z,bowl+gaussian_filter(rng.normal(0,1,(N,N)),6)*60*1),z); z0=gaussian_filter(z0,5)+fbm(16,5,31)*16*(d>150); Z0=z*(1-wy)+z0*wy; Z0=np.minimum(z,Z0); print('young rock km3',(z-Z0).sum()*4e-7)
tex=np.stack([z,M,Z0,gaussian_filter((lake|((np.hypot(xx-482.7,yy-683.1)<62))).astype(float),1.2)*1.0],-1).astype('<f4'); tex[...,:3]-=1880.5; tex.tofile('h.f32')
def hs(H): gy,gx=np.gradient(H*1.5,20); n=np.stack([-gx,np.ones_like(H),-gy],-1); n/=np.linalg.norm(n,axis=-1,keepdims=True); L=np.array([-.62,.6,-.5]); L/=np.linalg.norm(L); return np.clip((n@L),0,1)
Image.fromarray((np.hstack([hs(z),hs(M),hs(Z0)])*255).astype('u1')[330:1000]).save('bake.jpg')
