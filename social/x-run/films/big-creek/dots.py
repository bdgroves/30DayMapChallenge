# the laser points from the film camera: ground first, then the trees grow in. python3 dots.py OUT a:b  (frames)
import sys, math, os, numpy as np
from PIL import Image
sys.path.insert(0,'/home/claude/creek/clip'); from path import *
os.chdir('/home/claude/creek/clip')
W,H,S=1080,1350,2; FOV=66; q=np.load('../pts.npz'); X=np.stack([q['x'],q['y'],q['z']],1).astype('f4'); hag=q['hag'].astype('f4'); cl=q['c']
ok=(hag>-1)&(hag<50); X,hag,cl=X[ok],hag[ok],cl[ok]; low=hag<.6
lo,hi=np.percentile(X[low,1],[3,95]); f=np.clip((X[:,1]-lo)/(hi-lo),0,1)**.55*2; A=np.array([[176,132,92],[236,204,156],[255,246,224]],'f4'); j=np.minimum(f.astype(int),1); col=A[j]+(A[j+1]-A[j])*(f-j)[:,None]
B=np.array([[70,104,56],[140,176,84],[222,218,146]],'f4'); g=np.clip(hag/34,0,1)*2; j=np.minimum(g.astype(int),1); cg=B[j]+(B[j+1]-B[j])*(g-j)[:,None]; col=np.where(low[:,None],col,cg); rnd=np.random.default_rng(4).random(len(X)).astype('f4')
BG=np.array([14,19,21],'f4')
def disc(r): k=int(math.ceil(r)); y,x=np.mgrid[-k:k+1,-k:k+1]; m=x*x+y*y<=r*r+.3; return y[m],x[m]
def frame(t,fov=FOV):
    c=cam(t); p=np.array(c['p'],'f4'); cy,sy,cp,sp=math.cos(c['yaw']),math.sin(c['yaw']),math.cos(c['pitch']),math.sin(c['pitch'])
    F=np.array([sy*cp,sp,-cy*cp],'f4'); R=np.array([cy,0,sy],'f4'); U=np.cross(R,F)
    grow=ss(2.3,5.2,t)*52; keep=low|(hag<grow*(.75+.5*rnd)); V=X[keep]-p; C=col[keep]; z=V@F; m=z>.35; V,C,z=V[m],C[m],z[m]; ax=(V+p)[:,0]*.86-(V+p)[:,2]*.5; k=1/math.tan(math.radians(fov/2)); w,h=W*S,H*S
    u=(1+V@R/z*k/(W/H))*w/2; v=(1-V@U/z*k)*h/2; m=(u>-20)&(u<w+20)&(v>-20)&(v<h+20); u,v,z,C,ax=u[m],v[m],z[m],C[m],ax[m]
    # the survey line passing over: a bright band with a glow behind it
    b=ax-(18+48*t); glow=np.where(b>0,np.exp(-(b/1.3)**2),np.exp(b/15))*(1-ss(2.6,3.6,t)); C=C+(np.array([255,250,236],'f4')-C)*(.85*glow)[:,None]
    rad=(1+.55*glow)*np.clip(.074/z*k*h/2,1.12*S,12*S*.5); fog=np.exp(-np.maximum(z-30,0)/170)[:,None]; C=BG+(C-BG)*fog
    o=np.argsort(-z); u,v,C,rad=u[o],v[o],C[o],rad[o]; im=np.empty((h,w,3),'f4'); im[:]=BG; ui,vi=u.astype(int),v.astype(int)
    # far to near in slices, each slice with one dot size
    n=len(o); cut=np.linspace(0,n,28).astype(int) if n else [0,0]
    for a,b in zip(cut[:-1],cut[1:]):
        for rr in np.unique(np.round(rad[a:b]*2)/2):
            s=np.nonzero(np.round(rad[a:b]*2)/2==rr)[0]+a; dy,dx=disc(rr)
            for yy,xx in zip(dy,dx): Y,Xx=vi[s]+yy,ui[s]+xx; g2=(Y>=0)&(Y<h)&(Xx>=0)&(Xx<w); im[Y[g2],Xx[g2]]=C[s][g2]
    im=im.reshape(H,S,W,S,3).mean((1,3)); return np.clip(im,0,255).astype('u1')
if __name__=='__main__':
    out,r=sys.argv[1],sys.argv[2]; os.makedirs(out,exist_ok=True); fr=[int(x) for x in r.split(',')] if ',' in r else range(*map(int,r.split(':')))
    for i in fr:
        fn=f'{out}/{i:04d}.jpg'
        if not os.path.exists(fn): Image.fromarray(frame(i/FPS)).save(fn,quality=94)
