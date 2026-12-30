# The Tuolumne watershed clip: the county as a block of real terrain, its creeks, then every big fire since 1950.
# Data: USGS elevation, stream network and CAL FIRE perimeters from blotter's creek-data branch (get_firemaps.py, get_widestreams.py).
import os, math, numpy as np, geopandas as gpd, rasterio, numba as nb
from rasterio import features
from rasterio.transform import from_origin
from rasterio.warp import reproject, Resampling
from scipy.ndimage import gaussian_filter, zoom
from shapely.ops import substring
from pyproj import Transformer
from PIL import Image, ImageDraw, ImageFont, ImageFilter
E='/home/claude/creek-data/out/'; CRS='EPSG:3310'; CELL=30.
FD='/home/claude/30daymapchallenge/2026/toolkit/fonts/'
c3=gpd.read_file(E+'tuo_county.gpkg').to_crs(CRS).geometry.union_all(); b=c3.bounds
X0,Y1=b[0]-900,b[3]+900; GW=int((b[2]-b[0]+1800)/CELL); GH=int((b[3]-b[1]+1800)/CELL); TG=from_origin(X0,Y1,CELL,CELL)
D=rasterio.open(E+'tuo_dem40.tif'); Zg=np.full((GH,GW),np.nan,'float32')
reproject(D.read(1).astype('float32'),Zg,src_transform=D.transform,src_crs=D.crs,dst_transform=TG,dst_crs=CRS,resampling=Resampling.cubic_spline,src_nodata=-32768,dst_nodata=np.nan); Zg=np.nan_to_num(Zg,nan=0.)
IN=features.rasterize([(c3,1)],(GH,GW),transform=TG,dtype='uint8')
# light: a low sun from the northwest, some sky, and shaded canyons
gy,gx=np.gradient(gaussian_filter(Zg,.8)*2.0,CELL); nx,ny_,nz=-gx,gy,np.ones_like(Zg); nn=np.sqrt(nx*nx+ny_*ny_+1);
def light(az,alt): a,e=math.radians(az),math.radians(alt); return np.clip((nx*math.sin(a)*math.cos(e)+ny_*math.cos(a)*math.cos(e)+math.sin(e))/nn,0,1)
rel=Zg-gaussian_filter(Zg,45); ao=np.clip(1+rel/900,.62,1.12)
HS=((.95*light(300,34)+.30*light(200,60)+.18)*ao).astype('float32')
# ground colour by height: gold foothills, dark conifers, pale granite
stops=[(0,'#b89a5c'),(500,'#a88f55'),(900,'#6f7a47'),(1300,'#4d6443'),(2100,'#4f6248'),(2600,'#7f8276'),(3000,'#a8a49b'),(3500,'#cfccc6'),(4100,'#eceae6')]
hx=lambda s: np.array([int(s[i:i+2],16) for i in (1,3,5)])/255.
rng=np.random.default_rng(7); nzf=gaussian_filter(rng.standard_normal((GH//4+2,GW//4+2)),2.2); nzf=zoom(nzf/nzf.std(),4,order=1)[:GH,:GW]
zz=Zg+nzf*70; COL=np.stack([np.interp(zz,[s[0] for s in stops],[hx(s[1])[i] for s in stops]) for i in range(3)],-1).astype('float32')
# streams: each piece knows how far the water has come from its highest headwater
SW=gpd.read_file(E+'tuo_streams_wide.gpkg').to_crs(CRS); nb150=c3.buffer(150); il=SW.intersection(c3).length; nl=SW.intersection(nb150).length; SW['keep']=(il>=.5*SW.length)|(nl>=.9*SW.length)
g0={int(c):g for c,g in zip(SW['cat'],SW.geometry)}; dn={int(c):int(d) for c,d in zip(SW['cat'],SW['down'])}; up={}
for c,d in dn.items(): up.setdefault(d,[]).append(c)
def flip(c):   # make every line run downstream
    g=g0[c]; d=dn.get(c);
    if d in g0:
        t=g0[d]; from shapely.geometry import Point
        return g if t.distance(Point(g.coords[-1]))<=t.distance(Point(g.coords[0])) else g.reverse()
    zc=lambda p: Zg[int(np.clip((Y1-p[1])/CELL,0,GH-1)),int(np.clip((p[0]-X0)/CELL,0,GW-1))]
    return g if zc(g.coords[-1])<=zc(g.coords[0]) else g.reverse()
g0={c:flip(c) for c in list(g0)}; import sys; sys.setrecursionlimit(20000); DU={}
def du(c):
    if c not in DU: DU[c]=max([du(u)+g0[u].length for u in up.get(c,[]) if u in g0],default=0.)
    return DU[c]
F3=gpd.read_file(E+'tuo_fires_0.gpkg').to_crs(CRS); F3=F3[(F3.year>=1950)&(F3.GIS_ACRES>1000)].copy()
def klass(g):
    a=min([2026-y for y,f in zip(F3.year,F3.geometry) if f.intersects(g)],default=None); return 0 if a is None else 3 if a<=2 else 2 if a<=15 else 1
WID={1:105.,2:165.,3:250.,4:380.,5:600.}; pt,pc,po=[],[],[]; enter=[]
for c,o,k in sorted(zip(SW['cat'],SW['order'],SW['keep']),key=lambda r:r[1]):
    c=int(c); g=g0[c]; s=du(c);
    if k: enter.append(s)
    if not (k or o==5): continue
    q=klass(g.intersection(nb150)) if k else 0; n=max(1,int(g.length/250)); L=g.length
    for i in range(n):
        p=substring(g,max(0,L*i/n-20),L*(i+1)/n); h=p.buffer(WID[o]/2)
        pt.append((h,s+L*(i+.5)/n+1)); po.append((h,int(o))); pc.append((h,q+1))
RT=features.rasterize(pt,(GH,GW),transform=TG,fill=0,dtype='float32'); RO=features.rasterize(po,(GH,GW),transform=TG,fill=0,dtype='uint8'); RC=features.rasterize(pc,(GH,GW),transform=TG,fill=0,dtype='uint8'); enter=np.sort(np.array(enter)); TMAX=float(RT.max())
W3=gpd.read_file(E+'tuo_water.gpkg').to_crs(CRS); LK=W3[W3.FULLNAME.fillna('').str.contains('Res|Lk|Lake|Melones')&(W3.km2>.7)]; LA=features.rasterize([(g,1) for g in LK.geometry],(GH,GW),transform=TG,dtype='uint8')
# fires: up to five different years for every patch of ground
FY=np.zeros((5,GH,GW),'uint8'); cnt=np.zeros((GH,GW),'uint8'); yrs=sorted(F3.year.unique()); share=[]
for y in yrs:
    m=features.rasterize([(F3[F3.year==y].geometry.union_all(),1)],(GH,GW),transform=TG,dtype='uint8').astype(bool)
    for k in range(5): t=m&(cnt==k); FY[k][t]=y-1949
    cnt[m]=np.minimum(cnt[m]+1,5); share.append(float((cnt[IN>0]>0).mean()*100))
print('grid',GH,GW,'segments',len(enter),'longest run km',round(TMAX/1000),'burned %.1f'%share[-1],'fires',len(F3))
NOI=np.clip((nzf-nzf.min())/(nzf.max()-nzf.min()),0,1).astype('float32'); NOI=(np.argsort(np.argsort(NOI[::8,::8].ravel())).reshape(NOI[::8,::8].shape)/NOI[::8,::8].size); NOI=zoom(NOI,8,order=1)[:GH,:GW]; NOI=np.pad(NOI,((0,GH-NOI.shape[0]),(0,GW-NOI.shape[1])),mode='edge').astype('float32')
RCOL=np.array([[0,0,0],[.62,.84,1.],[.50,.78,1.],[.38,.71,1.],[.27,.63,1.],[.20,.55,1.]],'float32'); CCOL=np.array([[0,0,0],[.30,.42,.55],[.98,.78,.22],[1.,.47,.10],[1.,.10,.12]],'float32'); SCAR=np.array([[0,0,0],[.60,.29,.13],[.86,.40,.12],[1.,.60,.16],[1.,.86,.45],[1.,.95,.7]],'float32')
@nb.njit(parallel=True,fastmath=True,cache=False)
def render(W,H,px,az,pitch,cx,cy,sy0,exag,T,riv,yr,dusk,scar,crk,out,emi):
    sp,cp=math.sin(pitch),math.cos(pitch); fx,fy=math.sin(az),math.cos(az); rx,ry=fy,-fx; st=px/sp*.8; NV=int(2*95000/st); zb=-1500.
    for i in nb.prange(W):
        u=(i+.5-W/2)*px; ym=-1e9; was=False; v=-95000.
        for j in range(NV):
            v+=st; x=cx+rx*u+fx*v; y=cy+ry*u+fy*v; gx_=(x-X0)/CELL-.5; gy_=(Y1-y)/CELL-.5; a=int(gx_); c=int(gy_)
            if a<1 or c<1 or a>=GW-2 or c>=GH-2 or IN[c,a]==0: was=False; continue
            dx,dy=gx_-a,gy_-c; z=(Zg[c,a]*(1-dx)+Zg[c,a+1]*dx)*(1-dy)+(Zg[c+1,a]*(1-dx)+Zg[c+1,a+1]*dx)*dy
            top=(v*sp+z*exag*cp)/px+sy0
            if not was:
                bot=(v*sp+zb*exag*cp)/px+sy0; was=True; lo=max(int(math.ceil(max(bot,ym))),0); hi=min(int(top),H-1)
                for r in range(lo,hi+1):
                    f=(r-bot)/max(top-bot,1.); s=.10+.20*f+.02*math.sin(f*34.); out[H-1-r,i,0]=s*1.05; out[H-1-r,i,1]=s*.92; out[H-1-r,i,2]=s*.86; emi[H-1-r,i,0]=0; emi[H-1-r,i,1]=0; emi[H-1-r,i,2]=0
                if top>ym: ym=top
                continue
            if top<=ym: continue
            lo=max(int(math.ceil(ym)),0); hi=min(int(top),H-1); ym=top
            if hi<lo: continue
            hs=(HS[c,a]*(1-dx)+HS[c,a+1]*dx)*(1-dy)+(HS[c+1,a]*(1-dx)+HS[c+1,a+1]*dx)*dy
            r_,g_,b_=COL[c,a,0],COL[c,a,1],COL[c,a,2]; e0=e1=e2=0.
            # burned ground
            if yr>0:
                n=0; fl=0.; no=NOI[c,a]*.9
                for k in range(5):
                    q=FY[k,c,a]
                    if q==0: break
                    d=yr-q-no
                    if d>0:
                        n+=1; h=math.exp(-d/1.5)
                        if h>fl: fl=h
                if n>0:
                    w=.80*scar; r_=r_*(1-w)+SCAR[n,0]*w; g_=g_*(1-w)+SCAR[n,1]*w; b_=b_*(1-w)+SCAR[n,2]*w; e0=SCAR[n,0]*.10*scar; e1=SCAR[n,1]*.08*scar
                    tw=(.50+.65*NOI[(c*3)%GH,(a*3)%GW])*(.45+.85*hs); r_=r_*(1-.45*fl)+.45*fl; g_=g_*(1-.55*fl)+.16*fl; b_=b_*(1-.7*fl)+.03*fl; e0+=.62*fl*tw; e1+=.27*fl*fl*tw; e2+=.05*fl*fl*fl*tw
            sh=hs*(1.12-.52*dusk); r_*=sh*(1-.16*dusk); g_*=sh*(1-.08*dusk); b_*=sh*(1+.22*dusk)
            if LA[c,a]: r_,g_,b_=.10,.24,.40; e0*=.2; e1*=.2; e2*=.2
            o=RO[c,a]
            if o>0 and RT[c,a]<=T:
                fr=math.exp(-(T-RT[c,a])/5000.)*(1. if riv>.99 else 0.); w=min(1.,(.45+.12*o)*riv+.35*fr); qq=RC[c,a]
                lr,lg,lb=RCOL[o,0],RCOL[o,1],RCOL[o,2]
                r_=r_*(1-w)+lr*w; g_=g_*(1-w)+lg*w; b_=b_*(1-w)+lb*w; e0+=.10*w*lr+.5*fr; e1+=.16*w*lg+.6*fr; e2+=.24*w*lb+.7*fr
                if crk>0 and qq>0:
                    w=crk*(.95 if qq>1 else .35); r_=r_*(1-w)+CCOL[qq,0]*w; g_=g_*(1-w)+CCOL[qq,1]*w; b_=b_*(1-w)+CCOL[qq,2]*w
                    if qq>1: e0=.16*w*CCOL[qq,0]; e1=.16*w*CCOL[qq,1]; e2=.16*w*CCOL[qq,2]
            for r in range(lo,hi+1):
                out[H-1-r,i,0]=r_; out[H-1-r,i,1]=g_; out[H-1-r,i,2]=b_; emi[H-1-r,i,0]=e0; emi[H-1-r,i,1]=e1; emi[H-1-r,i,2]=e2
def box(a,s): h,w=a.shape[:2]; return a.reshape(h//s,s,w//s,s,-1).mean((1,3))
OW,OH,SS=1080,1350,2
yyb,xxb=np.mgrid[0:OH,0:OW]; rr=np.hypot((xxb-540)/900,(yyb-600)/900); t_=np.clip(rr,0,1)[...,None]; BG=(np.array([.150,.185,.255])*(1-t_)+np.array([.045,.058,.090])*t_).astype('float32')
CX,CY=(b[0]+b[2])/2,(b[1]+b[3])/2; TL=Transformer.from_crs(4326,CRS,always_xy=True)
def cam(az,pitch,km,cx,cy,sy): return dict(az=math.radians(az),pitch=math.radians(pitch),px=km*1000/OW,cx=cx,cy=cy,sy=sy)
EX=2.0
def project(cm,lon,lat,lift=0):
    x,y=TL.transform(lon,lat); z=Zg[int((Y1-y)/CELL),int((x-X0)/CELL)]+lift; dx,dy=x-cm['cx'],y-cm['cy']; fx,fy=math.sin(cm['az']),math.cos(cm['az']); u=dx*fy-dy*fx; v=dx*fx+dy*fy
    return OW/2+u/cm['px'], OH-(cm['sy']+(v*math.sin(cm['pitch'])+z*EX*math.cos(cm['pitch']))/cm['px'])
def scene(cm,T=1e12,riv=1.,yr=0.,dusk=0.,scar=1.,crk=0.):
    W,H=OW*SS,OH*SS; out=np.full((H,W,3),-1.,'float32'); emi=np.zeros((H,W,3),'float32')
    render(W,H,cm['px']/SS,cm['az'],cm['pitch'],cm['cx'],cm['cy'],cm['sy']*SS,EX,T,riv,yr,dusk,scar,crk,out,emi)
    m=(out[...,:1]>=0).astype('float32'); a=box(m,SS); c=box(np.where(m>0,out,0),SS); e=box(emi,SS); img=c+BG*(1-a)
    s=e[::3,::3]; gl=gaussian_filter(s,(3,3,0))*.75+gaussian_filter(s,(11,11,0))*.65; gl=np.stack([np.asarray(Image.fromarray(gl[...,k]).resize((OW,OH),Image.BILINEAR)) for k in range(3)],-1)
    lum=(img*np.array([.3,.59,.11],'float32')).sum(-1,keepdims=True); img=np.clip(lum+(img-lum)*1.22,0,1); img=img+ (img-.42)*.16*a; img=np.clip(img,0,1)
    g_=np.clip(e*.8+gl,0,.96); img=1-(1-img)*(1-g_); return (img*255).astype('uint8')

_ii=np.argwhere(IN[::12,::12]>0); PX=np.stack([X0+(_ii[:,1]*12+.5)*CELL,Y1-(_ii[:,0]*12+.5)*CELL,Zg[::12,::12][_ii[:,0],_ii[:,1]]],1)
def fit(az,pitch,width=.90,mid=620,zoom_=1.):   # the whole county in the frame, centered on row `mid`
    a,p=math.radians(az),math.radians(pitch); fx,fy=math.sin(a),math.cos(a); u=PX[:,0]*fy-PX[:,1]*fx; v=PX[:,0]*fx+PX[:,1]*fy; um=(u.max()+u.min())/2; km=(u.max()-u.min())/1000/width/zoom_
    y=v*math.sin(p)+PX[:,2]*EX*math.cos(p); vm=(y.max()+y.min())/2/math.sin(p); cx=um*fy+vm*fx; cy=-um*fx+vm*fy; return cam(az,pitch,km,cx,cy,OH-mid)
