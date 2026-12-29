import sys; sys.path.insert(0,'/home/claude/tas')
from geo import *; from shapely import Point; import pickle,time; from shapely import wkt; from shapely.ops import linemerge; from PIL import Image,ImageDraw; from scipy import ndimage as nd; from scipy.spatial import cKDTree
Image.MAX_IMAGE_PIXELS=None
D,tr=dem('franklin2_25'); lvl,st,F,G,pt,n=pickle.load(open('/home/claude/tas/franklin.pkl','rb')); F=wkt.loads(F);G=wkt.loads(G)
X0,X1,Y0,Y1=380000,425000,5262000,5330000; EX=1.9
j0,j1=int((X0-tr.c)/25),int((X1-tr.c)/25); i0,i1=int((tr.f-Y1)/25),int((tr.f-Y0)/25); z=D[i0:i1,j0:j1].copy(); L=lvl[i0:i1,j0:j1].astype('f4'); H,W=z.shape; print(H,W,z.max())
pk=np.unravel_index(z.argmax(),z.shape); print('highest',X0+pk[1]*25,Y1-pk[0]*25)
# the ground under the planned lake follows the level that first reaches it, so the water edge is exact
yq,xq=np.mgrid[0:H,0:W]; dd0=np.hypot(X0+xq*25-pt[0],Y1-yq*25-pt[1]); hole=nd.binary_closing((L>0)&(L<=78),iterations=5)&(L==0)&(dd0>150)&(dd0<1700); L=np.where(hole,nd.maximum_filter(L*(L<=78),size=9),L); zone=(L>0)&(L<=78); zz=nd.gaussian_filter(z,.7); g=np.where(zone,np.minimum(L-1.2,72),zz); g=np.where(zone,nd.gaussian_filter(np.where(zone,g,74),.9),g); yy0,xx0=np.mgrid[0:H,0:W]; near=np.hypot(X0+xx0*25-pt[0],Y1-yy0*25-pt[1])<420; g=np.where(~zone&nd.binary_dilation(zone,iterations=5)&(g<73.5)&~near,73.5,g)
np.save('ground.npy',g.astype('f4'))
# sun low in the west
az,el=np.radians(258),np.radians(17); sx,sy=np.sin(az),np.cos(az); tan=np.tan(el)
Z=g*EX; ex=np.full(Z.shape,-1e9,'f4'); t0=time.time()
for k in np.unique(np.round(np.concatenate([np.arange(1,40),np.arange(40,400,3)])).astype(int)):
    dj=int(round(sx*k)); di=int(round(-sy*k)); S=np.full_like(Z,-1e9); 
    a=slice(max(0,-di),min(H,H-di)); b=slice(max(0,-dj),min(W,W-dj)); S[a,b]=Z[a.start+di:a.stop+di,b.start+dj:b.stop+dj]
    ex=np.maximum(ex,S-k*25*tan)
sh=1-np.clip((ex-Z)/45+.5,0,1); sh=nd.gaussian_filter(sh,.8); print('shadow',time.time()-t0,sh.mean())
ao=np.zeros_like(Z)
for s in (4,12,36): ao+=np.clip((Z-nd.gaussian_filter(Z,s))/(s*9),-1,1)
ao=np.clip(.72+ao*.2,.32,1.1)
# to 12.5 m
up=lambda a,o=1: nd.zoom(a,2,order=o,mode='nearest',grid_mode=True)
rng=np.random.default_rng(5); w=lambda s: (lambda q:(q-q.mean())/q.std())(nd.gaussian_filter(rng.normal(size=(H*2,W*2)).astype('f4'),s))
z2=up(g,3).astype('f4'); n1,n2,n3,n4=w(.8),w(2.2),w(9),w(40)
sl=np.hypot(*np.gradient(nd.gaussian_filter(z2,2),12.5)); rel=z2-nd.gaussian_filter(z2,60)
plains=np.clip((.13-nd.gaussian_filter(sl,4))/.05,0,1)*np.clip((z2-95)/50,0,1)*np.clip((760-z2)/120,0,1); plains=np.clip(plains+n3*.12+n4*.10-.05,0,1)
rock=np.clip((z2-620+n3*50)/200,0,1)*np.clip(.55+sl*1.2,0,1); rock=np.maximum(rock,np.clip((z2-900)/160,0,1))
forest=np.clip(1-plains-rock,0,1)
bump=z2+forest*(n1*1.7+n2*3.0)+rock*n2*3+plains*n2*.5
gy,gx=np.gradient(bump*EX,12.5); nrm=1/np.sqrt(1+gx*gx+gy*gy); lam=np.clip((-gx*sx+gy*sy)*np.cos(el)*nrm+np.sin(el)*nrm,0,1)
shu,aou=up(sh),up(ao)
C=lambda c:np.array(c,'f4')
fcol=C([44,62,42])[None,None]*(1+.16*n3[...,None]+.12*n2[...,None])+C([10,6,-4])*np.clip(n4,-1,1)[...,None]
pcol=C([158,132,76])[None,None]*(1+.10*n2[...,None])+C([0,14,4])*np.clip(n3,-1,1)[...,None]
rcol=C([184,174,160])[None,None]*(1+.08*n2[...,None])
alb=(fcol*forest[...,None]+pcol*plains[...,None]+rcol*rock[...,None])/np.maximum(forest+plains+rock,1e-3)[...,None]/255
sun=C([1.95,1.34,.80]); sky=C([.50,.62,.86])
col=alb*(sun*(lam*shu)[...,None]*1.62+sky*(aou*(.62+.38*nrm))[...,None]*.70)
col=col/(1+col*.28); col=np.clip(col,0,1)**(1/1.55)
# rivers, contour, level
R=osm('rivers'); segs=lambda nme:[LineString(way(e)) for e in R if e['tags'].get('name')==nme and len(e.get('geometry') or [])>1]
def longest(a): m=linemerge(a); return m if m.geom_type=='LineString' else max(m.geoms,key=lambda q:q.length)
GG=longest(segs('Gordon River')); FF=longest(segs('Franklin River'))
K=3; msk=Image.new('L',(W*2,H*2)); d=ImageDraw.Draw(msk); P=lambda q:[((x-X0)/12.5,(Y1-y)/12.5) for x,y in q.coords]
allr=[q for nme in('Gordon River','Franklin River') for q in segs(nme)]; small=[q for nme in('Olga River','Jane River','Denison River','Maxwell River','Andrew River','Collingwood River') for q in segs(nme)]
def rast(Ls,wd):
    im=Image.new('L',(W*4,H*4)); d=ImageDraw.Draw(im)
    for q in Ls: d.line([(a*2,b*2) for a,b in P(q)],fill=255,width=wd,joint='curve')
    return np.asarray(im.resize((W*2,H*2),Image.BOX),'f4')/255
riv=np.maximum(rast(allr,11),rast(small,5)*.75)
bank=nd.gaussian_filter(rast(allr,22),1.5)
col=col*(1-bank[...,None]*.25)
pts=[];s=[]
for q,sg in((FF,1),(GG,1)):
    if Point(q.coords[0]).distance(Point(*pt))<Point(q.coords[-1]).distance(Point(*pt)): q=LineString(q.coords[::-1])
    a=np.arange(0,q.length,10); pts+= [q.interpolate(v).coords[0] for v in a]; s+=list(a)
yy,xx=np.nonzero(riv>.02); dd,ii=cKDTree(np.array(pts)).query(np.c_[X0+xx*12.5,Y1-yy*12.5]); ph=np.array(s)[ii]*2*np.pi/520
sn=np.full((H*2,W*2),.5,'f4'); cs=sn.copy(); sn[yy,xx]=.5+.5*np.sin(ph); cs[yy,xx]=.5+.5*np.cos(ph)
lk=zone&(L<=70); lk=nd.binary_opening(nd.binary_closing(lk,iterations=3),iterations=3); lab,m=nd.label(lk); big=np.argmax(np.bincount(lab.ravel())[1:])+1; lk=lab==big; lk=nd.binary_fill_holes(lk)
sd=up((nd.distance_transform_edt(lk)-nd.distance_transform_edt(~lk)).astype('f4'),1); sd=nd.gaussian_filter(sd,3.2); con=np.clip(.5+sd/20,0,1)
Lm=up(np.where(zone,L,0).astype('f4'),0)
u8=lambda a:(np.clip(a,0,1)*255+.5).astype('u1')
Image.fromarray(u8(col)).save('col.jpg',quality=95,subsampling=0)
Image.fromarray(np.dstack([u8(riv),u8(con),(Lm).astype('u1')])).save('data.png'); Image.fromarray(np.dstack([u8(sn),u8(cs),u8(.5+n3*.2)])).save('flow.png')
g.astype('<f4').tofile('ground.f32'); json.dump(dict(W=W,H=H,X0=X0,Y1=Y1,EX=EX,pt=list(pt),n=[float(v) for v in n],st=st),open('meta.json','w'))
Image.fromarray(u8(col)).resize((W*2//4,H*2//4)).save('col_s.jpg',quality=88); print('done',time.time()-t0)
