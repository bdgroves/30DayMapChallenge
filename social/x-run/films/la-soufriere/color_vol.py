import numpy as np, cv2, rasterio, json, sys
from scipy import ndimage as ndi
O='site/vol/'; P=['before','ash','y2022','y2023','y2024','y2025','y2026']
h=np.load('h2.npy'); H10=cv2.resize(h,(1300,1100),interpolation=cv2.INTER_AREA); gy,gx=np.gradient(cv2.GaussianBlur(H10,(0,0),1),10); k=1/np.sqrt(1+gx*gx+gy*gy)
def cosi(az,el): a,e=np.radians(az),np.radians(el); return np.clip((-gx*np.sin(a)*np.cos(e)+gy*np.cos(a)*np.cos(e)+np.sin(e))*k,.02,1)
land=H10>1.5; core=ndi.binary_erosion(H10>4,iterations=2); iy=ndi.distance_transform_edt(~core,return_distances=False,return_indices=True)
def grade(a):
    r=a/10000.; dark=np.array([.006,.012,.010])[:,None,None]; L=np.clip((r-dark)/.27,0,1.4)**.60; g=L.mean(0); L=g+(L-g)*1.06; L*=np.array([1.03,.97,.93])[:,None,None]; L[2]=np.minimum(L[2],np.maximum(L[0],L[1])*.96); return np.clip(L,0,1)
raw={}; cnt={}
for p in P:
    try: d=rasterio.open(f'sat/s2_{p}.tif').read().astype('f4')[:,:1100]
    except Exception as e: print('missing',p,e); continue
    raw[p]=d[:4]; cnt[p]=d[4]
sm=lambda q,lo,hi:(lambda t:t*t*(3-2*t))(np.clip((q-lo)/(hi-lo),0,1))
post=['ash','y2022','y2023','y2024','y2025','y2026']; W={}; W1={}
for p in raw:
    r=raw[p]; cloud=((r[2]>1250)&(r[2]>r[0]*.80))|((r[2]>2100)); empty=(cnt[p]<1)|(r[:3].min(0)<30)
    w=sm(cnt[p],.5,5)*(~ndi.binary_dilation(cloud,iterations=3))*(~ndi.binary_dilation(empty,iterations=1)); W[p]=w.astype('f4'); W1[p]=((cnt[p]>=1)&~ndi.binary_dilation(cloud,iterations=2)&~ndi.binary_dilation(empty,iterations=1)).astype('f4')
# tie each year to the same overall brightness on ground that never changed (low forest)
stable=(H10>40)&(H10<330)&land; ref=np.stack([np.median(raw['y2026'][b][stable&(W['y2026']>.8)]) for b in range(4)])
for p in raw:
    m=stable&(W[p]>.8); raw[p]=raw[p]*(ref/np.array([np.median(raw[p][b][m]) for b in range(4)]))[:,None,None]
med=np.nanmedian(np.stack([np.where(W[p]>.6,ndi.gaussian_filter(raw[p][:3].mean(0),2),np.nan) for p in post]),0); med=np.where(np.isfinite(med),med,np.nanmedian(med))
for p in post: g_=sm(ndi.gaussian_filter(raw[p][:3].mean(0),2)/med,.62,.80); W[p]*=g_; W1[p]*=np.where(cnt[p]<6,g_,1)      # cloud shadows
have=['before','ash','y2023','y2024','y2025','y2026']; order=dict(ash=['ash','y2022','y2023','y2024'],y2023=['y2023','y2022','y2024','y2025','y2026','ash'],y2024=['y2024','y2023','y2025','y2022','y2026','ash'],y2025=['y2025','y2026','y2024','y2023','y2022','ash'],y2026=['y2026','y2025','y2024','y2023','y2022','ash'],before=['before'])
for n,p in enumerate(have):
    left=np.ones(land.shape,'f4'); a=np.zeros((4,)+land.shape,'f4'); share=[]
    for q in order[p]:
        w=np.clip(ndi.gaussian_filter(W[q],1.6)*(W[q]>0),0,1)*left; a+=raw[q]*w; left=left-w; share.append((q,round(float(w[land].mean()),3)))
    for q in order[p]:
        w=np.clip(ndi.gaussian_filter(W1[q],1.2)*(W1[q]>0),0,1)*left; a+=raw[q]*w; left=left-w
    gap=left>.35; done=np.maximum(1-left,1e-3); a=a/done; jy=ndi.distance_transform_edt(gap,return_distances=False,return_indices=True); soft_=np.stack([ndi.gaussian_filter(b_[jy[0],jy[1]],3) for b_ in a]); g2=ndi.gaussian_filter(gap.astype('f4'),1.5); a=np.where(ndi.binary_dilation(gap,iterations=1),soft_,a); a=a*(1-g2)+soft_*g2
    gap=gap&land; print(p,share,'nothing clear',round(float(gap[land].mean()),4))
    lum=a[:3].mean(0); best=(9,);
    for az in range(80,190,10):
        ci=cosi(az,55); m=core&~gap; s=np.polyfit(ci[m],lum[m],1); r=np.corrcoef(ci[m],lum[m])[0,1]
        if r>-best[0] or best[0]==9: best=(-r,az,s)
    r,az,s=-best[0],best[1],best[2]; ci=cosi(az,55); fit=np.maximum(s[0]*ci+s[1],s[1]*.5+50); corr=np.clip((fit[core].mean()/fit),.6,2.2)**.75
    print('   sunlight baked in: az',az,'r',round(float(r),2)); a=a*corr
    a=a[:,iy[0],iy[1]]*(~core)+a*core
    L=grade(a[:3]); im=cv2.resize(L.transpose(1,2,0),(2600,2200),interpolation=cv2.INTER_CUBIC); bl=cv2.GaussianBlur(im,(0,0),2.4); im=np.clip(im+(im-bl)*.6,0,1)
    cv2.imwrite(O+f'vol-{p}.jpg',(im[...,::-1]*255).astype('u1'),[1,91]); cv2.imwrite(f'c-{p}.jpg',(cv2.resize(im,(650,550),interpolation=cv2.INTER_AREA)[...,::-1]*255).astype('u1'))
v=json.load(open(O+'vol.json')); v['periods']=have; json.dump(v,open(O+'vol.json','w')); print(have)
S=[cv2.putText(cv2.imread(f'c-{p}.jpg'),p,(10,30),0,1,(255,255,255),2) for p in have]
while len(S)%4: S.append(np.zeros_like(S[0]))
cv2.imwrite('colors.jpg',np.vstack([np.hstack(S[i:i+4]) for i in range(0,len(S),4)]))
