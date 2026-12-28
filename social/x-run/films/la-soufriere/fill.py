import re
s=open('color_vol.py').read()
a=s.index("have=[p for p in P if p in raw]"); b=s.index("    lum=a[:3].mean(0); best=(9,);")
s=s[:a]+'''sm=lambda q,lo,hi:(lambda t:t*t*(3-2*t))(np.clip((q-lo)/(hi-lo),0,1))
post=['ash','y2022','y2023','y2024','y2025','y2026']; W={}
for p in raw:
    r=raw[p]; cloud=((r[2]>1250)&(r[2]>r[0]*.80))|((r[2]>2100)); empty=(cnt[p]<1)|(r[:3].min(0)<30)
    w=sm(cnt[p],.5,5)*(~ndi.binary_dilation(cloud,iterations=3))*(~ndi.binary_dilation(empty,iterations=1)); W[p]=w.astype('f4')
# tie each year to the same overall brightness on ground that never changed (low forest)
stable=(H10>40)&(H10<330)&land; ref=np.stack([np.median(raw['y2026'][b][stable&(W['y2026']>.8)]) for b in range(4)])
for p in raw:
    m=stable&(W[p]>.8); raw[p]=raw[p]*(ref/np.array([np.median(raw[p][b][m]) for b in range(4)]))[:,None,None]
med=np.nanmedian(np.stack([np.where(W[p]>.6,ndi.gaussian_filter(raw[p][:3].mean(0),2),np.nan) for p in post]),0); med=np.where(np.isfinite(med),med,np.nanmedian(med))
for p in post: W[p]*=sm(ndi.gaussian_filter(raw[p][:3].mean(0),2)/med,.62,.80)      # cloud shadows
have=['before','ash','y2023','y2024','y2025','y2026']; order=dict(ash=['ash','y2022','y2023','y2024'],y2023=['y2023','y2022','y2024','y2025','y2026','ash'],y2024=['y2024','y2023','y2025','y2022','y2026','ash'],y2025=['y2025','y2026','y2024','y2023','y2022','ash'],y2026=['y2026','y2025','y2024','y2023','y2022','ash'],before=['before'])
for n,p in enumerate(have):
    left=np.ones(land.shape,'f4'); a=np.zeros((4,)+land.shape,'f4'); share=[]
    for q in order[p]:
        w=np.clip(ndi.gaussian_filter(W[q],1.6)*(W[q]>0),0,1)*left; a+=raw[q]*w; left=left-w; share.append((q,round(float(w[land].mean()),3)))
    gap=left>.35; done=np.maximum(1-left,1e-3); a=a/done; jy=ndi.distance_transform_edt(gap,return_distances=False,return_indices=True); soft_=np.stack([ndi.gaussian_filter(b_[jy[0],jy[1]],3) for b_ in a]); g2=ndi.gaussian_filter(gap.astype('f4'),1.5); a=a*(1-g2)+soft_*g2
    gap=gap&land; print(p,share,'nothing clear',round(float(gap[land].mean()),4))
'''+s[b:]
s=s.replace("az,s=-best[0],best[1],best[2]","az,s=-best[0],best[1],best[2]")
open('color_vol.py','w').write(s)
