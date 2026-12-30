# the clip's clock, camera and titles
exec(open('/home/claude/tw-clip/scene.py').read())
FPS=30; DUR=29.0; N=int(FPS*DUR); ease=lambda t: float(np.clip(t,0,1))**2*(3-2*float(np.clip(t,0,1))); ramp=lambda t,a,b: ease((t-a)/(b-a))
PF=lambda s: ImageFont.truetype(FD+'PlayfairDisplay-Black.ttf',s); MF=lambda s: ImageFont.truetype(FD+'DMMono-Regular.ttf',s); MM=lambda s: ImageFont.truetype(FD+'DMMono-Medium.ttf',s)
RIM0,RIM1=15.55,17.55      # the clock rests on 2013
def year(t):               # 1950 at 8.2 s, 2013 at RIM0, rests, then on to the end of 2026 at 19.2 s
    return float(np.interp(t,[8.2,RIM0,RIM1,19.2],[1950.,2013.95,2014.0,2026.99])) if t>=8.2 else 0.
def flow(t): return TMAX*float(np.clip((t+.35)/6.6,0,1))**1.55
def state(t):
    y=year(t); return dict(T=flow(t) if t<6.5 else 1e12,riv=1-.72*ramp(t,7.0,8.4)+.62*ramp(t,21.6,22.8),yr=max(0.,y-1949+.0) if y else 0.,dusk=ramp(t,6.8,8.4)*(1-.15*ramp(t,21.6,23.)),scar=1-.62*ramp(t,21.6,23.),crk=ramp(t,21.8,23.6))
def camera(t):
    k=min(1.,t/27.5); return fit(-11+20*ease(k),56-3*ease(k),width=.915,mid=640)   # north stays at the top; the turn comes to rest before the end
CAPS=[(0.15,6.7,['The county I','grew up in'],['Tuolumne County, California','Its creeks, running downhill']),
      (7.2,15.3,['Now the fires','since 1950'],['Every one over 1,000 acres,','from CAL FIRE records']),
      (15.6,18.0,['2013: the Rim Fire'],['256,176 acres, the biggest fire','on record here']),
      (18.7,21.5,['31% has burned','at least once'],['The brighter the ground,','the more different years it burned']),
      (22.0,99,['More than a third of','the creeks cross it'],['Red and orange: since 2011. Yellow: earlier','brooksgroves.com'])]
def over(t,cm):
    im=Image.new('RGBA',(OW,OH),(0,0,0,0)); d=ImageDraw.Draw(im)
    for a,z,big,small in CAPS:
        f=min(ramp(t,a,a+.45),1-ramp(t,z-.4,z)); 
        if f<=0: continue
        L=Image.new('RGBA',(OW,OH),(0,0,0,0)); q=ImageDraw.Draw(L); y=OH-92-46*len(small)-88*len(big); sh=Image.new('RGBA',(OW,OH),(0,0,0,0)); w=ImageDraw.Draw(sh)
        for pen,col in ((w,(4,8,16,235)),(q,(255,255,255,255))):
            yy=y
            for l in big: pen.text((62,yy),l,font=PF(80),fill=col); yy+=88
            yy+=16
            for l in small: pen.text((64,yy),l,font=MM(33),fill=col if pen is w else (232,238,246,255)); yy+=46
        sh=sh.filter(ImageFilter.GaussianBlur(9)); L=Image.alpha_composite(Image.alpha_composite(sh,sh),L); L.putalpha(L.getchannel('A').point(lambda v: int(v*f))); im=Image.alpha_composite(im,L)
    d=ImageDraw.Draw(im)
    def tag(txt,lon,lat,f,up_=70):
        if f<=0: return
        x,y=project(cm,lon,lat); w=d.textlength(txt,font=MF(29)); a=int(255*f); xx=min(max(x-w/2,30),OW-30-w); d.line([(x,y),(x,y-up_+18)],fill=(255,255,255,a),width=3); d.ellipse([x-6,y-6,x+6,y+6],fill=(255,255,255,a)); d.rounded_rectangle([xx-14,y-up_-28,xx+w+14,y-up_+18],6,fill=(12,18,30,int(215*f))); d.text((xx,y-up_-25),txt,font=MF(29),fill=(255,255,255,a))
    f=min(ramp(t,1.6,2.1),1-ramp(t,6.2,6.7)); tag('Groveland',-120.2416,37.832,f,80); tag('Hetch Hetchy',-119.735,37.955,f,95); tag('Sonora',-120.3828,37.9817,f,80)
    def card(big,small,f,wd=330):
        if f<=0: return
        a=int(255*f); x0,y0=48,48; d.rounded_rectangle([x0,y0,x0+wd,y0+196],10,fill=(12,18,30,int(205*f))); d.text((x0+26,y0+6),big,font=PF(92),fill=(255,255,255,a)); d.text((x0+28,y0+136),small,font=MF(31),fill=(232,238,246,a))
    card(f'{int(np.searchsorted(enter,flow(t),side="right")) if t<6.4 else len(enter):,}','stream segments',min(ramp(t,.1,.5),1-ramp(t,6.6,7.1)),350)
    y=year(t) or 1950.; k=[i for i,q in enumerate(yrs) if q+.45<=y]; pct=share[k[-1]] if k else 0.
    card(str(min(int(y),2026)),f'{pct:.0f}% burned',min(ramp(t,7.4,7.9),1-ramp(t,21.4,21.9)))
    card('447','of 1,189 segments',ramp(t,22.2,22.7),380)
    ax_,ay=OW-92,140; an=-math.degrees(cm['az']); A=Image.new('RGBA',(160,160),(0,0,0,0)); q=ImageDraw.Draw(A); q.polygon([(80,30),(98,92),(80,80),(62,92)],fill=(255,255,255,225)); A=A.rotate(-an,resample=Image.BICUBIC,center=(80,80)); im.alpha_composite(A,(ax_-80,ay-80)); d=ImageDraw.Draw(im); th=math.radians(an); d.text((ax_+math.sin(th)*78,ay-math.cos(th)*78),'N',font=PF(38),fill=(255,255,255,235),anchor='mm')
    d.text((OW-38,OH-26),'© Brooks Groves',font=MF(21),fill=(255,255,255,165),anchor='rs'); return im
_g=np.clip((np.arange(OH)-860)/420,0,1)[:,None,None]**1.3*.80
def frame(t):
    cm=camera(t); a=scene(cm,**state(t)).astype('float32'); a=a*(1-_g)+np.array([9,13,22],'float32')*_g
    o=np.asarray(Image.alpha_composite(Image.fromarray(a.astype('uint8')).convert('RGBA'),over(t,cm)).convert('RGB')); f=1-ramp(t,DUR-1.1,DUR-.1); return o if f>=1 else (o*f).astype('uint8')
