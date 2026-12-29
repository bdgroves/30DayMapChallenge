
from PIL import Image, ImageDraw, ImageFont
F="/usr/share/fonts/truetype/google-fonts/ofl/roboto/Roboto[wdth,wght].ttf"
def font(size,wght):
    f=ImageFont.truetype(F,size); ax=f.get_variation_axes()
    f.set_variation_by_axes([wght if b"eight" in (a["name"] if isinstance(a["name"],bytes) else a["name"].encode()) else 100 for a in ax]); return f
BG=(16,20,27)
def base():
    im=Image.new("RGB",(1080,1080),BG); d=ImageDraw.Draw(im)
    d.text((56,40),"Crotoxin",font=font(84,800),fill=(244,244,240))
    d.text((58,142),"The main nerve toxin of the South American rattlesnake",font=font(34,400),fill=(186,192,202))
    x=58; f=font(32,500)
    for n,c in (("Toxic half","#cf4a2e"),("Escort half","#4f86e0"),("Cutting site","#f2b61c"),("Locking points","#22b8a4")):
        d.ellipse((x,961,x+22,983),fill=c); d.text((x+32,972),n,font=f,fill=(236,236,232),anchor="lm"); x+=32+int(d.textlength(n,font=f))+38
    f=font(26,400)
    d.text((58,1030),"Structure: PDB 3R0L, Faure et al. 2011",font=f,fill=(150,157,168),anchor="lm")
    d.text((1022,1030),"© Brooks Groves  ·  brooksgroves.com",font=f,fill=(150,157,168),anchor="rm")
    return im
def comp(b,p):
    im=b.copy(); p=p.convert("RGBA"); im.paste(p,((1080-p.width)//2,182),p); return im
