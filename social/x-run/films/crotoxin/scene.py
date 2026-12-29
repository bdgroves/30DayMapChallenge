
from pymol import cmd
def setup(nthreads=1):
    cmd.reinitialize(); cmd.feedback("disable","all","everything")
    cmd.load("/home/claude/results/page/crotoxin-3R0L.pdb","t")
    cmd.remove("not alt ''+A"); cmd.hide("everything")
    cmd.set("max_threads",nthreads)
    for n,h in dict(tox="cf4a2e",esc="4f86e0",cut="f2b61c",lock="22b8a4").items():
        cmd.set_color(n,[int(h[i:i+2],16)/255 for i in (0,2,4)])
    cmd.dss("t"); cmd.show("cartoon","t")
    cmd.color("tox","chain D"); cmd.color("esc","chain A+B+C")
    cmd.create("cutr","chain D and resi 47+89 and t"); cmd.create("lockr","t and ((chain D and resi 30+61) or (chain B and resi 79+89))")
    for o,c in (("cutr","cut"),("lockr","lock")):
        cmd.hide("everything",o); cmd.show("sticks",o+" and not name N+C+O"); cmd.color(c,o)
    cmd.create("s1","t and chain D"); cmd.create("s2","t and chain A+B+C")
    for o,c in (("s1","tox"),("s2","esc")):
        cmd.hide("everything",o); cmd.show("surface",o); cmd.color(c,o); cmd.set("transparency",0.82,o)
    cmd.set("cartoon_fancy_helices",1); cmd.set("cartoon_smooth_loops",0); cmd.set("stick_radius",0.28)
    cmd.set("ray_opaque_background",0); cmd.set("ray_shadows",0); cmd.set("ray_trace_mode",0)
    cmd.set("transparency_mode",1); cmd.set("ambient",0.32); cmd.set("specular",0.25); cmd.set("depth_cue",0); cmd.set("orthoscopic",1); cmd.set("antialias",1)
    cmd.orient("t"); cmd.turn("z",90); cmd.origin("t"); cmd.center("t"); cmd.zoom("t",1.5,complete=1)
def frame(deg,path,size=780):
    cmd.turn("y",deg); cmd.ray(size,size); cmd.png(path,quiet=1); cmd.turn("y",-deg)
