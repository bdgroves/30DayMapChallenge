"""Run twice side by side, with k = 0 and 1: python render.py HERE OUT k 240. Needs PyMOL (conda: pymol-open-source).
Then: ffmpeg -framerate 30 -i OUT/f%04d.jpg -c:v libx264 -crf 17 -pix_fmt yuv420p -movflags +faststart crotoxin.mp4"""
import sys; sys.path.insert(0, sys.argv[1])
import scene, layout
from PIL import Image
T, k, n = sys.argv[2], int(sys.argv[3]), int(sys.argv[4])
scene.setup(1); b = layout.base()
for i in range(k, n, 2):
    p = f"{T}/r{k}.png"; scene.frame(360 * i / n, p)
    layout.comp(b, Image.open(p)).save(f"{T}/f{i:04d}.jpg", quality=95, subsampling=0)
