"""Round-up film: all thirty 2026 maps, one after another, landing on the grid image.

    python social/2026-12-01-dmc-roundup/make_film.py          # film.mp4
    python social/2026-12-01-dmc-roundup/make_film.py --gif    # roundup.gif for LinkedIn

Reads 2026/days.json and each day's out/crop.jpg (or map.png), writes film.mp4 next to this file
(1080x1080, 24 fps, ~29 s, no sound). Needs Pillow and ffmpeg.
"""
import json, subprocess, sys
from pathlib import Path
from PIL import Image, ImageDraw, ImageFont

HERE = Path(__file__).resolve().parent
Y = HERE.parents[1] / "2026"
GIF = "--gif" in sys.argv          # GIF: no push-in (keeps the file small), 600 px, 12 fps
S, FPS = 1080, 24
CREAM, INK, GREEN, MUTED = (245, 241, 234), (26, 24, 22), (45, 90, 61), (110, 104, 96)
GF = Path("/usr/share/fonts/truetype/google-fonts")


def font(path, size, wght=None):
    f = ImageFont.truetype(str(path), size)
    if wght:
        try:
            f.set_variation_by_axes([wght])
        except Exception:
            pass
    return f


SERIF = lambda n: font(GF / "Lora-Variable.ttf", n, 700)
ITAL = lambda n: font(GF / "Lora-Italic-Variable.ttf", n, 400)
MONO = lambda n: font("/usr/share/fonts/truetype/dejavu/DejaVuSansMono-Bold.ttf", n)

days = json.loads((Y / "days.json").read_text(encoding="utf-8"))["days"]
folders = {int(p.name[4:6]): p for p in Y.glob("day-??-*") if p.is_dir()}

MAP_BOX = (40, 76, S - 40, 860)          # where each map sits
frames = []


def base():
    im = Image.new("RGB", (S, S), CREAM)
    ImageDraw.Draw(im).rectangle([0, 0, S, 10], fill=GREEN)
    return im


def fit(img, box, zoom):
    bw, bh = box[2] - box[0], box[3] - box[1]
    r = min(bw / img.width, bh / img.height)
    w, h = int(img.width * r), int(img.height * r)
    im = img.resize((w, h), Image.LANCZOS)
    if zoom > 1:                       # slow push-in: crop the centre, scale back up
        cw, ch = int(w / zoom), int(h / zoom)
        l, t = (w - cw) // 2, (h - ch) // 2
        im = im.crop((l, t, l + cw, t + ch)).resize((w, h), Image.LANCZOS)
    return im, (box[0] + (bw - w) // 2, box[1] + (bh - h) // 2)


# 1. Title card (2 s): the words arrive one line at a time
for i in range(int(2.0 * FPS)):
    im = base(); d = ImageDraw.Draw(im)
    d.text((70, 330), "#30DAYMAPCHALLENGE · NOVEMBER 2026", font=MONO(30), fill=GREEN)
    if i >= 6:
        d.text((64, 400), "Thirty maps.", font=SERIF(130), fill=INK)
    if i >= 18:
        d.text((64, 560), "Thirty days.", font=SERIF(130), fill=INK)
    if i >= 30:
        d.text((70, 740), "Brooks Groves", font=ITAL(44), fill=MUTED)
    frames.append(im)

# 2. The maps: 0.75 s each, a slow push-in, number and title underneath
PER = int(0.75 * FPS)
for day in days:
    n = day["day"]
    out_dir = folders[n] / "out"     # crop.jpg is the map alone; days 7 and 14 only have map.png
    src = Image.open(out_dir / ("crop.jpg" if (out_dir / "crop.jpg").exists() else "map.png")).convert("RGB")
    src.thumbnail((1400, 1400), Image.LANCZOS)
    for i in range(PER):
        im = base(); d = ImageDraw.Draw(im)
        m, xy = fit(src, MAP_BOX, 1 + (0 if GIF else 0.06) * i / PER)
        im.paste(m, xy)
        d.rectangle([40, 884, 40 + 132, 884 + 84], fill=INK)
        d.text((40 + 66, 884 + 42), f"{n:02d}", font=MONO(62), fill=CREAM, anchor="mm")
        d.text((196, 886), day["theme"].upper(), font=MONO(26), fill=GREEN)
        title = day["title"]
        size = 50
        while size > 30 and d.textlength(title, font=SERIF(size)) > S - 196 - 40:
            size -= 2
        d.text((196, 920), title, font=SERIF(size), fill=INK)
        # progress bar along the bottom
        d.rectangle([0, S - 14, int(S * (n - 1 + i / PER) / 30), S], fill=GREEN)
        frames.append(im)

# 3. Pull back to the grid (all thirty), then hold
grid = Image.open(HERE / "fallback.jpg").convert("RGB").resize((S, S), Image.LANCZOS)
tile = (887, 880, 1050, 1050)            # day 30's tile in the 1080 grid
OUT = int(1.6 * FPS)
for i in range(OUT):
    t = i / (OUT - 1); e = 1 - (1 - t) ** 3            # ease out
    box = [a + (b - a) * e for a, b in zip(tile, (0, 0, S, S))]
    frames.append(grid.crop(tuple(int(v) for v in box)).resize((S, S), Image.LANCZOS))
frames += [grid] * int(3.0 * FPS)

out = HERE / "film.mp4"
if GIF:
    out = HERE / "roundup.gif"
    frames = frames[::2]
enc = (["-vf", "scale=600:600:flags=lanczos,split[a][b];[a]palettegen=max_colors=160:stats_mode=diff[p];"
         "[b][p]paletteuse=dither=none:diff_mode=rectangle", "-loop", "0"] if GIF else
       ["-c:v", "libx264", "-preset", "veryfast", "-crf", "20", "-pix_fmt", "yuv420p", "-movflags", "+faststart"])
p = subprocess.Popen(["ffmpeg", "-y", "-loglevel", "error", "-f", "rawvideo", "-pix_fmt", "rgb24",
                      "-s", f"{S}x{S}", "-r", str(FPS // 2 if GIF else FPS), "-i", "-", *enc, str(out)],
                     stdin=subprocess.PIPE)
for f in frames:
    p.stdin.write(f.tobytes())
p.stdin.close()
sys.exit(p.wait())
