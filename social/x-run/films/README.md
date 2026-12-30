# How each clip was made

Working scripts, kept as they were on the day. Paths point at the workspace they ran in, so expect to change those first.
The pattern is the same in every folder: step the live page frame by frame (`shoot.js`, `render*.js`), draw the titles (`ov*.js`),
make the wind or music bed (`audio*.js`), and join it all with ffmpeg (`cut.py`, `build*.py`).

| Folder | Clip |
|---|---|
| `anoles` | Guadeloupe anoles, from the live 3D map |
| `three-sisters` | Three Sisters flight |
| `mustique` | Mustique for Bowie's birthday (`app-detail.js` and `patch.py` are the sharper version of the Grenadines page used for filming) |
| `la-soufriere` | La Soufrière before and after (`patch_vol.py`, `color_vol.py` and `fill.py` build the year-by-year volcano) |
| `tasmania` | The Franklin valley filling and draining (`bake.py` paints the real terrain, `page.html` is the 3D scene, `film.py` and `path.py` are the camera). The elevation and flood data are on the website repo's `tasmania-data` branch |
| `crater-lake` | Crater Lake drained, Mount Mazama rebuilt, erupted and refilled (`bake.py` rebuilds the old mountain from the map's data, `page.html` is the 3D scene, `film.py` and `path.py` are the camera). The mountain's shape and the ash are a guess |
| `crotoxin` | A rattlesnake toxin turning once (`scene.py` is the PyMOL scene, `layout.py` the titles, `render.py` the frames). The structure is RCSB PDB 3R0L with water and salts taken out |
| `big-creek` | Big Creek from laser dots to dry rock to the 2023 flood (`dots.py` draws the laser points, `film.py` steps the live 3D page, `path.py` is the camera and the water's clock, `cut.py` grows the picture out of the dots). The page and its data are in the website repo's `big-creek/` and in `bdgroves/reel-1`; the laser points are kept privately |
| `tuolumne-watershed` | Tuolumne County as a block of terrain: creeks running downhill, then every fire over 1,000 acres since 1950 (`scene.py` loads the USGS and CAL FIRE data and draws the 3D view itself, `film.py` is the clock, camera and titles; about 9 minutes to film). How each fire spreads is made up; the outlines and years are real |
| `ruby-crest` | The Ruby Crest (the page itself is in `bdgroves/ruby-flyover`) |
| `mono-lake`, `northern-lights`, `dakar.js` | already here |

Finished clips wait on the side branch `x-run-clips`. Full copies are in Brooks's X release kit.
