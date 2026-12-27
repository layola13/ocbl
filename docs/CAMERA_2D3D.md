# Shared 2D/3D camera — one projection, no manual calibration

Root cause of the old jump cut: the 2D plan and the 3D scene had
independent cameras (2D: 720×711 canvas scale; 3D: 640×360,
fov 40 perspective from 27 m).  The building changed size, position
and aspect at the cut.  Fix: both sides derive from one module,
`bench/shots/camera2d3d.py`; generators import it, nobody hand-tunes
offsets.

## Coordinate systems

| system | units | origin | axes |
|---|---|---|---|
| plan | mm | NW corner of main rectangle | x east, y south |
| canvas | mm | plan + (1500, 2550) | title/dims in margins, 17000×16800 |
| pixel | px | film frame 720×720 | scale 720/17000 px/mm, pad_y 4.24 |
| world | m | plan centre (7200, 5300) mm | X east, Y north, Z up |

## The one projection

```
px = (x + 1500) * 720/17000
py = (y + 2550) * 720/17000 + 4.24
X  = (x - 7200) / 1000
Y  = -(y - 5300) / 1000
```

3D top camera: orthographic, vertical extent
`720 / (720/17000*1000) = 17.0 m` exactly
(engine: `camera(..., ortho=17.0)` — numeric ortho = explicit
vertical extent in metres; `ortho=true` keeps the old auto fit),
eye above the world point that projects to frame centre,
look = (-0.2, -0.556, 0), eye = (-0.2, -1.056, 40)
(0.5 m south offset so camera up points north; ortho scale is
independent of eye height).

## Guarantee

`bench/shots/test_camera2d3d.py`: 15 wall corners (centreline +
outer faces + balcony) project through `plan_to_pixel` (2D) and
`world_to_pixel ∘ plan_to_world` (3D) to identical pixels
(worst error ~1e-13 px).  Measured on rendered frames: building
bbox x59..677, y107..630 in both the 2D plan and the 3D top view,
stable ±2 px while walls grow (ortho: no perspective foreshortening,
walls extrude from their 2D footprints at the same screen position;
furniture likewise grows in place on its 2D symbol footprint).

## Film timeline (floorplan_full_film, 720×720 throughout)

blank 1 s → hand-drawn colour plan → plan held under 3D
(alpha 0→0.85 flat, held while walls 2–5 s / furniture 5–7 s grow
in place, →1 during tilt) → camera tilts smooth-keys 7–13 s to
dollhouse view → hold.  No jump cut, no scale change.
