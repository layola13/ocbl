# Contour calibration, surface fit, clay sculpt

OCaml modules (pure, no dependencies), wired into `build.sh`
(server + bob):

- `src/calibrate.ml` — reference-image contour calibration:
  silhouette extraction from raster (alpha or backdrop-distance
  threshold, largest component, hole fill), contour points,
  orthographic projection of a triangle soup (front/side/top/
  custom basis; auto-framed or fixed-bounds — fixed bounds make
  absolute scale identifiable), contour metrics (IoU, symmetric
  chamfer, Hausdorff via exact boundary searches), bounded
  Nelder-Mead parameter adjustment (multi-view score = sum of
  per-view scores), surface projection onto a triangle soup
  (grid-accelerated closest point + barycentric), plane and
  sphere least-squares fits.
- `src/sculpt.ml` — clay sculpting: SDF grid, metaball
  smooth-min/max, brushes add/subtract/smooth/pinch with
  smoothstep falloff, isosurface extraction to a triangle soup
  (surface nets, marching-cubes family), mesh volume.
- `src/constraint_engine.ml` `Pack` module — data-driven
  constraint packs: JSON thresholds + generic min/max/range
  rules over dotted scene fields; thresholds resolve at
  evaluate time, missing fields are UNKNOWN.
  Example: `bench/shots/constraint_pack.json`.

Demos / self-tests (standalone OCaml):

- `bench/calibrate_demo.ml` — parametric shoe solid fitted to
  front+side+top reference silhouettes (parameters recovered
  to ~0.1%), L-shaped floorplan outline fitted to a reference
  plan mask, projection/plane/sphere exactness checks.
- `bench/sculpt_demo.ml` — clay block sculpted into a shoe toe
  (add cap, subtract scoop, pinch crease, smooth), scored
  against the analytic reference contour with Calibrate
  metrics; brush volume semantics checked.

Build demos:

    cp src/calibrate.ml src/sculpt.ml bench/*_demo.ml /tmp/x/
    cd /tmp/x && ocamlopt -o calibrate_demo unix.cmxa \
      calibrate.ml calibrate_demo.ml
    ocamlopt -o sculpt_demo calibrate.ml sculpt.ml sculpt_demo.ml

## Multi-view geometry correction

See [Multi-view checks and mesh fitting](MULTIVIEW.md) for
`bob compare`, `multiview()`, camera JSON and the CPU geometry probes.

## Clay workflow in .pipe + knife carving

Any part enters clay mode by voxelising its mesh into an
SDF field (`Sculpt.field_of_tris`, BVH-accelerated signed
distance, sign from the closest triangle's outward normal;
watertight outward-wound input assumed). Brushes and
subtractive tools edit the field; the isosurface returns as
a welded mesh and the part SDF becomes the field sample, so
render/export/booleans keep working. Existing modelling
modes are untouched; this is an additional mode.

```pipe
shoe = clay("box", size=(2.16, 1.0, 0.4), cell=0.05)
  | sculpt("add", at=(-0.2,0,0.45), to=(0.86,0,0.42), r=0.72, blend=0.15, cell=0.05)
  | sculpt("subtract", at=(-0.1,0,0.97), r=0.8, cell=0.05)
  | sculpt("smooth", at=(-0.7,0,0.5), to=(0.7,0,0.45), r=0.9, cell=0.05)
  | carve("knife", a=(-1.0,-0.52,0.18), b=(1.05,-0.52,0.18), normal=(0,-1,0), width=0.09, depth=0.09, cell=0.05)
  | carve("gouge", a=(-0.6,0,0.8), b=(0.5,0,0.74), r=0.18, depth=0.1, cell=0.05)
  | carve("chisel", at=(-1.12,0,0.55), normal=(-1,0,0), dir=(0,0,1), width=0.5, length=0.7, depth=0.12, cell=0.05)
  | carve("facet", at=(0.85,0,0.78), normal=(0.4,0,1), r=0.45, cell=0.05)
  | carve("crease", a=(0.15,-0.5,0.62), b=(0.15,0.5,0.62), width=0.18, cell=0.05)
```

- `clay("box"|"sphere"|"ellipsoid", size=, r=, cell=)` blank;
  `part | clay(cell=)` voxelises any existing part.
- `sculpt` brushes: add / subtract / smooth / pinch; dab at
  `at=`, or stroke `at=` -> `to=` (dabs every 0.35*radius).
- `carve` tools (subtractive, hard edge by default, `soft=`
  blends): knife = V-groove with straight walls along a->b;
  gouge = U-channel (capsule sweep); chisel = flat-bottomed
  rectangular cut; facet = plane half-space cut (flat facet,
  optional local `r=`); crease = sharp pinch line.
- `mirror=x|y|z` on sculpt/carve: sculpt one side, the same
  tool also lands reflected through that part-local origin
  plane (points and normal/dir flip; combos like `mirror=xy`
  apply every reflection). A tool centred on the plane is
  applied once, not double strength. Centre features (nose,
  mouth) stay unmirrored. Example `examples/clay_head.pipe`:
  one side of the head sculpted with `mirror=x`.
- Coordinates are part-local (before move/rot/scale pipes).
- `cell=` is the clay grid spacing: smaller = finer detail,
  slower. Default = bbox diagonal / 72. Grids over ~2M cells
  are refused loudly (raise `cell=`). Each sculpt/carve step
  re-voxelises, so keep chains short or `cell=` coarse while
  blocking out.

Demo `bench/clay_knife_demo.ml`: reference shoe silhouettes
(front+top), clay block sculpted by brush strokes, then the
calibration loop auto-tunes brush parameters
(toe_x/toe_r/scoop_z/heel_r) against contour error; then
knife/gouge/chisel/facet carve the same object. Measured
2026-12-27: front IoU 0.573 -> 0.802, chamfer 3.38px ->
1.62px after calibration (91 evals); carving removed 5.6%
volume, groove sample +0.059 (cut through), chisel floor
sample 0.000 (flat); voxelise round-trip volume within 1%.
Check image `bench/shots/clay_knife_check.png`
(reference | sculpted | carved); .pipe example
`examples/clay_knife_shoe.pipe`.

## Head unwrap maps: heightmap() / texture()

`part | heightmap("h.png", amp=, cell=, neutral=0.52,
projection=head|front, center=, scale=)` displaces the clay
SDF by a grayscale height map. `projection=head` is a true
cylindrical unwrap around the head axis (face -y, z up):
azimuth atan2(x,-y) wraps front 0deg, ears +-90deg, back
+-180deg; piecewise anchors land eyes/ears/nose/mouth/chin/
crown on face-unwrap map features, sides/back sample the
map edges (hair/neck), and the back seam is unwrapped per
triangle so UV interpolation never smears across the map.
Stack maps coarse-to-fine (shape height, height, detail
height) at the same `cell=` to reuse the cached clay field.

`part | texture("skin.png", normal=, rough=, sss_map=,
roughness=, subsurface=, clearcoat=)` assigns the same
unwrap UVs (per-corner soup) plus skin material: SSS with
per-pixel weight map (render slot 5), roughness map for
specular variation (eyes/lips gloss), oily clearcoat.
Example `examples/clay_mask.pipe`: fresh ellipsoid, three
height layers sculpt the face, ears are separate sculpted
parts textured from the ear region of the unwrap.
