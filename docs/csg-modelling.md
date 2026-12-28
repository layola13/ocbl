# CSG modelling: point-sphere / capsule method (robot head)

How the robot head in `demos/head/` was modelled: implicit CSG
primitives (sphere / box / capsule / ellipsoid) fitted to a 16-view
white-clay reference, then tightened and finished with landmark
booleans. Everything below is measured on that run (2026-12-28);
numbers are train / holdout silhouette IoU unless stated.

## 1. Reference and scoring setup

- 16 cells, 4x4 grid, 256px per cell, white clay model on black,
  same light and scale in every cell.
- Orthographic height 0.44m (~1.72mm/px). Silhouette mask =
  brightness > 45. Holdout cells 3/8/14 are never fitted, only
  scored — a holdout drop means overfitting.
- Scoring (`mv_score`): model rasterised from the same cameras,
  per-view IoU, chamfer_px, hausdorff_px, area_ratio, split
  train/holdout. Registration is a +/-16px translation search;
  freeze the camera after registration before comparing versions,
  because +/-16px = +/-27.5mm can mask real facial error.
- Silhouette alone cannot see frontal relief (eyes/nose/mouth).
  The shading channel (`mv_score(shade=true, regions="lm.json",
  heatmap="diff.png", overlay="ov.png")`) fits 2nd-order spherical
  harmonics (9 coefficients, shared lighting by default, albedo
  fixed) from model normals vs reference brightness inside the mask
  intersection, then reports NCC / SSIM / gradient-direction
  consistency per region (eyes/nose/mouth/chin). Gradient direction
  is the headline metric — least light-sensitive. Synthetic
  relighting moves it by 0.0018 (< 0.02 gate); a 40% depth-compressed
  wrong-geometry control drops the composite score 0.8993 -> 0.7390,
  so the score cannot be fooled by refitting light.
- Landmarks are the geometric main metric: `landmarks.json` records
  {view, name, pixel u,v}; `mv_score` reports reprojection RMSE and
  directional offset dx/dy in px and mm per point (e.g. eyes 16mm
  low = 9.31px tells the sculpt which way to move). Confidence < 0.5
  points are dropped, 3*MAD outliers are named and dropped, majority
  outliers make the score INVALID.
- Composite weights: IoU 20 / Chamfer 15 / landmarks 30 / gradient
  15 / NCC 10 / SSIM 10, normalised, missing terms named and
  re-normalised, train/holdout reported separately.

## 2. Visual hull

Intersect the back-projected silhouette cones of the 13 train views
on a 3mm voxel grid. This is the ceiling any silhouette fit can
reach (reference run: train 0.967 / holdout 0.895 at 3mm). Our run:
385,113 hull voxels.

## 3. Coarse greedy spheres

`csg_fit("views.json", cell=0.003, spheres=300, min_radius=0.0045)`:

- Chamfer distance transform inside the hull; candidate centres
  weighted by distance^2, radius tried at dist*0.9 / 1.0 / 1.2,
  accepted on voxel-IoU gain. A subtractive box is tried every 10
  spheres; minimum unit is a sphere (point + radius), boxes and
  capsules may be added freely.
- Result: 300 spheres + 4 subtractives in 31.6s, voxel IoU 0.8651,
  mv_score 0.8548 / 0.8246, mesh 71,505v / 143,546f.
- Hard union leaves a cauliflower surface; the crown takes one big
  smooth sphere while the face is buried under small ones. That is
  expected at this stage — do not polish yet.

## 4. Fine spheres + subtractive pass

- `csg_fit(..., spheres=900, min_radius=0.0045)`: 900 spheres +
  7 subtractives, 58.5s, voxel IoU 0.8827, mv 0.8587 / 0.8283.
  Subtractive spheres every few additions carve concavities the
  union cannot reach.
- Smooth-min (`smin`, `form=poly|exp`, `k_rel` global scale) blends
  primitives where a hard union crease is wrong; both forms are
  1-Lipschitz so sphere tracing stays safe, error bound ln2/k.
  Union operands overlapping < 1mm warn — that is how a ponytail
  detaches from the skull.
- Remesh + Taubin smoothing removes the cauliflower:
  remesh(0.005) watertight genus 4 (0.8576 / 0.8270),
  remesh(0.008) genus 3, Taubin x40 (0.8555 / 0.8248). IoU dips
  slightly; surface quality is what this stage buys.

## 5. Multiview tightening

`part | multiview("views.json", steps=30, align=false)` displaces
vertices along normals from silhouette votes, coarse-to-fine
smoothing (8/4/2/1 rounds), step halving on rejection, accept only
mean-IoU improvement. 24/30 accepted: 0.8922 / 0.8657; a second
30 steps saturates at 0.8923 / 0.8659.

Residual warning from this run: with `align=false` the tightening
inflated volume 0.0115 -> 0.0170 to fill the masks. Align cameras
first (`mv_align`: yaw/pitch/scale + tx/ty, coarse grid then
coordinate descent) or the gain is partly fake.

## 6. Landmark SDF booleans for facial features

Symmetrised landmark positions drive ~30 add/subtract operations:
eye sockets subtract, eyeballs add, brow add, nose bridge/tip add,
nostrils subtract, lips add, mouth slit subtract, chin and
cheekbones add, under-jaw subtract. In our run this was a
normal-displacement brush at landmark coordinates on a 3.5mm
remesh (iter8, 0.8918 / 0.8659) finished with Taubin x6
(iter9, 0.8920 / 0.8659). Features become visible but point-brush
depths are hand-set — the shading channel and `fit_params` below
are the principled replacement.

## 7. fit_params: optimise the primitive tree

`fit_params("views.json", spheres=[(x,y,z,r)], ellipsoids=,
capsules=, boxes=, landmarks=, k=, iters=)` keeps the tree topology
fixed and optimises bounded free parameters (e.g. `eye_*`, `nose_*`,
`lip_*`). Loss = soft silhouette (sigmoid of ray-min SDF, contour
band only) + shading-gradient term + landmark reprojection +
overlap penalty (< 1mm) + regularisation toward init. L-BFGS-B with
k continuation (smooth-min sharpening 0.5 -> 2 -> 8 -> 32 /mm) and
jittered restarts. Synthetic recovery: loss 0.2904 -> 0.1845,
IoU 0.906. Acceptance target: facial parameters offset 10-15mm
recovered to landmark RMSE < 2mm with holdout IoU not dropping;
~400 parameters, 256px views, single fit < 5min.

## 8. Known residuals (this run)

- Final 0.892 / 0.866 vs the reference pipeline's 0.946 / 0.891:
  cameras were approximate (no per-cell tx/ty/scale alignment),
  masks had 3x3 closing, multiview gained partly by inflation.
- Facial relief is hand-depth brushes, not shading-fitted.
- Ponytail merges into the shoulder mass; shoulder/base ROI is
  unconstrained and diverges.
- Surface nets extraction, not Dual Contouring; greedy candidate
  evaluation copies occupancy per candidate (900 spheres at 3mm is
  the slow path); `min_radius` 4.5mm saturates around 379 spheres
  on smooth shapes.
- Calibration batches 1-9 (demos/head/calib*/) never passed the 95
  gate (best holdout 89.46); do not quote them as passed.
