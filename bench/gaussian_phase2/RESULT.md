# Gaussian phase 2 — result

Probe: `bash probe.sh` from this directory — **8 pass 0 fail**
(teapot body, spacing 0.004, 65,582 gaussians).
Phase-1 probe rerun **12/12** (IoU 0.97525 unchanged),
sculpt P0 regression **7/7**, full `build.sh` (server + bob)
passes. Not committed, not pushed. Photo reconstruction /
camera solve / training not in this phase, not claimed.

## Landed

1. **Lowpoly repair/retopo.** Mask stage in
   `density_field`: clamp inside mask to splat-centre bbox
   + 0.5 cell (rim skirt), 3 rounds majority smoothing
   (flip <=1 / >=5 inside 6-neighbours: 1-voxel bridges
   and tunnels), enclosed-cavity fill. Mesh stage
   `repair_mesh`: degenerate/duplicate drop, nonmanifold
   edges keep two largest faces, boundary loops
   centroid-fan filled, iterated. Log reports before[]
   (post-mask, pre-mesh-repair) and after[]; genus added
   to the check report.
2. **Reprojection** `gaussian_follow()` script op +
   `Gaussian.reproject`: closest point on current mesh
   (uniform grid over triangle bboxes, expanding ring,
   brute-force fallback), binding rewritten, axes rotated
   shortest-arc old-normal -> new-face-normal, tangent
   sigmas rescaled by local density (area per bound
   gaussian vs implied spacing, clamp [0.5,2]), centre
   offset preserved up to 3 normal sigmas. Explicit
   errors without layer / without mesh.
3. **SH>0 preview**: degrees 1-3 evaluated per gaussian
   for the camera direction in `kernel_data` (3DGS basis,
   channel-major f_rest).
4. **Preview speed**: C flat-shaded mesh raster
   (`caml_gaussian_raster`, same arithmetic), C sRGB LUT,
   kernel_data cache (layer arrays + camera pos),
   parallel projection with per-thread tile counts, one
   global depth sort instead of per-tile qsort, tile
   saturation early-exit, incremental conic stepping,
   expf + alpha threshold.

## Numbers (teapot body, cell=0.008, 640x480)

Repair, phase 1 -> phase 2:

| | faces | watertight | boundary | nonmanifold | shells | genus | volume | area | self-x | bbox top |
|---|---|---|---|---|---|---|---|---|---|---|
| phase 1 | 43,052 | NO | 0 | 20 | 1 | 38 | 0.07843 | 1.015 | 0 | 0.416 |
| phase 2 | 39,888 | ok | 0 | 0 | 1 | 0 | 0.07816 | 0.948 | 0 | 0.3931 |

Original volume 0.07811 (+0.4% -> +0.06%); splat centres
top 0.3930, rim skirt gone. On this case the mask stage
did all the work (before[] already clean, mesh repair
no-op); mesh repair is the safety net for coarser cells.

Follow: lowpoly -> sculpt add (r=0.08) -> carve gouge ->
gaussian_follow: bound 65,582/65,582, mean_dist 0.00127,
max_dist 0.0364, layer ymin -0.2702 -> -0.3031.

SH3: single splat, centre pixel (13,187,187) from +x
camera vs (255,187,187) from -x — view-dependent.

Preview incl. PNG, loaded 4-core machine (load ~2-3),
median of 3 hybrid: **127ms phase 1 -> 71.7ms (rerun 82.6ms, load-dependent)**
(runs 98.1/71.7/70.9; rerun median 82.6); mesh 42.6ms, gaussian 55.6ms
single runs same probe. Thread-count output identical.

## Residuals (honest)

- Clay field registered by gaussian_lowpoly is pre-repair;
  a nonzero sculpt re-extracts from it (mask repair
  reapplies only on a fresh gaussian_lowpoly).
- Majority smoothing can erase genuine 1-voxel features
  at coarse cell; cell must stay comparable to spacing.
- Follow is closest-point only: carved-away splats land
  on nearest remaining surface (watch max_dist); no
  occlusion reasoning, no colour/opacity refit.
- Kernel-data cache is single-entry; alternating layers
  or cameras rebuild. PNG encode remains in the timed
  preview path; still slower than the study prototype.
- No photo reconstruction / camera solve / training.
