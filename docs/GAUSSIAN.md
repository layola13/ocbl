# Gaussian appearance layer + splat-to-lowpoly (phases 1-3)

Pipeline position (user 2026-12-28): 360 photos -> camera solve ->
gaussian reconstruction -> surface extraction -> low-poly ->
SDF clay sculpt -> retopo -> subdivision -> bake. This phase
lands the in-engine pieces: PLY split, mesh-bound gaussians,
CPU preview, and extraction into a sculptable solid. Photo
reconstruction itself (COLMAP/OpenSplat-class training) is NOT
implemented and not claimed; a splat PLY from elsewhere loads
through the same entrance.

## Script surface

```
g = part | gaussian(spacing=0.004, opacity=0.92)
g = g | gaussian_save("x.ply")
g = load_gaussian("x.ply")
g = g | gaussian_preview("x.png", mode="mesh"|"gaussian"|"hybrid",
                         size=(640,480), threads=8)
low = g | gaussian_lowpoly(cell=0.008, iso=0)
low = low | sculpt("smooth", at=(...), r=0.08, strength=0.5)
low = low | gaussian_follow()   # reproject layer after edits
g = g | gaussian_optimize("views.txt", rounds=50, lr=0.1,
                          threads=8)
# views.txt: [holdout] image cx cy cz lx ly lz fov [ortho_h]
```

- `gaussian()` deterministically samples the settled mesh
  surface (Halton barycentrics, count by triangle area /
  spacing^2), colour from the UV texture when present else
  part colour, tangent sigma = 0.55*spacing, normal sigma
  12% of tangent, SH0. Binding: triangle id + barycentric
  weights + topology version (`Gaussian.follow_mesh` moves
  centres with a same-topology mother mesh).
- PLY: 3DGS convention (log scale, opacity logit, wxyz
  quaternion, f_dc/f_rest, SH degree 0..3), ascii and binary
  LE/BE, property order free. `load()` refuses a splat PLY
  with an explicit message (never fake triangles);
  `bob inspect` reports count / SH degree / bbox, `--json`
  too. Truncated bodies, missing properties, non-finite
  values, face-bearing splat files and >20M counts are
  explicit errors.
- Preview: CPU tile kernel (`src/gaussian_kernel.c`), 16x16
  tiles, one global depth sort (tile lists arrive sorted),
  front-to-back compositing, transmittance early-out plus
  per-tile saturation exit, parallel projection and tile
  workers; identical picture for any thread count. Hybrid
  depth-tests splats against a flat-shaded mesh raster
  (C kernel since phase 2). Same scene camera for all
  three modes. SH degrees 1-3 are evaluated per gaussian
  for the camera direction (3DGS basis, channel-major
  f_rest); the flat kernel input is cached on the layer
  arrays + camera position, so repeated previews of one
  layer skip the rebuild.
- `gaussian_lowpoly(cell=, iso=)`: MLS implicit field
  (weighted signed distance to splat tangent planes, kernels
  widened to the grid pitch), flood-fill exterior, largest
  inside component, signed chamfer distance, one blur pass,
  existing Sculpt surface-nets extraction. Phase 2 repair:
  the inside mask is clamped to the splat-centre bbox +
  half a cell (open rims no longer grow a skirt),
  majority-smoothed (1-voxel bridges/tunnels removed) and
  enclosed cavities filled before extraction; after
  extraction degenerate/duplicate faces drop, nonmanifold
  edges keep their two largest faces and boundary loops
  are centroid-fan filled. The clay field is registered,
  so sculpt/carve inherit the cell and a zero-strength dab
  is the identity (the field is pre-repair: a nonzero
  sculpt re-extracts from it). Log line reports before[]
  and after[] faces / verts / watertight / boundary /
  nonmanifold / shells / genus / volume / area /
  self-intersections.
- `gaussian_follow()`: after sculpt/carve/remesh changed
  the part topology, reproject every gaussian onto the
  closest point of the current mesh (grid + expanding ring
  search), rewrite its binding, rotate its axes by the
  shortest arc old-normal -> new-face-normal, and rescale
  tangent sigmas by the local density change (area per
  bound gaussian vs implied spacing, clamped [0.5, 2]).
  Centre offset from the surface survives only up to 3
  normal sigmas, so sculpted surfaces carry their splats.
  Log reports bound count and mean/max reprojection
  distance. Errors explicitly without a layer or a mesh.

- `gaussian_optimize(manifest, rounds=, lr=, threads=)`:
  multi-view colour fit for known geometry + known
  cameras. Rendering is linear in the SH coefficients,
  so the C kernel returns the exact MSE gradient
  (forward tile pass + backward transmittance replay,
  per-thread gradient slices, per-view projection cache);
  Adam fits every coefficient of the layer's SH degree
  with a small L2 pull on SH>0 terms. Geometry, opacity
  and cameras are fixed. Manifest lines are
  `[holdout] image cx cy cz lx ly lz fov [ortho_h]`,
  image paths resolve beside the manifest, references
  decode sRGB -> linear. Log reports train/holdout PSNR
  before/after. Missing manifest/image, malformed lines,
  all-holdout and no-layer are explicit errors.

## Measured (bench/gaussian_phase1 + gaussian_phase2, teapot body)

- 65,582 gaussians at spacing 0.004; PLY round trip
  byte-identical; inspect/load split verified.
- Silhouette IoU mesh vs gaussian 0.97525, foreground-union
  PSNR 23.16 dB (flat part colour, lambert mesh baseline;
  not comparable to the study's textured head numbers).
- Lowpoly cell=0.008, phase 1 -> phase 2: faces
  43,052 -> 39,888, watertight NO -> ok, boundary 0 -> 0,
  nonmanifold 20 -> 0, shells 1 -> 1, genus 38 -> 0,
  volume 0.07843 -> 0.07816 (original 0.07811, +0.4% ->
  +0.06%), area 1.015 -> 0.948, self-intersections 0,
  bbox top 0.416 -> 0.3931 (splat centres 0.3930: rim
  skirt gone). cell=0.016 (phase 1): 12,044 faces,
  volume +2.5%.
- Follow: sculpt add dab + carve gouge on the lowpoly,
  then gaussian_follow binds 65,582/65,582, mean
  reprojection distance 0.00127, max 0.036; layer bbox
  ymin -0.2702 -> -0.3031 (splats moved with the dab).
- SH3 probe: one splat, R from SH1 m=1; centre pixel
  (13,187,187) from +x camera vs (255,187,187) from -x.
- Preview 640x480 incl. PNG write, same loaded 4-core
  machine, median of 3: hybrid 127ms (phase 1) ->
  71.7ms (rerun 82.6ms, load-dependent); mesh ~80 -> 42.6ms, gaussian ~96 -> 55.6ms
  single runs in the same probe. Wins: C mesh raster,
  C sRGB LUT, kernel_data cache, parallel projection,
  global depth sort, tile saturation exit, incremental
  conic stepping. Still slower than the study prototype
  (164k @720p 13.8ms, dedicated bench): PNG encode and
  per-preview setup remain in the timed path.

- Colour optimisation (bench/gaussian_phase3, synthetic
  16,000-splat sphere, direction-varying true colour,
  grey start, 8 train + 2 held-out views 320x240, refs
  rendered by the product preview): train PSNR
  17.61 -> 41.56, held-out 17.61 -> 37.91 (50 rounds,
  11.8s, 4 threads); SH1 layer held-out -> 35.50
  (30 rounds). Same-renderer/exact-geometry calibre:
  bounds the solver, not photo fitting.

## Residuals / next

- No photo training, no camera solve, no densification;
  an external splat PLY loads through the same entrance.
  Colour fit assumes the geometry/cameras are right and
  the reference background matches the preview
  background; neither is checked.
- Repair is extraction-stage: the registered clay field
  is pre-repair, so a nonzero sculpt re-extracts the
  unrepaired surface (mask repair still applies on the
  next gaussian_lowpoly). Majority smoothing can erase
  genuine 1-voxel features at coarse cell; cell must stay
  comparable to splat spacing.
- Follow reprojection is closest-point: splats whose
  surface was carved away land on the nearest remaining
  surface (max_dist in the log is the tell); no
  visibility/occlusion reasoning, no colour refit.
- Preview: PNG encode still in the timed path; kernel
  input cache is single-entry (alternating layers or
  cameras rebuild).
