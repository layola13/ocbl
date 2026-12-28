# Gaussian appearance layer + splat-to-lowpoly (phase 1)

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
  tiles, per-tile depth sort, front-to-back compositing,
  transmittance early-out, pthreads over tiles; identical
  picture for any thread count. Hybrid depth-tests splats
  against a flat-shaded mesh raster. Same scene camera for
  all three modes.
- `gaussian_lowpoly(cell=, iso=)`: MLS implicit field
  (weighted signed distance to splat tangent planes, kernels
  widened to the grid pitch), flood-fill exterior, largest
  inside component, signed chamfer distance, one blur pass,
  existing Sculpt surface-nets extraction. The clay field is
  registered, so sculpt/carve inherit the cell and a
  zero-strength dab is the identity. Log line reports faces /
  verts / watertight / boundary / nonmanifold / shells /
  volume / area / self-intersections.

## Measured (bench/gaussian_phase1, teapot body)

- 65,582 gaussians at spacing 0.004; PLY round trip
  byte-identical; inspect/load split verified.
- Preview 640x480, median-ish single runs: mesh ~80ms,
  gaussian ~96ms (8 threads, incl. PNG write), hybrid
  ~127ms. Slower than the study prototype (164k @720p
  13.8ms): kernel_data rebuild + PNG + sRGB are included
  here, and the tile loop is not yet at prototype speed.
- Silhouette IoU mesh vs gaussian 0.97525, foreground-union
  PSNR 23.16 dB (flat part colour, lambert mesh baseline;
  not comparable to the study's textured head numbers).
- Lowpoly cell=0.008: 43,052 faces, shells=1, boundary=0,
  self-intersections=0, volume 0.07843 vs original 0.07811
  (+0.4%). Residuals: nonmanifold=20, genus 38 (voxel
  handles), bbox top extends ~0.023 above the rim (open
  rim + tangent-plane band). Not watertight by the strict
  edge-pairing count; sculptable (zero-strength identity
  probe byte-identical).

## Residuals / next

- No photo training, no camera solve, no densification;
  SH above degree 0 is stored/round-tripped but preview
  shades SH0 only.
- Binding does not yet follow sculpt/remesh (topology
  change invalidates triangle ids; reprojection not done),
  and orientation/scale do not follow deformation.
- Extraction quality is voxel-bound: nonmanifold edges and
  genus handles need the repair/retopo stage; open rims
  grow a band. Cell must be comparable to splat spacing.
- Preview speed work: cache kernel_data, skip PNG in the
  timed path, vectorise the tile loop.
