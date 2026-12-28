# Gaussian phase 1 + splat-to-lowpoly — result

Probe: `bash probe.sh` from this directory — **12 pass 0 fail**
(teapot body, spacing 0.004, 65,582 gaussians, SH0).
Sculpt P0 regression: 7 pass 0 fail. Full `build.sh`
(server + bob) passes. Not committed, not pushed.

## Landed

- `src/gaussian.ml` independent layer (centre / log scale /
  wxyz quat / opacity logit / SH 0..3 / binding tri+bary+
  topology version / stored normals), `src/gaussian_kernel.c`
  CPU tile preview kernel (16x16 tiles, depth sort,
  front-to-back, T early-out, pthreads, thread-count
  identical output).
- PLY split: splat PLY (f_dc/opacity/scale/rot, no faces)
  vs mesh PLY. `load()` refuses splats explicitly;
  `bob inspect [--json]` reports count/SH/bbox. Ascii +
  binary LE/BE, free property order; truncated / missing /
  non-finite / face-bearing / >20M are explicit errors.
  Round trip byte-identical.
- Script: `part | gaussian(spacing=,opacity=)` deterministic
  surface sampling (Halton barycentrics, UV texture colour
  else part colour, tangent sigma 0.55*spacing, normal
  12%), `gaussian_save`, `load_gaussian`,
  `gaussian_preview(mode="mesh"|"gaussian"|"hybrid")` same
  scene camera, `gaussian_lowpoly(cell=,iso=)`.
- Lowpoly: MLS implicit field (weighted signed distance to
  splat tangent planes, kernels widened to grid pitch),
  flood-fill exterior, largest inside component, signed
  chamfer distance, blur, existing Sculpt surface nets.
  Clay field registered: sculpt/carve inherit the cell,
  zero-strength dab byte-identical (P0 calibre probe).
  Check report: faces/verts/watertight/boundary/
  nonmanifold/shells/volume/area/self-intersections.

## Numbers (this machine, loaded; single/median-of-3)

- IoU mesh vs gaussian 0.97525, fg-union PSNR 23.16 dB
  (640x480, flat colour, lambert baseline).
- Preview 640x480 incl. PNG write: mesh ~80ms, gaussian
  ~96-146ms (8 threads), hybrid ~127ms. Slower than the
  study prototype; kernel_data rebuild + PNG included.
- Lowpoly cell=0.008: 43,052 faces, shells=1, boundary=0,
  self-intersections=0, volume 0.07843 vs original 0.07811
  (+0.4%), area 1.015. cell=0.016: 12,044 faces, volume
  0.08004 (+2.5%).

## Residuals (honest)

- Nonmanifold=20, genus 38 at cell=0.008: voxel handles,
  not strict-watertight. Bbox top +0.023 over the open rim
  (tangent-plane band). Repair/retopo stage still owed.
- No photo reconstruction / camera solve / training;
  external splat PLY loads through the same entrance only.
- SH>0 stored and round-tripped; preview shades SH0 only.
- Binding follows same-topology mesh moves in the library
  (`follow_mesh`) but script sculpt/remesh does not yet
  reproject bindings; orientation/scale do not deform.
- Preview speed: cache kernel_data, vectorise tile loop.
