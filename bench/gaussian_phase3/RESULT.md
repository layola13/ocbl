# Gaussian phase 3 — result

Probe: `bash probe.sh` from this directory — **10 pass 0 fail**.
Phase-1 probe rerun **12/12**, phase-2 **8/8**, sculpt P0
**7/7**, full `build.sh` (server + bob) passes. Not
committed, not pushed. Photo reconstruction / camera solve /
geometry training not in this phase, not claimed.

## Landed

Multi-view colour optimisation for known geometry + known
cameras, product script surface:

```
g = g | gaussian_optimize("views.txt", rounds=50, lr=0.1,
                          threads=8)
# views.txt lines:
#   [holdout] image cx cy cz lx ly lz fov [ortho_h]
```

- Rendering is linear in the SH coefficients
  (pixel = sum w_i * colour_i(dir) + T_final * bg), so
  `caml_gaussian_optimize` in `src/gaussian_kernel.c`
  computes the exact MSE gradient: forward tile pass, then
  a backward pass replaying the same transmittance
  evolution. Per-thread gradient slices, deterministic
  sum; projected splats/tile binning cached per view
  (16-entry LRU keyed by geometry checksum + camera), so
  rounds after the first skip projection.
- Adam in `Gaussian.optimize` (`src/gaussian.ml`) fits
  every SH coefficient the layer carries (degree 0..3),
  small L2 pull (1e-5) on SH>0 terms only. Geometry,
  opacity and cameras are fixed. Reference images are
  decoded sRGB -> linear; loss/PSNR are linear-RGB.
  Log reports views/train/holdout, rounds, train and
  holdout PSNR before/after, seconds.
- Explicit errors, no silent fallback: missing/unreadable
  manifest, empty manifest, malformed line (line number),
  missing reference image, camera position = look target,
  fov out of range, all-holdout (no training views),
  no gaussian layer, non-finite reference pixels,
  rounds < 1, lr not positive finite.

## Numbers (synthetic known-geometry scene)

16,000 gaussians on a sphere (r=0.5), direction-varying
true colour, grey start (f_dc=0), 8 training views +
2 held-out views at 320x240 rendered by the product
preview from the true layer, 4 threads, loaded machine:

| | train PSNR | holdout PSNR | time |
|---|---|---|---|
| grey start | 17.61 | 17.61 | — |
| SH0, 50 rounds lr=0.1 | 41.56 | **37.91** | 11.8s |
| SH0, 80 rounds lr=0.08 | 49.78 | 39.88 | ~19.5s |
| SH1, 30 rounds lr=0.15 | 37.30 | 35.50 | 8.5s |

Held-out renders vs reference (sRGB): hold0 PSNR
19.29 -> 31.04, hold1 21.42 -> 38.90; alpha IoU 1.0000
both (geometry fixed, silhouette unchanged by design).

Calibre honesty: references come from the same renderer
and exact geometry/cameras, so these numbers bound the
solver, not photo fitting. They are not comparable to
the study prototype's 10.09 -> 26.28 dB (textured head,
its own setup) and do not claim it.

## Residuals (honest)

- Colour only: geometry, opacity, scale, rotation and
  cameras are not fitted; wrong geometry/cameras will
  fit colour to the wrong places. No densification,
  no photo training, no camera solve.
- No occlusion-aware weighting beyond the renderer's
  own transmittance; background is the fixed preview
  background (0.12,0.12,0.14 linear), reference photos
  with a different background will bias edge splats.
- Cost is tile forward+backward per view per round
  (~0.24s/round here at 16k splats 320x240 4 threads);
  the 65k-splat teapot layer at 640x480 will be roughly
  an order of magnitude slower per round. Projection
  cache is 16 views; more views than that re-project.
- Adam step size is in coefficient units; very dark or
  saturated targets (colour near the max(0,.) clamp)
  converge slower, and clamped-dead channels get no
  gradient until other views lift them.
