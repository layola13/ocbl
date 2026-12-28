# MPFB fitting thread 6/8 — diff-driven parameter iteration

User workflow implemented in `diff_loop.py`:
1. **White-model skin (no eyes)** — morph weights fit to black/white
   silhouette IoU over train views (`bench/head2/views`, holdout reported only).
2. **Install eyes** — eyeball spheres; eye params (IPD scale, radius scale,
   height) fit to measured-76 (IPD 0.412W, eye width 0.181W) + silhouette.
3. **Install brows** — brow ellipsoids; params fit to measured-76
   (length 0.311W, 0.117W above pupil, interbrow 0.124W).
4. **DIFF loop** — joint coordinate descent on all params,
   loss = (1 − IoU) + 0.3·normal-map diff (when an aligned reference
   normal map is supplied) + 0.5·measured-76 penalty; loops to IoU
   target 0.946 or max rounds. Jev review remains a separate gate.

Presets (`PRESETS` in diff_loop.py): age young/adult/old, sex female/male,
race caucasian/asian/african macro starting weights, applied by
target-name substring — real MPFB macro targets plug in unchanged.

`fit_morph.py`: base OBJ + `.target` dir (MakeHuman format
`vidx dx dy dz`) → weights in [0,1], measured-76 landmark penalty hook,
fitted OBJ out. Silhouette by vertex splatting; splat IoU of iter20
0.8879/0.8728 vs exact 0.8961/0.8707 (close, consistent for fitting).

## Verification (synthetic, no external data)
- Recovery test (`recovery_test.py`): ground-truth weights
  [0.6,0.4,0.8,0.5,0.7] → silhouettes → fit from zero recovered
  [0.625,0.375,0.75,0.5,0.75], max |Δw| = 0.05, IoU vs GT
  train 0.9960 / holdout 0.9966. Optimiser + diff loss work.
- Full stage pipeline on iter20 + synthetic morphs: skin IoU 0.8874,
  eyes/brows installed inside silhouette (no IoU change, correct),
  diff loop converged, final splat IoU 0.8879/0.8728. Synthetic morphs
  are one-sided and iter20 is already fitted, so no gain expected here;
  real morph targets are the missing input.
- Plaster: `diff_plaster.png`, side-by-side `plaster_compare.png`
  (iter20 top, diff-fitted white-skin+eyes+brows bottom).

## Blocker — real MPFB data
MPFB2 was cloned to `~/workspace/mpfb-fit/mpfb2` but the clone failed an
execution-risk check; per system notice its content must not be loaded,
copied into the repo, or processed until the user personally confirms.
So no real base mesh / `.target` weights were fitted in this thread.
Once confirmed (or another thread lands CC0 data in-repo), run:
`fit_morph.py --base <base.obj> --targets <targets/> --out fitted.obj`
then `diff_loop` stages with preset start; expected first real numbers:
skin IoU, eye/brow measured errors, plaster sheet.
