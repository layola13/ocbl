# Morph head constraint validation (MPFB thread 7/8)

AI-callable interface: `bench/head2/validate_morph.py`

```
python3 bench/head2/validate_morph.py MESH.obj [--json] [--W 0.165]
    [--axes x,y,z] [--landmarks lm.json]
```

- Exit 0 = no hard alarm, 1 = at least one `*_warn`, 2 = bad input.
- `--json` emits `{mesh, W, checks:[{name,value,target,unit,warn,note}],
  warn_count, warns, ok}` — every check is a measured value on the mesh,
  never a parameter-list claim; unsampled windows warn as missing.
- Frame after axis mapping: x left-right, y depth (front = -y), z up.
  Default matches iter20/21 (W=0.165 m). Raw MakeHuman/MPFB export
  (x left-right, y up, z front): `--axes x,-z,y --W <head width>`, plus
  `--landmarks` overrides (`eye_z, eye_x, nose_tip_z, mouth_z, chin_z`,
  head-width units relative to nose tip) when the exporter knows them.
- Targets: measured-76 (`demos/head/measured-76.json`), head-width units.

Checks: per-eye socket depth (target 0.078W), eyelid wrap above/below,
lid rim step (bare sphere is smooth), eyeball convex bulge, socket rim
recess; nose protrusion 0.088W, tip angle 105.7°, nasolabial 122.0°,
bridge curvature, alae mirror RMS, nostril depression pair + symmetry;
lip closure seam recessed behind both lips, philtrum 0.088W, lip heights
0.052/0.067W, mouth-corner mirror RMS, E-line -0.022/-0.014W;
chin-neck submental recess (0.03-0.18W; below = fused column, above =
hollow under jaw), cervicomental angle, `chin_neck_fusion_warn`,
neck width 0.637W, jaw/neck width ratio.

Calibration evidence (2026-12-28): iter20.obj -> 10 warns incl.
`chin_neck_fusion_warn=true` (recess -0.075W), socket depth -0.023/-0.019W
(cornea in front of brow = bare ball), lip peaks not found; iter21.obj ->
11 warns, fusion cleared but submental recess 0.357W (hollow), nasolabial
169.9°. MPFB-axis remapped copy of iter20 gives identical results.
