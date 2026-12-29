# MPFB character plugin

MakeHuman/MPFB2 CC0 white-model head (head+neck/shoulders,
face -y, metres) as a usable plugin closed loop for AI
callers. Data is CC0 (see `demos/assets/mpfb/LICENSE.ASSETS.md`);
MPFB code is GPL and was not copied.

## Quick start

```pipe
head = mpfb_face(preset="young_asian_female", eyes=1, brows=1,
                 hair="ponytail",
                 face="nose.width=0.2,chin.height=0.3",
                 macro="weight=0.4",
                 expr="smile", intensity=0.8) | mpfb_validate()
```

Export OBJ: `bob eval --out hero.obj examples/mpfb_character.pipe`

## Surface

| Step | Call |
|---|---|
| Preset (age/race/sex) | `preset="young_asian_female"` — 30 names: baby/child/young/middleage/old x caucasian/african/asian x female/male |
| White model | `mpfb_face(...)` standalone or as a pipe op; `scale=`, `at=` |
| Macro sliders | `macro="gender=0,age=25y,weight=0.4,muscle=0.5,height=0.5,proportions=0.5,cupsize=0.5,firmness=0.5,african=0,asian=1,caucasian=0"` — overrides preset sliders |
| 108 face params | `face="nose.width=0.2,chin.height=0.3"` — names/ranges from the catalog |
| Expression | `expr="neutral\|smile\|grin\|sad\|angry\|surprised\|frown"`, `intensity=0..2` |
| Expression units | `units="eye-left-closure=1,mouth-open=0.5"` — 34 MPFB units x 3 races shipped under `targets/expression/`, blended by race weights; unknown unit is a loud error |
| Jaw / gaze | `jaw_open=0..1` (lower-face skin rotates about the ear axis + lower teeth/tongue drop), `gaze_yaw=+-45`, `gaze_pitch=+-35` degrees (eyeball+iris rotate in socket) |
| Assembly switches | `eyes=1`, `brows=1`, `hair="none\|cap\|ponytail\|long"`, `hairline=-1..1`, `teeth=1`, `tongue=1`, `cavity=1`, `mouth_open=0..1` (independent pieces, no CSG) |
| Pose library | `pose="neutral\|nod\|look_up\|look_down\|turn_left\|turn_right\|tilt_left\|tilt_right\|jaw_open\|look_left\|look_right"` — whole-head rotation about the neck pivot; jaw_open/look_* drive the jaw/gaze articulation |
| Rig export | `mpfb_rig(path="rig.json", preset=..., ...)` — bones neck/head/jaw/eye_l/eye_r + normalised per-vertex weights JSON; skin weights are the real CC0 standard-rig weights (head/jaw/eye.L/eye.R/neck01-03+spine01 mapped), assemblies get anatomical zone weights |
| Diffuse slot | `diffuse="skin.png"`, `roughness=0.6` — TRUE MakeHuman UV layout on skin faces (face-corner vt, 376 seam corners resolved), so an MPFB-layout diffuse aligns; assemblies fall back to the cylindrical head unwrap. OCaml: `Mpfb.skin_face_uv`, `Mpfb.diffuse_sample`, `Mpfb_character.export_obj` (OBJ with vt + .mtl) |
| Catalog (AI discovery) | `mpfb_catalog()` prints JSON; `mpfb_catalog(path="catalog.json")` writes it |
| Constraint validation | `part \| mpfb_validate()` prints JSON: head width, symmetry RMS, chin/neck fusion ratio, boundary edges, each measured + target + warn |
| Save character | `save_character("hero.json", preset=..., face=..., ...)` |
| Load character | `hero = load_character("hero.json")` |

Character JSON v1: every field optional; unknown fields,
bad types, unknown preset/face/macro/expression/hair values
are loud errors. See `examples/mpfb_character.json`.

## Honest residuals

- Age coverage complete: race + universal macro targets
  for baby/child/young/old (middleage interpolates) are
  shipped in `demos/assets/mpfb/targets`, converted from
  the upstream MakeHuman CC0 macro pack to head-subset
  indices; all 30 presets resolve.
- Breast (216), height (144) and proportions (108) macro
  families are shipped as head-subset conversions of the
  upstream MakeHuman CC0 targets (each file carries its
  source path); cupsize/firmness/height/proportions
  sliders resolve with no skip warning.  Their sculpt
  mostly acts below the head cut, so on this head+shoulders
  mesh the visible effect is the neck/shoulder part.
- Expression units: all 34 MPFB units x african/asian/
  caucasian are shipped and blended by race weights via
  `units=`.  Named expression presets still compose detail
  targets.
- Hair is our own strand-ribbon direction field (scalp
  flow + gravity droop, hairline parameter, cap/long/
  ponytail with segmented bend), not groomed strands;
  use `fur()` for finer strand detail.
- Diffuse on the skin uses the true MakeHuman UV layout
  (CC0 base mesh vt); only assembly pieces (eyes/brows/
  hair/mouth) fall back to the cylindrical head unwrap,
  so a diffuse painted for the skin will not align on
  those pieces.
- In-plugin validation is a named subset; the full
  76-item referee remains `bench/head2/validate_morph.py`.
- Teeth (upper/lower, 68 verts each) and tongue (226)
  are the real CC0 helper meshes from the base mesh,
  morph-carried and jaw-rotated; the cavity shell is
  still a parametric dark ellipsoid (no CC0 cavity
  asset).  Skin rig weights are the real CC0
  standard-rig weights; jaw/gaze articulation is still
  analytic rotation, not MPFB rig skinning.

## Tests

`tests/mpfb_character_test.ml` (build line in its header):
supported-preset honesty, assembly build, face+macro+expr
composition, red probes for every illegal value, save/load
round trip with identical mesh, catalog, validator.
