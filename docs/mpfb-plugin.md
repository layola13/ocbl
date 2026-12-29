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
| Jaw / gaze / blink | `jaw_open=0..1` (lower-face skin linear-blend skinned by the real CC0 jaw weights about the ear axis + lower teeth/tongue drop), `gaze_yaw=+-45`, `gaze_pitch=+-35` degrees (eyeball+iris eye-bone skinned in socket; lids/lashes do not follow gaze), `lid_close=0..1` blink (lid margins slide over the eyeball sphere about the horizontal eye axis and meet at 1, lashes follow the upper margin, eyeball bit-identical) |
| Assembly switches | `eyes=1` (eyeball+iris+eyelid shells+lash strands, `lash_length=0..2`), `brows=1` (strand ribbons on the brow direction field, `brow_width=0.3..2.5`), `hair="none\|cap\|short\|ponytail\|long"`, `hairline=-1..1`, groom parameters uniform across styles: `hair_density=0.25..3` (root density), `hair_noise=0..1` (deterministic hash-seeded direction-field perturbation: length/dir/tip wander, reproducible), `hair_subdiv=1..3` (ribbon segment subdivision), `teeth=1`, `tongue=1`, `cavity=1` (parametric oral cavity: palate/cheek/throat rings), `mouth_open=0..1` (independent pieces, no CSG) |
| Pose library | `pose="neutral\|nod\|look_up\|look_down\|turn_left\|turn_right\|tilt_left\|tilt_right\|jaw_open\|look_left\|look_right\|blink"` — whole-head rotation about the neck pivot; jaw_open/look_*/blink drive the jaw/gaze/lid articulation |
| Rig export | `mpfb_rig(path="rig.json", preset=..., ...)` — bones neck/head/jaw/eye_l/eye_r + normalised per-vertex weights JSON; skin weights are the real CC0 standard-rig weights (head/jaw/eye.L/eye.R/neck01-03+spine01 mapped), assemblies get anatomical zone weights |
| Diffuse slot | `diffuse="skin.png"`, `roughness=0.6` — TRUE MakeHuman UV layout on skin faces (face-corner vt, 376 seam corners resolved), so an MPFB-layout diffuse aligns; assemblies carry parametric UV (hair/brow/lash strand u-across v-along, eyeball spherical + iris disc, teeth dental-arch arc length, tongue longitudinal/across, cavity ring u-around v-depth). OCaml: `Mpfb.skin_face_uv`, `Mpfb.face_with_uv`, `Mpfb_character.build_with_uv`, `Mpfb.diffuse_sample`, `Mpfb_character.export_obj` (OBJ vt on every face + .mtl). The generic bob OBJ exporter carries vt on every mesh too (`Export.obj_with_uv`: part face-corner UVs when present, planar bbox-axis projection otherwise), and MPFB parts always carry their UV soup, so `bob eval --out hero.obj` keeps the true skin UV with or without a diffuse |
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
  flow + gravity droop, hairline parameter, cap/short/
  long/ponytail with segmented bend) with groom
  parameters (root density, deterministic noise
  perturbation, ribbon subdivision), not groomed
  individual strands; use `fur()` for finer detail.
- Diffuse on the skin uses the true MakeHuman UV layout
  (CC0 base mesh vt); assembly pieces carry their own
  parametric UV (strand/spherical/disc/bbox/ring), so a
  diffuse painted for the skin layout will not align on
  those pieces -- they need their own texture space.
- In-plugin validation is a named subset; the full
  76-item referee remains `bench/head2/validate_morph.py`.
- Teeth (upper/lower, 68 verts each) and tongue (226)
  are the real CC0 helper meshes from the base mesh,
  morph-carried and jaw-rotated; the cavity is a
  parametric oral-cavity surface (palate vault, cheek
  walls, throat rings, floor jaw-following; no CC0
  cavity asset).  Skin rig weights are the real CC0
  standard-rig weights and jaw/gaze articulation is
  linear-blend skinning by those weights (weight-0
  skin bit-identical; analytic falloff kept only as a
  differential reference, RMS < 1 cm at jaw=1).
- Brows are strand ribbons on a direction field and
  eyes carry eyelid shells + lash strands, all
  parametric (no groomed-strand data).  Lids blink
  (`lid_close`, margins meet, eyeball still); teeth UV
  is dental-arch arc length and tongue UV
  longitudinal/across, both parametric (the packed
  CC0 helper carries no upstream vt).

## Tests

`tests/mpfb_character_test.ml` (build line in its header):
supported-preset honesty, assembly build, face+macro+expr
composition, red probes for every illegal value, save/load
round trip with identical mesh, catalog, validator.
