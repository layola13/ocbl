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
| Assembly switches | `eyes=1`, `brows=1`, `hair="none\|cap\|ponytail"`, `teeth=1`, `tongue=1`, `cavity=1`, `mouth_open=0..1` (independent pieces, no CSG) |
| Pose library | `pose="neutral\|nod\|look_up\|look_down\|turn_left\|turn_right\|tilt_left\|tilt_right"` — whole-head rotation about the neck pivot |
| Rig export | `mpfb_rig(path="rig.json", preset=..., ...)` — bones neck/head/jaw/eye_l/eye_r + normalised per-vertex weights JSON |
| Diffuse slot | `diffuse="skin.png"`, `roughness=0.6`, `center=(x,y,z)` — head-unwrap UVs + skin material, same path as `texture()` |
| Catalog (AI discovery) | `mpfb_catalog()` prints JSON; `mpfb_catalog(path="catalog.json")` writes it |
| Constraint validation | `part \| mpfb_validate()` prints JSON: head width, symmetry RMS, chin/neck fusion ratio, boundary edges, each measured + target + warn |
| Save character | `save_character("hero.json", preset=..., face=..., ...)` |
| Load character | `hero = load_character("hero.json")` |

Character JSON v1: every field optional; unknown fields,
bad types, unknown preset/face/macro/expression/hair values
are loud errors. See `examples/mpfb_character.json`.

## Honest residuals

- Shipped CC0 subset carries young race targets only
  (asian/african/caucasian female, asian male) plus 6
  universal macro targets. Presets needing baby/child/old
  race targets fail loudly; `mpfb_catalog()` lists
  `supported_presets` vs all 30 names. Completing age
  coverage needs the upstream CC0 macro target pack added
  to `demos/assets/mpfb/targets`.
- Breast/height/proportions macro families are not in the
  shipped subset: those sliders are skipped with a named
  warning (they act below the head cut / on body
  proportions), never silently.
- Expression presets compose shipped detail targets;
  missing detail targets are named in warnings. Full MPFB
  expression units are not in the subset.
- Hair is a parametric cap/ponytail assembly switch, not a
  strand hairstyle; use `fur()` for strand detail.
- Diffuse uses the cylindrical head unwrap; alignment is
  controlled by `center=`/`scale=` anchor frame, not by
  MPFB's original UV layout.
- In-plugin validation is a named subset; the full
  76-item referee remains `bench/head2/validate_morph.py`.
- Teeth/tongue/cavity are parametric assemblies anchored
  at the measured mouth, not MPFB proxy assets; rig
  weights are analytic falloffs, not MPFB skin weights;
  poses rotate the whole head (no jaw/eye articulation
  yet — jaw/eye bones are exported for downstream use).

## Tests

`tests/mpfb_character_test.ml` (build line in its header):
supported-preset honesty, assembly build, face+macro+expr
composition, red probes for every illegal value, save/load
round trip with identical mesh, catalog, validator.
