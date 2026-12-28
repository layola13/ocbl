# Head organ constraints

Machine-readable form: `head-constraints.json` (same directory).
Defaults are encoded in `Implicit.face_defaults`
(`src/implicit.ml`); detection thresholds in
`ellipse_symmetry_report` / `face_check_report`, surfaced by
`mv_score`. Coordinates: face toward -y, z up, origin at head
centre. Ratios are normalised by head width `W` / height `H`
(silhouette bbox unless stated). Defaults/thresholds now come from the user-supplied
76-item measurement of the robot-head reference
(2026-12-28, head_w=1; see measured section below and
`measured_2026_12_28` in the JSON), superseding the
classical 三庭五眼 approximations where they differ
(notably ear position).

| organ | parameter | default | range | relation |
|---|---|---|---|---|
| skull/face | head_w, head_h, head_d | 0.18, 0.2444, 0.2239 m | H/W 1.358 meas, D/W 1.244 | silhouette ellipse_residual < 0.10 frontal |
| eyes | eye_spacing (centres, IPD) | 0.412 W | 0.30-0.50 W | centres at ±0.206 W, dy < 0.02 H, midpoint offset < 0.035 W (asymmetry tol) |
| eyes | eye_w, eye_h | 0.181 W, 0.066 W | eye_w 0.13-0.24 W | intercanthal 0.254 W = 1.40 eye_w; five-eye 0.104/0.181/0.254/0.181/0.135 |
| eyes | eye_depth, eye_z | 0.078 W, +0.018 W | - | socket depth brow-to-cornea meas; pupil near head centre height |
| brows | brow length, brow z | 0.311 W, eye_z+0.117 W | - | interbrow 0.124 W; length 1.72*eye_w |
| nose | nose_len (eye line to base) | 0.282 W | eye_nose 0.15-0.27 H | glabella-to-subnasale 0.389 W (middle third) |
| nose | nose_h (protrusion), nose_w | 0.088 W, 0.197 W | nose_w 0.14-0.26 W | side length 0.311 W, tip angle 105.7 deg, nasolabial 122.0 deg; nostrils hard mirror symmetry ±0.035 W |
| mouth | mouth_w | 0.332 W | 0.25-0.42 W | halves 0.162/0.170; lips upper 0.052 W lower 0.067 W |
| mouth | mouth_z, mouth_arc, mouth_depth | -0.404 W, 0.25, 0.052 W | nose_mouth 0.07-0.14 H | nose-base to mouth centre 0.140 W; E-line upper -0.022 lower -0.014 |
| ears | ear_h, ear_w, ear_z | 0.290 W, 0.091 W, -0.176 W | ear_h 0.21-0.37 W | MEASURED: top y +0.049 / bottom +0.339 rel pupil (below pupil/nose base) - do NOT force ear-top=brow |
| cheekbones | cheek_w, bizygomatic | 0.088 W, 0.855 W | - | forehead temples 0.736 W, jaw 0.767 W |
| jaw/chin | chin_h (half) | 0.104 W | - | full chin height 0.207 W; chin protrusion -0.041 W vs subnasale vertical |
| forehead/hairline | hair_h (opt-in) | 0 | - | forehead h 0.358 W, face length 1.161 W, tilt 16.2 deg |
| neck/shoulders | neck_r (opt-in) | 0 (meas radius 0.318 W) | neck w 0.637 W | capsule from z=-0.42 H down |
| symmetry | mirror IoU frontal | - | warn < 0.90 | half-area ratio warn outside 0.87-1.15; half-width tol ±0.035 W |
| proportions | eye_spacing, eye_nose, nose_mouth, nose_len, mouth_width vs reference | meas 0.412/0.208/0.103/0.311/0.332 | warn deviation > 20% or outside meas ranges | falls back to measured reference when no ref landmarks |

Detection (`mv_score`): `ellipse_residual`, `symmetry` +
`half_face_warn`, `eyes`/`ears` presence + symmetry
(`eyes_warn`/`ears_warn`), `proportions` per-item model vs
reference deviation (`proportions_warn`). Without landmarks
the face check is INVALID, never silently OK.

Parametric generation: `part | face(...)` with every
parameter above overridable by name; features combine with
the base SDF via smin/smax at small `k` (default 0.004 m).

## Measured reference (2026-12-28, 76 items)

User-supplied measurement, front + 90° left view (512×512
panels), origin at pupil midpoint, +y down, R = subject
right. Basis head_w = 1.000 (193.0 px), IPD 0.412,
head_h/head_w 1.358; mm anchored on IPD = 62.0 mm
(0.7796 mm/px, estimates: head 150.5 × 204.3 mm).
Full machine-readable table: JSON `measured_2026_12_28`
(all 76 items incl. L/R halves and side angles).

Key values (rel head_w): IPD 0.412; eye 0.181×0.067/0.065;
intercanthal 0.254; outer 0.617; brow len 0.306/0.316,
brow-to-pupil 0.117, interbrow 0.124; nose w 0.197,
glabella-subnasale 0.389, philtrum 0.088, nose-mouth
0.140; mouth w 0.332, lips 0.052/0.067, chin h 0.207;
forehead 0.736×0.358; bizygomatic 0.855; jaw 0.767;
face length 1.161; three-thirds 0.358/0.389/0.415
(30.8/33.5/35.7%); five-eye 0.104/0.181/0.254/0.181/0.135
(sum = bizygomatic); ear 0.290×0.088/0.093, top y +0.049,
bottom y +0.339 rel pupil; neck w 0.637. Side: nose
protrusion 0.088, length 0.311, tip angle 105.7°,
nasolabial 122.0°, forehead tilt 16.2°, brow ridge
+0.005, socket depth 0.078, E-line lips -0.022/-0.014,
chin -0.041, head depth 1.244, ear-to-occiput 0.658,
ear-to-cornea 0.508, ear profile w 0.259.

Cautions: left half wider by 0.018-0.039 (2-3° yaw or
natural asymmetry) → half-width tolerance ±0.035.
Ear top sits BELOW the pupil line and ear bottom below
nose base: use measured ear position, never the
ear-top=brow / ear-bottom=nose-base rule (it would raise
the ear 0.06-0.15).

Function list (construct/measure/detect/validate/fit) and hard/soft constraint split: `head-functions.md`.

Nostrils are mirror-symmetric (hard constraint): position, size and shape mirrored within ±0.035 W; parametric nose generates alae/nostrils as a mirrored pair; detection warns on single-side missing or asymmetry (`nostrils_warn`).

Eyeballs are complete convex ellipsoids (hard constraint): socket subtraction must not cut into the eyeball body and surface curvature stays positive - never a deflated-ball dent. Parametric generation hard-unions eyeballs last (plain min, no smin); detection compares eye-centre surface depth vs surrounding annulus and warns on concavity (`eye_l_convex_warn`/`eye_r_convex_warn`).

## Extended constraint checklist (2026-12-28, user asked what was missing)

Status: have = generated by `face()` and/or checked in
`mv_score`; partial = landmark check only, geometry not
generated/verified; missing = no generation, check warns
MISSING when landmarks absent. Every item warns, none is
silently OK.

| constraint | generation | detection | status |
|---|---|---|---|
| eyeball convex sphere, hard union last | sphere r=0.42 eye_w | eye_*_convex bulge front-surface | have |
| eyelid wrapping eyeball | socket rim only | eyelids pair symmetry | partial |
| lash line | - | lashes pair symmetry | partial |
| iris/pupil concentric + symmetric | - (no colour geometry) | irises/pupils pair + iris_*_concentric | partial |
| brow mirror | mirrored capsules | brows pair | have |
| nose bridge curvature continuity | bridge capsule | nose_bridge_profile angle | partial |
| alae mirror | mirrored spheres | alae pair | have |
| nostril mirror | mirrored subtraction | nostrils pair | have |
| lip closure line | mouth slot + lips | lip_closure midline | partial |
| philtrum | - | philtrum midline | partial |
| mouth corner mirror | arc symmetric | mouth_corners pair | have |
| teeth/oral cavity not exposed/intersecting | closed mouth default | teeth warn if landmarks present unverified | partial |
| jawline continuity | chin ellipsoid only | jawline angle | partial |
| chin centred | centred ellipsoid | chin midline | have |
| cheekbone-temple transition | cheek ellipsoids | cheeks/temples pair + cheek_temple angle | partial |
| forehead curvature | base ellipsoid | forehead angle | partial |
| hairline | hair cap opt-in | hairline midline | partial |
| ear mirror + inner ear | mirrored outer+inner subtraction | ears + ear_inner pair | have |
| head-neck transition | neck capsule opt-in | neck midline + neck_shoulder angle | partial |
| shoulder line | - | shoulders pair | partial |
| occiput | base ellipsoid | occiput midline | partial |
| skin smooth, no self-intersection | smin small k | NOT checked (needs tri-tri test) | missing |
| watertight manifold, genus | remesh cleanup | mesh_integrity nonmanifold_edges/euler/genus | have |
| left/right mirror total | mirrored generation | symmetry mirror IoU + half-area | have |
| scale/units (metres) | defaults in m | scale_units height range | have |
| proportions vs measured 76 | measured defaults | proportions per-item deviation | have |
| ellipse silhouette / half-face | - | ellipse_residual + half_face_warn | have |

Missing/partial next: eyelid/lash/iris geometry, philtrum
ridges, teeth/oral cavity model, jawline/forehead/neck
profile generation, self-intersection test.

## Coordinate system, definitions, provenance (user 5-point, 2026-12-28)

### 1. Coordinates and definitions
Model space: **x = left/right** (subject right = -x in
front view), **z = height** (up), **y = depth** (face
toward -y, occiput +y). Origin x=0 is the mid-sagittal
plane; all ratios normalised by head width **W = 1**
(unit conversion: value_m = value_rel * W_m; W_m from
silhouette skull width excluding hair/shoulders, stated
per run). Ear top/bottom are **z** values: measured
image y +0.049/+0.339 below pupil converts to
z = z_pupil - 0.049W / z_pupil - 0.339W.
**IPD** = pupil-centre to pupil-centre distance (0.412W).
**Intercanthal distance** (eye spacing in the five-eye
sense, 内眦距) = inner canthus to inner canthus (0.254W)
-- not IPD. Algebraic closure (must hold exactly):
five-eye segments 0.104+0.181+0.254+0.181+0.135 = 0.855
= bizygomatic width; IPD = intercanthal + eye_w
(0.254+0.181 = 0.435 vs measured IPD 0.412: residual
-0.023, recorded, pupils sit medial of eye centres);
outer canthal = intercanthal + 2*eye_w = 0.616 vs
measured 0.617 (closure residual +0.001).
Angles are defined by their constituent segments:
nasal tip angle between dorsum line (nasion->tip) and
columella line (tip->subnasale), 105.7 deg; nasolabial
between columella and philtrum line (subnasale->upper
lip), 122.0 deg; forehead tilt between glabella->
hairline segment and vertical, 16.2 deg backward.
E-line = nose-tip to chin (pogonion) segment; lip
distance signed: negative = behind the line (toward
+y), upper -0.022W, lower -0.014W. Chin protrusion
signed vs subnasale vertical: negative = behind.

### 2. Measurement provenance and tolerance
Each of the 76 items records: name, target landmark
pair, unit (rel W / mm anchored / deg), view (front /
90deg left), keypoints, confidence, soft tolerance,
hard threshold, check method -- machine-readable in
`head-constraints.json` + `demos/head/measured-76.json`.
Tolerance floor from pixel quantisation: 1.72 mm/px at
ortho_h 0.44/256px, i.e. ~0.010W per px at W=0.165m;
soft tolerance = max(repeat-annotation spread, 2px
= 0.021W); hard threshold = soft tolerance x2.5 or the
measured asymmetry bound +-0.035W, whichever larger.
Items without repeat annotation are soft constraints
only, never hard gates. Depth quantities (nose
protrusion, socket depth, E-line, head depth, ear x)
trace to the side view only; front view cannot verify
them.

### 3. Hard alarm list (gate, any true = fail)
Camera/scale/coordinate sanity (`views_gate`: 16 views,
ortho_h metres, align scale 0.5-2, |tx|,|ty| <= 0.1m);
holdout contamination (holdout views evaluation-only,
never trained: multiview/csg_fit skip holdout);
half-width asymmetry > 0.035W; paired-organ asymmetry
(eyes/ears/nostrils/brows/alae/mouth corners/cheeks/
temples/jaw/iris/pupil/eyelid/lash/ear-inner/shoulders);
missing eye/ear (or any paired organ); SDF NaN / empty
mesh / degenerate faces (`degenerate_faces`); eyeball
intersection/dent (`eye_*_convex_warn`); teeth through
lip (teeth landmarks present = unverified warn);
self-intersection (missing check, see checklist);
non-manifold / non-watertight / bad normals
(`mesh_integrity` nonmanifold_edges > 0); genus target:
**genus 0** for a head with nostril dimples (blind
pits, not through-holes); each through-hole (ear canal
modelled open, mouth cavity open) adds +1 and must be
declared. Undeclared genus != 0 warns.

### 4. Soft regularisation (never gates)
L = w_iou*(1-IoU_train) + w_ch*chamfer_px/10
  + w_lm*landmark_RMSE_px/10
  + w_prop*sum_i ((r_i - r_i_meas)/tol_i)^2
  + w_sym*(1 - symmetry) + w_grad*(1 - grad)
  + w_vol*|vol - vol_ref|/vol_ref
Suggested weights: w_iou 1.0, w_ch 0.3, w_lm 0.5,
w_prop 0.2, w_sym 0.3, w_grad 0.2, w_vol 0.1.
Hard constraints are gates only and never enter L;
soft terms never override a hard alarm.

### 5. Acceptance
Train IoU >= 0.946 and holdout IoU >= 0.891 (reference
pipeline level); holdout evaluated only, never fitted.
Report 2D error in px (chamfer, landmark RMSE) and 3D
normalised error (rel W) with overlay image. Mesh:
connected components = 1, genus as declared above,
minimum wall thickness stated, face-count cap stated
per run, simplification Hausdorff distance reported.
Human/Jev score is ranking only, never a gate.
Reproducibility: fixed seed, input file hashes,
parameter list, and output hashes recorded per run;
change one constraint class per iteration.
