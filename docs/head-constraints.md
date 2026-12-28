# Head organ constraints

Machine-readable form: `head-constraints.json` (same directory).
Defaults are encoded in `Implicit.face_defaults`
(`src/implicit.ml`); detection thresholds in
`ellipse_symmetry_report` / `face_check_report`, surfaced by
`mv_score`. Coordinates: face toward -y, z up, origin at head
centre. Ratios are normalised by head width `W` / height `H`
(silhouette bbox unless stated). Classical proportions:
三庭 (hairline-brow, brow-nose-base, nose-base-chin each
~H/3) and 五眼 (five eye widths across the face).

| organ | parameter | default | range | relation |
|---|---|---|---|---|
| skull/face | head_w, head_h, head_d | 0.18, 0.24, 0.20 m | H/W 1.15-1.55 | silhouette ellipse_residual < 0.10 frontal |
| eyes | eye_spacing (centres) | 0.40 W | 0.22-0.48 W | centres at ±eye_spacing/2, dy < 0.03 H, midpoint offset < 0.05 W |
| eyes | eye_w, eye_h | 0.20 W, 0.09 W | eye_w 0.12-0.28 W | 五眼: eye_w ≈ W/5, gap between eyes ≈ eye_w |
| eyes | eye_depth, eye_z | 0.012 m, +0.12 H | depth 0.004-0.025 | socket subtract + eyeball add, eyeball recessed |
| brows | brow_h, brow z | 0.018 H | - | brow z = eye_z + 0.9*eye_h, length ≈ 1.1*eye_w |
| nose | nose_len (eye line to base) | 0.28 H | eye_nose ratio 0.06-0.30 H | nose base ≈ -H/6 (三庭) |
| nose | nose_h (protrusion), nose_w | 0.028 m, 0.20 W | nose_w 0.12-0.30 W | tip lowest-forward point; alae at ±nose_w/2, nostrils under tip |
| mouth | mouth_w | 0.38 W | 0.18-0.55 W | corners ≈ under eye centres / alae |
| mouth | mouth_z, mouth_arc, mouth_depth | -0.30 H, 0.25, 0.010 m | nose_mouth 0.05-0.24 H | slot subtract along arc + lip capsules |
| ears | ear_h, ear_w, ear_z | 0.30 H, 0.13 W, -0.02 H | ear_h 0.18-0.42 H | x = ±W/2, top ≈ brow, bottom ≈ nose base; inner-ear subtract |
| cheekbones | cheek_w | 0.10 W | - | widest face point at z ≈ -0.08 H |
| jaw/chin | chin_h | 0.10 H | - | chin z ≈ -0.44 H, jaw tapers below cheekbones |
| forehead/hairline | hair_h (opt-in) | 0 | - | hairline z ≈ +H/6..+H/2, cap ellipsoid offset back |
| neck/shoulders | neck_r (opt-in) | 0 | neck_r 0.25-0.45 W | capsule from z=-0.42 H down, centred under skull |
| symmetry | mirror IoU frontal | - | warn < 0.85 | half-area ratio warn outside 0.80-1.25 |
| proportions | eye_spacing, eye_nose, nose_mouth, nose_len, mouth_width vs reference | - | warn deviation > 25% | each normalised by own head bbox |

Detection (`mv_score`): `ellipse_residual`, `symmetry` +
`half_face_warn`, `eyes`/`ears` presence + symmetry
(`eyes_warn`/`ears_warn`), `proportions` per-item model vs
reference deviation (`proportions_warn`). Without landmarks
the face check is INVALID, never silently OK.

Parametric generation: `part | face(...)` with every
parameter above overridable by name; features combine with
the base SDF via smin/smax at small `k` (default 0.004 m).
