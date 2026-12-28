# Head functions derived from measured data

Can the 76-item measurement (2026-12-28, head_w = 1,
`head-constraints.json: measured_2026_12_28`) be inverted
into functions and constraints? Yes — it pins defaults,
ranges and reference ratios. It does **not** by itself
determine depth fields the table never measured (socket
shape, hair volume, shoulder falloff); those stay
parameters with soft priors. Status column: `have` =
implemented in tree, `partial` = implemented in a
different shape, `proposed` = signature only.

Coordinate conventions: model space face toward -y, z up,
origin head centre; measured space origin pupil midpoint,
+y down, R = subject right. Conversion (head_w = W):
pupil z = +0.018W, so `z = 0.018W - y_meas`.

## 1. Construct — parametric face

### `face(...)` — have (`part | face(...)`, `Implicit.face_defaults/face_ops`)

```
face(head_w, head_h, head_d, eye_spacing, eye_w, eye_h,
     eye_depth, eye_z, brow_h, nose_len, nose_h, nose_w,
     mouth_w, mouth_arc, mouth_depth, mouth_z,
     ear_h, ear_w, ear_z, cheek_w, chin_h,
     hair_h, neck_r, at, k, cell) -> part
```
Input: base part (SDF/mesh) + named scalars (metres).
Output: part with eye sockets+eyeballs, brows, nose
bridge/tip/alae/nostrils, mouth slot+lips, ears+inner
ear, cheekbones, chin, optional hair/neck, combined by
smin/smax at small `k`.
Defaults fixed by measurement (×head_w unless noted):
head_h 1.358, head_d 1.244, eye_spacing 0.412 (IPD),
eye_w 0.181, eye_h 0.066, eye_depth 0.078 (socket
brow-to-cornea), eye_z +0.018, brow length 0.311 at
eye_z+0.117 (formula 1.72·eye_w, +0.646·eye_w),
nose_len 0.282 (pupil-to-base; glabella-subnasale
0.389), nose_h 0.088 (protrusion), nose_w 0.197,
mouth_w 0.332, mouth_z -0.404, mouth_depth 0.052
(upper lip), ear_h 0.290, ear_w 0.091, ear_z -0.176
(centre 0.194 below pupil), cheek_w 0.088
(bizygomatic 0.855), chin_h 0.104 (half of 0.207).
Not measured → free/soft: brow_h (thickness), mouth_arc,
hair_h, neck_r (measured radius 0.318 when enabled), k.

### `face_params_of_measured(scale_m)` — proposed
```
face_params_of_measured(head_w_m) -> face_params
```
Pure scaling of the table above; the single place the
76 items enter construction, so re-measurement updates
one function. Today the constants live in
`face_defaults` with the same values.

## 2. Measure — extract the same table from a model/image

### `measure_front(mask, landmarks) -> measured_front` — partial
```
measure_front : mask -> (name * (x,y)) list -> (string * float) list
```
Output: the front subset of the 76 keys, normalised by
silhouette head width: IPD, eye w/h L/R, intercanthal,
outer, brow len/height/interbrow, nose w/length,
philtrum, mouth w, lips, chin, forehead, bizygomatic,
jaw, face length, three-thirds, five-eye, ear len/w/
top-y/bottom-y, neck, L/R halves.
Fixed by: key names + normalisation basis (head_w=1,
pupil origin) from the measured table.
Partial today: `mv_score` proportions compute only
eye_spacing/eye_nose/nose_mouth/nose_len/mouth_width
from landmarks; full extraction needs inner/outer eye,
brow, ear and contour-width landmarks.

### `measure_side(mask, landmarks) -> measured_side` — proposed
Output: side keys — nose protrusion/length, tip angle
105.7°, nasolabial 122.0°, forehead tilt 16.2°, brow
ridge +0.005, socket depth 0.078, E-line lips
-0.022/-0.014, chin -0.041, head depth 1.244,
ear-to-occiput 0.658, ear-to-cornea 0.508, ear profile
w 0.259. Angles need tangent landmarks (nose dorsum,
columella, philtrum); without them return INVALID per
item, never a guessed angle.

## 3. Detect — presence / gross-failure alarms

### `detect_ellipse_symmetry(views, mesh) -> report` — have
```
ellipse_symmetry_report : views -> tris -> string list
```
Per-view ellipse residual; near-frontal mirror IoU +
half-area ratio; `half_face_warn`.
Thresholds from measurement: half-width asymmetry
0.018-0.039 → tolerance ±0.035W → warn symmetry < 0.90
or half-area ratio outside [0.87, 1.15].

### `detect_organs(landmarks) -> report` — have
```
face_check_report : views -> tris -> landmarks option -> string list
```
Eyes/ears/nostrils present + dy/midpoint/spacing/size
symmetry, `eyes_warn`/`ears_warn`/`nostrils_warn`
(nostrils: hard mirror symmetry of position/size/shape); no landmarks → INVALID.
Thresholds: dy > 0.02H, midpoint offset > 0.035W
(asymmetry tolerance), L/R size ratio > 1.25 (measured
eye w equal, ear w 0.088/0.093).

### `detect_proportions(landmarks, reference?) -> report` — have
Model ratios vs reference landmarks, else vs measured
reference {eye_spacing 0.412, eye_nose 0.208,
nose_mouth 0.103, nose_len 0.311, mouth_width 0.332}
(H-normalised where noted). Warn deviation > 20% or
outside measured ranges (below), naming each item.

## 4. Validate — constraint checking

### `validate_head(measured, constraints) -> violations` — proposed
```
validate_head : (string * float) list -> constraint list
             -> (string * float * float * float) list
                 (* item, value, lo, hi *)
```
Input: `measure_front`/`measure_side` output.
Output: every hard-constraint violation with amount;
empty = pass. Missing measurement = violation
(`MISSING`), never silently OK — same rule as
`face_check_report` INVALID.

## 5. Fit — optimise parameters to targets

### `fit_params(prims, views, landmarks, ...)` — have (generic)
Existing bounded-parameter fitter (soft silhouette +
landmark + overlap + regularisation). With `face(...)`
named params as the prim surface it becomes face
fitting; measured defaults are the start point and
measured ranges the bounds.

### `fit_face(views, landmarks, measured_target?) -> face_params * report` — proposed
```
fit_face : views -> landmarks -> face_params
        -> face_params * (string * float) list
```
Loss = silhouette IoU/chamfer (black/white hard metric)
+ landmark reprojection + soft-constraint penalties
(below). Output fitted params + per-item deviation from
measured table, so a fit that trades proportion for
silhouette is visible, not hidden in one score.

## Constraints

### Hard (violation = reject/warn, from measured ranges)
| constraint | bound | measured basis |
|---|---|---|
| eye_spacing | 0.30-0.50 W | IPD 0.412 |
| eye_w | 0.13-0.24 W | 0.181 |
| eye_nose | 0.15-0.27 H | 0.282W / 1.358 |
| nose_mouth | 0.07-0.14 H | 0.140W / 1.358 |
| nose_len (eye-lip) | 0.23-0.40 H | 0.422W / 1.358 |
| mouth_width | 0.25-0.42 W | 0.332 |
| nose_w | 0.14-0.26 W | 0.197 |
| ear_h | 0.21-0.37 W | 0.290 |
| H/W | 1.20-1.50 | 1.358 |
| symmetry | mirror IoU ≥ 0.90, half-area [0.87,1.15] | half-width tol ±0.035 |
| pair dy / midpoint | ≤0.02H / ≤0.035W | L/R measured diffs ≤0.039 |
| ear position | top y ∈ [+0.049±0.035], bottom [+0.339±0.035] rel pupil | measured; ear-top=brow rule banned |
| nostril symmetry | both present, dy ≤0.02H, midpoint ≤0.035W, size ratio ≤1.25 | mirrored pair, user hard constraint |
| presence | both eyes, both ears, both nostrils, landmarks present | missing = INVALID/warn |

### Soft (regularisation penalties, weight = 1/σ² style)
Penalty `w · ((value - measured)/tol)²`, tol from
measured L/R spread or ±20% where no spread known:
three-thirds 0.358/0.389/0.415, five-eye segments,
intercanthal/eye_w = 1.40, lips ratio 0.052:0.067,
brow-above-pupil 0.117, forehead 0.736×0.358,
bizygomatic 0.855, jaw 0.767, neck 0.637, side angles
(tip 105.7°, nasolabial 122.0°, tilt 16.2°), E-line
lips, chin -0.041, head depth 1.244, ear-to-occiput
0.658 / ear-to-cornea 0.508. Suggested relative weights:
landmark/silhouette terms 1.0, proportion soft terms
0.1-0.3 (guide, never override black/white IoU),
symmetry soft term 0.3 with the ±0.035 dead-zone
(no penalty inside tolerance — measured asymmetry is
real, forcing exact symmetry would fight the data).

## Inversion limits
One subject, one front + one side view: ranges above
are engineering tolerances around a single measurement,
not population statistics. mm values hang on the
IPD = 62 mm anchor. Depth shape between measured
planes (cheek curvature, socket walls, hair) is not in
the table and remains prior/parameter territory.

Eyeball convexity (hard): eyeballs are complete convex ellipsoids hard-unioned last in `face(...)` so socket subtraction/smin cannot dent them; `detect_organs` reports centre-vs-annulus bulge and warns `eye_*_convex_warn` when the centre is recessed (negative curvature / deflated eye).
