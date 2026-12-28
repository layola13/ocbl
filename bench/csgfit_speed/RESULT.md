# csg_fit speed + face checks + plane-sweep/hybrid (2026-12-28)

## 900-sphere csg_fit: 93-97s -> 2.7-2.9s coarse (<5s target met)

Same input: robot head views, `csg_fit(cell=0.0025, spheres=900,
min_radius=0.0035)`. Black/white silhouette IoU is the hard metric
throughout; Jev is advisory only.

| | before | after coarse (default) | after full mesh_cell=cell |
|---|---|---|---|
| total wall | 93.0-97.2s | **2.74-2.89s** | 7.8s |
| faces | 235252 | 55144 | 235820 |
| voxel IoU | 0.8817 | 0.8817 (identical) | 0.8817 |
| silhouette train/holdout | 0.8518/0.8226 | 0.8518/0.8226 (identical) | identical |

After segments (CPU s): hull 0.27, chamfer 0.08, sample 0.04,
candidate eval 0.32, apply 0.03, subtractive box 0.78, score 0.36,
fit total 2.02; meshing 1.26 at coarse cell 0.0050, 7.19 at 0.0025.
Before-segment timings were not captured (stderr swallowed by bob);
before total + code analysis only, not invented.

Bottlenecks were: OCaml visual hull 176^3 x 13 views; per-sphere
20 candidates x 4 radii rescanning bboxes; subtractive-box scan over
~700k occupied voxels every 10 spheres with record allocation;
silhouette score occ x 16 views; OCaml SDF grid + surface nets +
soup weld; word-sized bool arrays.

Fix: new C kernel `src/csgfit_kernel.c` (pthread hull z-slabs,
chamfer, one-pass candidate eval over all radii, apply add/sub,
box scans, parallel silhouette score, BVH-pruned prim-tree meshing
with indexed output, no weld). Arithmetic and RNG/sampling order
mirror the OCaml original, so greedy choices and IoU are identical.
`Implicit.to_mesh` fast path for union-minus-prims trees.
New `mesh_cell` kwarg: default coarse preview `max(2*cell,
diag/128)` (spheres are analytic SDF; face count is set by mesh
cell, coarse preview does not need fine cells), `mesh_cell=cell`
for full acceptance. `BOB_CSG_TIMING=1` appends segment timings.

Regression: accel probe csg_fit-3mm-900, sparse-sculpt,
remesh-max_genus, multiview-shade, tangent-glb PASS; unit2 link
fixed for the new kernel; arm cross-compile fails on missing libc
headers in this environment (pre-existing, all kernels).

## Face checks in mv_score

- Ellipse fit per view silhouette (moments): `ellipse_residual =
  1-IoU(mask, ellipse)`; near-frontal mirror IoU `symmetry`,
  half-area ratio, `half_face_warn` if symmetry<0.85 or ratio
  outside [0.80,1.25].
- Landmark eyes/ears presence + symmetry (dy, midpoint offset,
  spacing, size), `eyes_warn`/`ears_warn`.
- Proportions eye_spacing, eye_nose, nose_mouth, nose_len,
  mouth_width vs reference landmarks, % deviation named per item,
  warn >25% or outside constraint ranges. No landmarks ->
  `face: INVALID`, never silently OK.
- Synthetic: complete ellipsoid residual 0.0004, symmetry 1.0000,
  no warn; half-face shaved residual 0.2242, symmetry 0.6503,
  half_face_warn=true; missing eye/ear landmarks warn; misplaced
  features proportions -62%/+101%/-80%/+122% warn naming each item.

## Parametric face primitives + organ constraints

`part | face(head_w=,head_h=,head_d=,eye_spacing=,eye_w=,eye_h=,
eye_depth=,eye_z=,brow_h=,nose_len=,nose_h=,nose_w=,mouth_w=,
mouth_arc=,mouth_depth=,mouth_z=,ear_h=,ear_w=,ear_z=,cheek_w=,
chin_h=,hair_h=,neck_r=,at=,k=,cell=)`: eye sockets+eyeballs,
brows, nose bridge/tip/alae/nostrils, mouth slot+lips, ears+inner
ear, cheekbones, chin, optional hair/neck; smin/smax small k;
defaults from san-ting-wu-yan proportions; named params are
fit_params-compatible. Base field via clay voxeliser, ops only in
head box. Synthetic ellipsoid: symmetry 0.9765, proportions dev
0-1%, no warn. Constraint table: `docs/head-constraints.md` +
`docs/head-constraints.json` (skull, eyes, brows, nose, mouth,
ears, cheekbones, jaw/chin, forehead/hair, neck, symmetry,
proportions; defaults/ranges/relations), wired into defaults and
detection ranges.

Robot head (iter17) constraint check: symmetry min 0.9616 no
half-face warn; eyes present warn=false; ears MISSING both (no ear
landmarks in lm.json - landmark gap, not proof of absence);
proportions eye_spacing -39% (bbox includes hair/shoulders),
eye_nose -23%, nose_mouth +8%, nose_len -10%, warn=true;
ellipse_residual mean 0.2712 (hair/shoulders not elliptical).

## Plane-sweep / hybrid experiment (bench/head2/planesweep.py)

Visual hull 3mm 0.79s; plane-sweep photometric carving total
script 5.17s. Same mv_score black/white hard metrics + Jev
separate per variant (100 full, 95 pass, text-metrics calibre):

| variant | train IoU | holdout | chamfer | composite train | grad | Jev~ |
|---|---|---|---|---|---|---|
| CSG iter17 | 0.898 | 0.872 | 4.3px | 0.396 | 0.070 | 83.1 (was 84.8) |
| hull+remesh+multiview40 | 0.888 | 0.860 | 4.74px | 0.392 | 0.012 | 76.4 |
| hull raw | 0.837 | 0.809 | 5.44px | 0.373 | 0.009 | - |
| hull+remesh | 0.829 | 0.800 | 5.82px | 0.380 | 0.025 | - |
| +plane-sweep carve2500 | 0.826 | 0.797 | 5.89px | 0.368 | 0.023 | 70.3 |
| +plane-sweep carve1600 | 0.819 | 0.789 | 6.00px | 0.366 | 0.030 | - |
| hybrid carve+face k=0.002 | 0.791 | 0.771 | 7.38px | 0.356 | 0.049 | - |
| hybrid carve+face k=0.012 | 0.793 | 0.774 | 7.36px | 0.358 | 0.053 | 69.2 |

Conclusion: plane-sweep carving hurts silhouette IoU and
composite (brightness variance on this robot head is mostly
specular/shading, not geometry); hybrid face fusion improves
gradient (0.023->0.053) but costs IoU (0.826->0.793), large-k
weighted blend marginally better than small-k local replace.
Hull+multiview is close to CSG on IoU but far on gradient.
**Keep CSG mainline**; visual hull as initialisation only;
parametric face for local feature repair at matched scale, not
whole-head fusion. None reaches 95.

## Measured 76-item reference wired in (2026-12-28)

User-supplied measurement (head_w=1, IPD 0.412, H/W
1.358, D/W 1.244, three-thirds 0.358/0.389/0.415,
five-eye 0.104/0.181/0.254/0.181/0.135, ear top/bottom
y +0.049/+0.339 rel pupil, asymmetry tol +-0.035) now in
docs/head-constraints.json `measured_2026_12_28` (all 76
items) + docs/head-constraints.md measured section.
face_defaults updated to measured values (eye_spacing
0.412W, eye 0.181x0.066W, nose_w 0.197W/protrusion
0.088W, mouth_w 0.332W, ear 0.290x0.091W centre
-0.176W, brow len 0.311W at +0.117W above pupil);
ear position follows measurement, not ear-top=brow.
Detection thresholds tightened: symmetry warn <0.90 /
half-area outside [0.87,1.15], pair dy>0.02H /
mid_off>0.035W / size ratio>1.25, proportions deviation
>20% with measured reference fallback when no reference
landmarks. Nostrils: hard mirror symmetry (position/
size/shape, +-0.035W), parametric pair generation,
`nostrils_warn` on missing/asymmetric. Function list +
hard/soft constraint split: docs/head-functions.md.

Robot head iter17 vs measured (mv_score, views_aligned,
lm.json): train/holdout IoU 0.8980/0.8715 unchanged;
ellipse_residual mean 0.2694; symmetry min 0.9483
half-area 0.993 no half-face warn; eyes present
dy 0.000 mid_off 0.012 no warn; ears MISSING both
(no ear landmarks - annotation gap); proportions vs
measured eye_spacing -63%, eye_nose -53%, nose_mouth
+25%, nose_len -27%, mouth_width MISSING (no mouth
corner landmarks), warn=true. Calibre caveat: model
ratios normalise by full silhouette bbox (hair/
shoulders) while measured ratios normalise by head
width, so deviations are inflated, not pure organ
error; landmark reproj RMSE 18.98px.
Parametric face smoke (iellipsoid + face() defaults,
cell 0.003): completes 36.8s, F=52318, WT=NO g=7 NM=13
(residual, not watertight). Build rc=0.
Nostril/eyeball hard constraints added after: nostrils
MISSING both on iter17 (no nostril landmarks);
eye_l_convex bulge -0.0148m, eye_r_convex -0.0173m,
both warn=true - iter17 eye centres are recessed vs
annulus (dented socket, exactly the deflated-eye
failure). Parametric face now hard-unions complete
convex eyeballs last. Measured JSON also at
demos/head/measured-76.json (with reference images).
