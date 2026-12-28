# Robot head rerun iter10-19 (2026-12-28, new pipeline)

Reference: demos/head 18 images; 16-cell clay sheet split to
views/m0..15.pgm (brightness>45, 3px grid border zeroed - border
pollution had inflated chamfer 16px to 4.5px once removed),
ortho_h 0.44, holdout cells 2/7/13, yaw negated for new semantics,
per-view camera alignment (align_views.py: yaw/pitch/tx/ty/scale
coordinate descent) frozen in views/views_aligned.json.
Jev: separate score question per iteration, 100 full / 95 pass,
expected value over level midpoints (text metrics only, no image).

| iter | method | train IoU | holdout | chamfer | NCC/grad | composite | Jev |
|---|---|---|---|---|---|---|---|
| 10 | csg_fit 1200 spheres cell2.5mm | 0.8473 | 0.8161 | 15.8px* | - | 0.403 | 56.5 |
| 11 | remesh4mm + multiview40 | 0.8873 | 0.8631 | 14.7px* | .41/.03 | 0.352 | 51.4 |
| 12 | 1600 spheres + remesh3 + multiview60 align | 0.8852 | 0.8597 | 14.8px* | .41/.03 | 0.349 | 57.5 |
| 13 | visual hull 3mm remesh4 | 0.8729 | 0.8277 | 4.5px | .45/.03 | 0.395 | 58.6 |
| 14 | hull 2.5mm aligned cams remesh3.5 | 0.8717 | 0.8261 | 4.5px | .44/.026 | 0.375 | 66.0 |
| 15 | iter14 multiview40 frozen cams | 0.8941 | 0.8655 | 4.4px | .43/.029 | 0.381 | 67.6 |
| 16 | remesh3 genus1 + facial sculpt dabs | 0.8940 | 0.8652 | 4.4px | .44/.040 | 0.388 | 77.1 |
| 17 | z0.98 + shoulders + multiview40 + eye/nose | 0.8980 | 0.8715 | 4.3px | .45/.070 | 0.396 | 84.8 |
| 18 | mouth/ponytail sculpt + multiview40 | 0.8979 | 0.8719 | 4.3px | .46/.086 | 0.399 | 83.9 |
| 19 | ears/eye/nose + multiview40 | 0.8975 | 0.8721 | 4.3px | .46/.088 | 0.399 | 79.5 |

*chamfer before grid-border fix, not comparable.
Landmark reprojection RMSE 16.7px (hand-placed model points vs
front-cell obs, dy offset -22mm: points/obs calibre rough, not
claimed). Shade regions iter19: eyes grad 0.145, nose 0.133,
chin 0.114, mouth -0.086 (weakest).

Verdict: NOT 95. Best IoU 0.898/0.872 vs reference pipeline
0.946/0.891 and prior iter9 0.892/0.866 - holdout improved,
train saturated ~0.898 (multiview 3-5/40 steps accepted).
Residuals: multiview volume inflation (0.011 to 0.017),
shoulders narrower than reference, head sides excess, mouth
relief wrong sign, hair/ponytail merged, genus ~1 after remesh.
Next: volume-preserving tightening, per-view camera refinement
against triangle raster (not vertex splat), fit_params on a
named primitive tree, mouth landmark-guided depth.
Files: iter16-19.png comparison grids, *.pipe, make_views.py,
align_views.py, hull2.py, lm.json, views/views*.json.
Large .obj/.pgm/.npy not committed.

## iter20 (2026-12-28, measured-76 constraints)
iter17 + remesh + face() at measured scale (W=0.165m:
IPD 0.412W, eye 0.181x0.066W, nose_w 0.197W, mouth
0.332W, ear 0.290x0.091W ear_z measured) + multiview40.
Eyeball now true sphere r=0.42*eye_w hard-unioned last;
convexity check fixed to front-surface mean (was mixing
socket back wall). Bulge -14.8/-17.3mm (iter17) ->
+4.9/+3.3mm, no warn. Nostrils/brows/ears/mouth
corners/alae/cheeks/temples/jaw/iris/pupil/eyelid/lash/
ear-inner/shoulders pair checks all pass; midline
chin/philtrum/lip/nose-bridge/hairline/occiput/neck
pass; continuity forehead/nose/jawline/cheek-temple/
neck-shoulder pass; teeth closed-mouth; degenerate 0,
NaN 0; views_gate pass (16 views, holdout 3).
Mesh integrity WARN: nonmanifold_edges 61, euler -11,
genus n/a (target genus 0, nostril dimples blind).
IoU train 0.8961 / holdout 0.8707, chamfer 4.35px,
composite 0.393, grad 0.042 -- slightly below iter17
0.8980/0.8715 (revoxelisation at cell 3.2mm; multiview
120 steps accepted 3, no gain). Acceptance gate
0.946/0.891 NOT met. Jev separate score: expected
79.9/100 (text-metric calibre), NOT 95.
Proportions vs measured by construction at head-width
calibre; mv_score proportions still normalise by full
silhouette bbox (hair/shoulders) and warn -60% etc --
calibre artefact, recorded in docs.
Extended constraint checklist + coordinate/provenance/
hard-alarm/soft-L/acceptance: docs/head-constraints.md.
Files: iter20.pipe, lm20.json, iter20.png, score20.pipe.

## iter21 (2026-12-28, eye socket/lids + nose/mouth + chin-neck alarm + MPFB morph)
CSG face: orbital socket depression (0.60/0.38 eye_w),
brow ridge on surface, infraorbital rim, eyelid shell
wrapping convex eyeball, almond aperture, ball hard-
union last. Nose bridge sphere chain (curvature),
columella, philtrum ridges, mouth-corner dimples,
upper/lower lip heights 0.050/0.066W vs 0.052/0.067.
Measured (measure21.py): alae mirror RMS 0.41mm,
nostrils -0.1209/-0.1205, lip closure recess 4.09mm,
philtrum 0.088W, nose protrusion 0.043W vs 0.088,
tip angle 134 vs 105.7, nasolabial 176 vs 122 (profile
calibre: base column dominates), E-line -0.115/-0.082
vs -0.022/-0.014. NOT met, recorded.
chin_neck_fusion_warn detector: iter20 recess -8.1mm
angle 173 warn=true (triggered as required); iter21
recess +52.7mm warn=false but over-deep (plaster throat
hole, goggle rings) - detector passes, anatomy does not.
IoU train 0.8936 / holdout 0.8698 (iter20 0.8961/0.8707,
slight drop). Jev separate: expected ~76.5/100, NOT 95.
Bugs fixed: views light added, frontal selection cos(yaw)
(not abs(sin), was picking back -179.75), landmark eye
spacing 64px->40px calibre, sculpt grid limit 2M->8M
(cell 2.2mm), Astra perf 0a94c95 bbox_lb2 audited+merged,
C kernels compiled once in build.sh (build 343s->95s
measured before CPU throttle).
MPFB morph (user order, CC0 data): assets/mpfb base head
5030 verts + 300 face targets, src/morph.ml evaluator,
pipe morph(weights=...). Head-only IoU 0.346 vs bust
masks, composite 0.684/0.701, alignment unfitted, eye
sockets without eyeballs. Real anatomy face in plaster.
Next: morph alignment/fit to 76 + IoU, eyeballs in
sockets, GNM deferred.
