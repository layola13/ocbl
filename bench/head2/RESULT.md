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
