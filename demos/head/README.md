# Robot head demos

All images from the robot-head modelling work (2026-12-28): our renders,
iteration sheets, and the reference clay-render batches they were scored
against. Method: [docs/csg-modelling.md](../../docs/csg-modelling.md).

## capsule/ — point-sphere/capsule CSG run (iter0–9)

16-view sheets, reference cell left / our model right, 4x4 grid,
holdout cells 3/8/14.

- `iter0.png` coarse CSG: `csg_fit` 300 spheres + 4 subtractives,
  voxel IoU 0.8651, mv_score train 0.8548 / holdout 0.8246.
- `iter1.png` fine CSG: 900 spheres, train 0.8587 / holdout 0.8283.
- `iter2.png` remesh cell 5mm (watertight, genus 4), 0.8576 / 0.8270.
- `iter3.png` remesh cell 8mm (genus 3), 0.8561 / 0.8259.
- `iter4.png` Taubin smoothing x40, 0.8555 / 0.8248.
- `iter5.png` multiview tightening 30 steps (24 accepted),
  0.8922 / 0.8657.
- `iter6.png` multiview again (3/30 accepted, saturated),
  0.8923 / 0.8659.
- `iter7.png` facial brush pass on the coarse mesh, 0.8917 / 0.8659.
- `iter8.png` remesh 3.5mm + landmark brushes (eye sockets, brow,
  nose, nostrils, cheekbones, lips, mouth slit, chin), 0.8918 / 0.8659.
- `iter9.png` Taubin x6 finish, 0.8920 / 0.8659.

## loop/ — earlier CSG loop experiments

- `hark1_hull.png` visual hull stage. `hark2_greedy.png` greedy
  sphere stage. `iter0.png`–`iter3.png` loop iterations
  (sphere/box primitive assemblies vs reference).

## model1/–model4/ — template-mesh head rounds

- `model1/renders.png` no-hair head, 8 yaw shaded views.
  `model1/compare.png` vs silhouette sheet.
- `model2/before_after.png` facial-detail displacement sculpt,
  front/3-4/profile/3-4L before and after.
- `model3/before_after.png` seam removal + marker-proportion warp.
  `model3/markers_front.png` 46 marker IDs projected on the front view.
- `model4/ours16.png` our 16 clay views (hair cap + ponytail layers).
  `model4/compare16.png` reference|ours pairs, same grid order.

## calib1/–calib9/ — camera/marker calibration batches

- `calib1/contact_*.png` contact sheets (ring36 / top9 / low9),
  `calib1/fit_overlay.png` first fit overlay.
- `calib2/`–`calib9/fitN_overlay.png` per-batch fit overlays;
  batch 9 = numbered-marker correspondence + per-cell bundle
  adjustment (holdout 89.46 head-crop calibre, gate 95 not passed).
