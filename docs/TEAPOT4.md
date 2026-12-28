# Teapot 4-view coarse loop (2026-12-27)

Method (user): 2D定位 -> part bbox ratios -> sketch CSG diff
loop per view, wireframe only, no material render.

Refs: side/top/front-spout/bottom
`workspace/user/files/1798386487704_3_od26.jpg`,
`1798386498380_4_fv2l.jpg`, `1798386509802_5_5ftr.jpg`,
`1798386523852_6_761m.jpg` (1152x864 each).

Model: `examples/teapot_coarse.pipe`, 5 parts
(body/lid/knob revolve, spout/handle sweep), started from
teapot5 and corrected by the extra views:
- foot radius 0.21 -> 0.16 (bottom view: foot/body dia
  ref ~0.56, was 0.79), lower belly re-rounded
- spout root radius 0.046 -> 0.058 (front view bulb)
- body waist 0.254 -> 0.270, spout/handle tips shortened
  0.415/0.418 -> 0.400/0.405 (top view extent)

Part bbox (model units): body dia 0.540 h 0.412,
lid dia 0.377 (0.70 body), knob dia 0.091 (0.17 body),
spout x -0.414..-0.187, handle x 0.164..0.418,
total width 0.832, total height 0.606, w/h 1.37.

Compare: `bench/teapot4.sh` renders 512x384 overlay per
view with camera matched to each photo, `bench/
multiview_compare.ml` (OCaml) makes ref sketch + CSG diff
(red ref-only, blue ours-only) against hand-traced ref
silhouette polygons (semi-automatic; colour segmentation
leaks wall/cloth/shadow and was dropped).

Scores (raw IoU at matched camera / aligned IoU):
- side:   0.914 / 0.922, bbox w/h ref 1.312 our 1.282
- top:    0.859 / 0.881, bbox w/h ref 1.570 our 1.603
- front:  0.936 / 0.945, bbox w/h ref 0.840 our 0.827
- bottom: 0.917 / 0.924, bbox w/h ref 1.523 our 1.406
  (2026-12-28 camera fix, user: bottom angle was wrong.
  Photo is near face-on to the foot, spout/handle
  horizontal; old cam was 27.5deg off the -Z axis
  (0.078,-0.850,-1.400) fov26. Grid search at 256x192
  over y/z/fov/tx -> cam (0,-0.100,-1.720) target
  (0,0,0.250) fov22.5, ~2.9deg off axis; raw
  0.839 -> 0.917, aligned 0.868 -> 0.924 at 512x384.
  Residual: ours taller (blue top/bottom in diff),
  ref wider; shape/polygon, not camera.)

Sheet: `bench/shots/teapot4_compare.png`
(rows side/top/front/bottom; cols ref sketch | wire | diff).

Honest: no view passes 95. Front/side/bottom near; top
lags mainly camera elevation/perspective mismatch plus
hand-traced polygon error (~+-8px at 1024).
Next: per-view camera search (gate.ml style) for top
before more shape edits; do not render material until
shape gate.
