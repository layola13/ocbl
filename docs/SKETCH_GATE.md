# Sketch composition gate (step 1, before detail/render)

Modelling from a reference photo wastes most time when
composition is wrong and detail/render work proceeds anyway.
This gate is step 1 only: spatial positioning + per-part
bounding boxes.  Pass it (>= 95) before shape detail,
material, or any render beyond wireframe.

```bash
bench/sketch_gate.sh MODEL.pipe REF_SPEC REF_IMAGE OUT.png
# exit 0 = pass, 2 = fail (redo composition)
```

## Reference spec

Hand-annotated normalised part boxes + initial camera
estimate (see `examples/teapot_sketch_ref.txt`).  This is
semi-automatic by design: photo segmentation is not claimed.
`missing name x0 y0 x1 y1` marks reference parts absent from
the model; the gate reports them (yellow in overlay).
`clipped name x0 y0 x1 y1` marks parts cut by the frame edge:
drawn for verification, excluded from camera search and
scoring (a clipped box is not the part's true extent).
Reference boxes only, for visual verification before any
model comparison: `bench/shots/teapot_ref_boxes.png`.

## Method

1. Model part 3D boxes from `./bob eval --scene`.
2. Camera estimate: coordinate-descent search over fov,
   azimuth, elevation, distance, principal point, maximising
   mean projected-box IoU against the reference boxes.
   Camera targets the `body` part when present.
3. Score per part: `0.55*IoU + 0.25*edge + 0.20*keypoint`,
   where edge = model-box perimeter landing on reference
   Sobel edges (normalised by the ~0.65 ceiling a perfect
   box reaches, since a box perimeter is not a silhouette),
   keypoint = box corner/centre agreement.
4. Overlay PNG: green = reference box, red = model box,
   yellow = missing part.  Wireframe sketch renders
   alongside (`--overlay`, ~0.4s) for shape reading.
5. Below 95: per-part redo guidance (centre move and
   width/height change, % of image).  Do not proceed.

## Teapot demo (2026-12-27)

Reference `1000042367_0_wy61.jpg` vs
`examples/bluewhite_teapot.pipe`, 1.6s end to end:

Corrected reference boxes (user flagged the first 2D
positioning): body top below lid rim, knob = ball only,
spout stops at body junction, tray clipped/excluded.
Verified on `bench/shots/teapot_ref_boxes.png` (reference
boxes only, tight on each part).

- camera estimate fov=34.1 az=7.7 el=10.8 dist=1.46
- body 72.1, lid 84.8, knob 91.5, spout 53.1,
  handle 76.5; tray clipped/excluded, cup / bamboo_tube
  (0.805,0.590,1.000,0.747) / tea_cloth
  (0.613,0.759,1.000,1.000) missing from model
- **OVERALL 75.6 / 95 FAIL** -- correctly blocks detail work.
  Worst: spout.  Note the model spout/handle 3D boxes
  include roots buried in the body, so their projected
  boxes overstate visible width; visible-silhouette
  boxes are the next step, not a reference-box error.

Overlay: `bench/shots/teapot_sketch_overlay.png`.

## Limits (honest)

- Reference boxes are hand-annotated; no auto segmentation.
- Projected 3D box overstates parts with roots buried in
  another part (spout root inside body) and round parts;
  face-centre sampling only partly compensates.
- Edge score uses box perimeter, not silhouette; a true
  silhouette IoU needs per-part masks (next step).
- Single view: depth/scale ambiguity remains; camera
  estimate is the best fit to the boxes, not ground truth.

## Teapot 5-part rebuild (2026-12-27)
examples/teapot5.pipe: body/lid/knob revolve, spout/handle
sweep, proportions first. Camera aligned fov35.6 az2.2
el12.1 dist1.61. Bbox-only version scored 95.1 PASS but
wireframe showed spout/handle roots floating and lid gap;
roots extended into body and lid seated. Assembled version
scores 89.2 because gate counts buried root extent in
spout/handle boxes (visible-silhouette clipping is the
next gate fix). No material render until gate passes with
assembled geometry.
