# Gated modelling pipeline (shape first, render last)

Most modelling time is shape being wrong while time burns on
rendering. This pipeline forces the cheap checks first; a
stage below 95 blocks every later stage, including render.

```
1 camera    estimate fov/az/el/dist/principal point
2 layout    per-part bounding boxes + real size (anchor)
3 sketch    composition compare        gate >= 95
4 coarse    coarse wireframe/silhouette gate >= 95
5 detail    finer silhouette + edges   advisory, 95 line
6 material  material/UV/layer/light analysis scaffold
```

Implementation: `src/gate.ml` (pure OCaml, no deps), wired
into `blender_common.ml` (`gate_run`) and `bob_cli.ml`
(`bob gate`). It builds on the sketch-gate bench
(`bench/sketch_gate.ml`, same spec format and scoring); the
bench stays as the standalone prototype.

## CLI

```bash
ffmpeg -y -i ref.jpg -vf scale=1024:-1 ref.ppm   # PPM P6
./bob gate --spec examples/teapot_gate_ref.txt \
           --ref ref.ppm --stage all \
           --overlay bench/shots/teapot_gate_overlay.ppm \
           examples/bluewhite_teapot.pipe
# exit 0 pass, 2 gate fail, 1 error
```

`--stage sketch|coarse|detail|material|all`. In `all`, a
sketch failure blocks coarse/detail/material reporting of
pass (coarse prints BLOCKED); redo guidance is per part
(centre move / width / height, % of image).

## DSL (enforced in-script)

```text
gate(spec="examples/teapot_gate_ref.txt", ref="ref.ppm", stage="all")
```

After the script evaluates and before any render, the gate
runs; below 95 it fails loudly with the full report, so a
wrong shape cannot reach detail/render work. Illegal stage
values error loudly. `ref=` is optional (edge/material terms
degrade honestly and say so).

## Reference spec format

Hand-annotated, normalised image coordinates. Photo
segmentation is **not** claimed — this is semi-automatic by
design; the algorithm fits and scores, a human annotates.

```text
camera fov=36 az=4 el=17 dist=1.55 cx=0.50 cy=0.52
part body   0.295 0.405 0.705 0.862
missing cup 0.841 0.395 1.000 0.605
poly 0.500,0.222 0.533,0.270 ...        # outline, for coarse
anchor part=body size=0.23 unit=m        # real dimensions
material body kind=bluewhite-glaze uv=cylindrical layers=base+band
```

A spec part `knob` matches model parts `knob`, `knob_*`
(unioned), so sub-parts need no separate annotation.

## How each stage scores

1. **Camera**: coordinate descent over fov/az/el/dist/cx/cy
   maximising mean projected part-box IoU. Initial estimate
   comes from the spec; the fit is reported, not hidden.
2. **Layout**: per-part 3D box size/centre table; with an
   anchor of known real size, model units convert to metres
   and the whole-object dimensions print.
3. **Sketch**: per part `0.55*box IoU + 0.25*edge support`
   (model box perimeter on reference Sobel edges)
   `+ 0.20*keypoint` (corners+centre). Mean >= 95 passes;
   missing parts fail the gate outright.
4. **Coarse**: projected mesh silhouette (320x240 raster of
   the named parts' triangles, wireframe camera) vs the
   reference outline polygon: `0.7*mask IoU + 0.3*boundary
   chamfer`. Without `poly`, falls back to union of part
   boxes and labels itself weak.
5. **Detail**: same silhouette compare at 640x480, advisory.
6. **Material scaffold**: per-part image statistics inside
   the reference box (mean colour, near-white highlight
   fraction, edge density) propose kind / roughness /
   clearcoat; UV mode from part shape (lathe-like ->
   cylindrical, flat -> planar top, tube -> arc-length,
   else triplanar) unless the spec hints otherwise; layers
   from spec hints (separate shells per band). Light:
   highlight centroid -> key-light direction, dark fraction
   -> shadow depth. These are proposals to accept/reject by
   eye, not identification. AO rule stands: contact /
   proximity only, never global.

## Tests / demo

```bash
ocamlopt -o /tmp/test_gate src/gate.ml bench/test_gate.ml
/tmp/test_gate        # synthetic: perfect passes, bad blocked
```

Demo: teapot reference above vs `examples/bluewhite_teapot.pipe`
— expect an honest FAIL today (lid/spout/handle shape known
off); the report says which part to redo and by how much.
That is the point: fix shape at 0.4s wireframe cost, not at
render cost.
