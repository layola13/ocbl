# Wireframe / mesh view (shape-first)

Most modelling time is shape, not material. This view skips
materials, lights, shadows and AO entirely: flat clay fill +
polygon edges + thick silhouette, software-rasterised in
`src/wireframe.ml` (Math + Mesh only; path tracer and fast
kernel untouched).

## CLI

```bash
./bob eval --overlay  --render out.png model.pipe  # clay solid + wire + silhouette (default shape check)
./bob eval --wire     --render out.png model.pipe  # edges only, hidden-line removed
./bob eval --xray     --render out.png model.pipe  # edges, occluded ones faint
./bob eval --solid    --render out.png model.pipe  # flat clay only
./bob eval --wire=overlay --wire-step 4 --render out.png model.pipe
```

`--wire-step N` thins the edge set deterministically for dense
meshes (160-seg lathe etc.). `--hidden` / `--no-hidden` toggle
hidden-line removal explicitly.

## DSL

```text
render(size=(1100,850), wire="overlay", hidden=true, wire_step=1)
```

`wire="wire"|"overlay"|"solid"|"off"`, anything else errors
loudly. CLI flags append a `render(...)` and win over the
script, same as `--fast`.

## How it works

- Camera/fov/ortho/shift_y/view/auto-frame honoured as in the
  other renderers; no camera in script = auto-framed.
- Pass 1: fan-triangulated fill into a depth buffer
  (perspective-correct), flat headlamp shade of the part
  colour desaturated toward clay grey. Wire+hidden runs this
  as a depth-only prepass.
- Pass 2: unique polygon edges (no triangulation diagonals),
  depth-tested with a small bias so an edge does not z-fight
  its own fill. Silhouette edges (adjacent faces straddle the
  view, or boundary) draw 2px near-black for outline
  comparison against a reference. X-ray draws occluded edge
  pixels faint instead of dropping them.
- Stats line: `render WxH wire=MODE hidden=BOOL tris=N
  edges=M trace=Xms`.

Measured 2026-12-27, blue-white teapot scene (97,248 tris,
96,980 edges, 1100x850): overlay 0.42s wall end-to-end
(292ms raster), wire 0.40s, xray 0.23s, solid 0.32s -- vs
~2.7s fast render and minutes path-traced. Demo shots:
`bench/shots/teapot_overlay.png`, `teapot_wire.png`,
`teapot_xray.png`, `teapot_solid.png`,
`teapot_overlay_step4.png`.

Limits: mesh-less (pure SDF) parts are skipped, and a scene
with no mesh part errors; faces crossing the near plane are
dropped whole (edges are clipped); no antialiasing (1px
edges, deliberate for shape reading); instanced copies draw
their stored transformed mesh.
