# Contour calibration, surface fit, clay sculpt

OCaml modules (pure, no dependencies), wired into `build.sh`
(server + bob):

- `src/calibrate.ml` — reference-image contour calibration:
  silhouette extraction from raster (alpha or backdrop-distance
  threshold, largest component, hole fill), contour points,
  orthographic projection of a triangle soup (front/side/top/
  custom basis; auto-framed or fixed-bounds — fixed bounds make
  absolute scale identifiable), contour metrics (IoU, symmetric
  chamfer, Hausdorff via distance transform), bounded
  Nelder-Mead parameter adjustment (multi-view score = sum of
  per-view scores), surface projection onto a triangle soup
  (grid-accelerated closest point + barycentric), plane and
  sphere least-squares fits.
- `src/sculpt.ml` — clay sculpting: SDF grid, metaball
  smooth-min/max, brushes add/subtract/smooth/pinch with
  smoothstep falloff, isosurface extraction to a triangle soup
  (surface nets, marching-cubes family), mesh volume.
- `src/constraint_engine.ml` `Pack` module — data-driven
  constraint packs: JSON thresholds + generic min/max/range
  rules over dotted scene fields; thresholds resolve at
  evaluate time, missing fields are UNKNOWN.
  Example: `bench/shots/constraint_pack.json`.

Demos / self-tests (standalone OCaml):

- `bench/calibrate_demo.ml` — parametric shoe solid fitted to
  front+side+top reference silhouettes (parameters recovered
  to ~0.1%), L-shaped floorplan outline fitted to a reference
  plan mask, projection/plane/sphere exactness checks.
- `bench/sculpt_demo.ml` — clay block sculpted into a shoe toe
  (add cap, subtract scoop, pinch crease, smooth), scored
  against the analytic reference contour with Calibrate
  metrics; brush volume semantics checked.

Build demos:

    cp src/calibrate.ml src/sculpt.ml bench/*_demo.ml /tmp/x/
    cd /tmp/x && ocamlopt -o calibrate_demo unix.cmxa \
      calibrate.ml calibrate_demo.ml
    ocamlopt -o sculpt_demo calibrate.ml sculpt.ml sculpt_demo.ml
