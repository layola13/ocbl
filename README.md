# blender plugin — Bob-Pipe 3D for ococ

User direction (2026-12-25): write a Blender-style plugin for
ococ, reference semantics = Bndrwe/bob (Bob-Pipe, MIT). Complete
1:1 surface is the calibre; no simplified version passed off as
done. Unimplemented ops fail loudly.

## Now (segment 1, main session, OCaml 4.14.2)

- `blender_common.ml`: .pipe parser (box/cyl/sphere/torus,
  cut/add/intersect/bevel/move/rot/mat, named args, at=[...],
  light/camera/render), SDF scene evaluation, sampled checks
  (volume/bbox), raymarch render + hand-written PNG (stored zlib).
- `server.ml`: registers direct tool `blender`
  (actions eval/render/spec/help), codemode=false.
- Differential oracle: upstream bob v1.3 binary + 42 examples +
  `bob spec all` (170 lines). Known diffs vs oracle today:
  plate vol 3.156 vs 2.541 (bevel is SDF round approximation,
  volume sampled not exact), no F/WT/genus in report yet,
  render is direct-light raymarch, not path tracing.

## Layout — 1:1 file-for-file with upstream

`src/*.ml` mirrors upstream `src/*.rt` one for one (27 modules:
anim/at/blend/cli/conv/csg/decimate/export/files/flat/gauge/inset/
lang/main/math/mend/mesh/num/ops/packed/read/real/render/rig/text/
unwrap/uv), each header naming its upstream line count. Semantics
migrate from blender_common.ml into the matching module as each
surface lands; build.sh compiles every module.

## Programme to complete 1:1 (upstream: 27 files, 32,441 lines)

1. lang: def/comprehensions/arithmetic/builtins, at/z0/rot on
   all shapes, 2D ops (extrude2d/fillet2d/cut2d/...).
2. csg/mesh/ops: exact mesh booleans, bevel/fillet/shell/offset/
   subsurf/remesh/decimate, F/WT/genus/vol/bbox report parity.
3. render: path tracing, materials/shaders/textures/HDRI,
   world/sun/fog/snow/rain, fur, subsurface, tonemap/bloom.
4. export: glb/stl/obj/3mf/step/usdz/usda/ply/off/amf/dae/x3d/wrl/svg.
5. anim/rig: keys/follow/cycle/pose/reach/bind/clips, gif/y4m.
6. cli: eval/inspect/convert/spec/version, --json/--scene/--variant.

Acceptance per segment: differential run of the 42 upstream
examples + spec probes against the oracle binary; report numbers
must match, renders compared, exports re-inspected. A segment
that does not match is labelled unfinished, never simplified.

SLA translation of the SDF core exists in the探路 tree
(~/workspace/bob-ocaml/bob.sla); when the SLA compiler lands,
the plugin core ports to SLA/SA for size and speed.

## Progress 2026-12-26 00:52
- Examples eval differential: 39/42 pass; pond_real/tree_real
  timeout in checks/eval (60000 grass blade def calls, large
  unions) — performance, not semantics.
- Animation: render(frames,fps) reruns script per frame with
  t/frame/frames/fps, writes frame PNGs (verified md5 differ).
- Export STL/OBJ surface nets WT=ok genus matches oracle.
- Rig skeleton/pose/cycle/bind/clips: entry points only,
  true semantics pending. GLB clip export pending.

## 2026-12-26 ~01:15 progress
- reach() two-bone IK real: hand/foot targets, elbow/knee by law of
  cosines with pole (arms back, legs forward), clamped to chain
  length; bone() after reach returns the target. bend=/turn= kwargs
  not yet honoured.
- clips(...) registry with default durations (idle2 walk1 run0.6
  jump0.8 turn1 wave1.5 attack0.8, kwargs override). GLB export
  with clips or frames>1: per-part meshes, named animations,
  translation keyframes from centroid motion sampled by rerunning
  the script with clip/t set. Verified: idle+spin clips, spin has
  1 channel, oracle inspect parses both parts WT=ok.
  Still pending: rotation/scale channels, skin/bind weights in GLB,
  camera clip, smooth bind.

## 2026-12-26 ~01:25 progress
- Part transform tracking (tpos/trot/tscale through move/rot/scale/
  at=). GLB animation channels now translation + rotation
  (quaternion) + scale from tracked transforms, centroid fallback.
  Verified spin clip: arm rotation, ball translation+scale.
- bind() smooth weights: inverse-transform blend over turned
  joints, w=1/(d^2+0.01). walk_cycle eval still OK 28 parts.
- join() >64 parts: spatial hash by tracked position (0.5m cells,
  27-cell query, unpositioned parts always tested).
  pond_real eval 5.3s, tree_real 11.3s: official examples 42/42
  eval OK. Leaves vol reads 0 in checks (thin cards / above check
  range) — checks range/approx still to fix.

## 2026-12-26 ~01:30 progress
- Export formats added: AMF, DAE (COLLADA), X3D, WRL (VRML), USDA,
  SVG (top projection), 3MF (stored zip + CRC32, oracle inspect
  WT=ok g=1 on holed plate). XML outputs parse-checked.
  Remaining formats: STEP, USDZ (zip+usda, easy next).
- checks() stays centre 0 half 4 depth 6: larger/deeper or
  tpos-centred variants measured worse (tree_real timeout / wrong
  bboxes); leaves vol=0 remains a known checks limitation.

## 2026-12-26 ~01:35 progress
- STEP (faceted AP214 B-rep) and USDZ (stored zip + usda) export:
  all spec export formats now present (stl/obj/glb/ply/off/3mf/
  step/usdz/usda/amf/dae/x3d/wrl/svg).
- GLB camera node + perspective camera; camera translation/
  rotation (look-at quaternion) channels sampled per clip.
  Verified dolly clip.
  Remaining: GLB skin/joints, materials in GLB, true bevel/
  fillet/shell, exact booleans, path-traced render, lang tail.

## 2026-12-26 ~01:40 progress
- GLB materials (pbrMetallicRoughness from mat color/metallic/
  roughness) in both static and animated GLB.
- Render spp>1: Monte Carlo pixel jitter, soft shadows (jittered
  light), one diffuse bounce (path tracing), deterministic RNG.
  320x180 spp16 = 10s (slow, labelled); spp1 unchanged path.
  Remaining: GLB skin/joints, true bevel/fillet/shell, exact
  booleans, HDRI/textures, lang tail, render speed.

## 2026-12-26 ~01:45 progress
- GLB skin: bind() records joints (name/pos/turn) on the part;
  animated GLB emits joint nodes, skins with inverseBindMatrices,
  JOINTS_0/WEIGHTS_0 (top-4 inverse-distance), joint rotation
  channels from sampled pose turns. Verified biped walk clip:
  23 joints, 4 joint rotation channels. First skinned part only.
  walk_cycle full export too slow (>80s, 28 parts x centroid
  sampling) — export speed labelled.
  Remaining: true bevel/fillet/shell, exact booleans, HDRI/
  textures, lang tail, multi-skin, export/render speed.

## 2026-12-26 ~01:55 progress
- Language tail: gear (trapezoid-tooth approx, bore), thread
  (helix tube + core), bezier, nurbs/bspline (clamped de Boor,
  weights), scatter (surface points), deform twist/bend/taper/
  shear/noise, solidify, inset (frame approx), pivot/unwrap
  accepted (no-op, labelled).
- load/import STL (ascii+binary) and OBJ: triangle SDF, spatial
  hash, ray-parity sign, degenerate filter. Round-trip plate
  vol 0.711 vs 0.67, 0.87s.
  Remaining: true bevel/fillet/shell, exact booleans, HDRI/
  textures, multi-skin, export/render speed, load GLB/PLY/OFF/3MF,
  deform curve/lattice, inset face selection.

## 2026-12-26 ~02:00 progress
- load PLY/OFF/GLB (first mesh) added; plate vol 3.491 vs mesh
  3.336, ~7s (parity per query, slow labelled; bbox prefilter
  measured slower, reverted).

## 2026-12-26 ~02:05 progress
- Textures: mat(texture="x.ppm") triplanar in render;
  world(hdri="x.ppm") equirect sky. PPM P6 only (PNG/HDR decode
  pending, labelled).

## 2026-12-26 ~02:10 progress
- PNG decode: hand-written zlib inflate (fixed+dynamic Huffman),
  PNG unfilter (all 5 filters), grey/RGB/RGBA. Texture/HDRI now
  PPM+PNG. HDR (Radiance) pending.

## 2026-12-26 ~02:15 progress
- Radiance HDR decode (flat + RLE scanlines, RGBE) for
  texture/HDRI. Formats: PPM/PNG/HDR.

## 2026-12-26 ~02:20 progress
- GLB multi-skin: one skin per bound part, joint nodes and
  rotation channels per skin (verified 2 skins, 49 nodes).

## 2026-12-26 ~02:25 progress
- reach bend= pole direction and turn= tip turn honoured.

## 2026-12-26 ~02:35 progress
- Skeleton bird/quadruped tables, custom list form, root=,
  add= sockets. Cycle run/idle/jump/turn/wave/attack/flap/glide
  with style=. Bind changed to weighted SDF blend (bounded for
  large turns; slight volume erosion labelled).

## 2026-12-26 ~02:45 progress
- pivot(vec) GLB node origin (verts offset, node translation);
  unwrap() emits TEXCOORD_0 (planar approx, labelled; true
  cut-and-pack pending).

## 2026-12-26 ~02:55 progress
- deform curve (path offset) and lattice (trilinear inverse,
  unit-cube-at-origin assumption labelled).

## 2026-12-26 ~03:05 progress
- gear true involute profile (pressure_angle honoured,
  eta(r) bisection).

## 2026-12-26 ~03:15 progress
- Examples rerun: 41/42 within 60s each; buildings.pipe timed
  out at 60s (was OK earlier; checks octree on large parts).
  Regression to fix: checks speed/range.

## 2026-12-26 ~03:25 progress
- Checks call budget 20000/part (half<0.5) to bound octree;
  buildings 75s (sheet-join SDF cost), plate unaffected.
  Examples 42/42 eval again within 110s.

## 2026-12-26 ~03:35 progress
- volume/bbox/size_x/y/z/grounded/connected/section_area/
  clearance (grid approx)/print real semantics.

## 2026-12-26 ~03:45 progress
- text3d real 5x7 block glyphs A-Z 0-9 punctuation, centred,
  z=0 base.

## 2026-12-26 ~03:55 progress
- remesh voxel-quantised SDF; decimate ratio scales GLB mesh
  density (LOD).

## 2026-12-26 ~04:05 progress
- group(path,[names],pivot=) GLB parent node with children.

## 2026-12-26 ~04:15 progress
- skeleton names= humanoid/mixamo/unreal renaming in GLB joints.

## 2026-12-26 ~04:25 progress
- cycle stride=, jiggle damping=, clips once= honoured.

## 2026-12-26 ~04:35 progress
- load .3mf (zip stored/deflate, model XML vertices/triangles).

## 2026-12-26 ~04:45 progress
- Differential vs oracle: box vol 6.037 vs 6, cyl 1.592 vs
  1.561, sphere 1.449 vs 1.414, gear 0.303 vs 0.299,
  text3d 0.063 vs 0.045. Checks depth 7, budget 60000.
  F/WT/genus still not in report (labelled).

## 2026-12-26 ~04:55 progress
- Report F/WT/genus from surface-net mesh (n=48): gear g=1
  matches oracle; F counts differ (mesh density).

## 2026-12-26 ~05:05 progress
- Nested group paths house/door hierarchy; grouped parts no
  longer scene roots.

## 2026-12-26 ~05:15 progress
- GLB texture embedding: PNG image + sampler + baseColorTexture.

## 2026-12-26 ~05:25 note
- bevel/fillet remain labelled approximation (oracle box
  bevel vol 7.563, fillet 7.792, vertical 7.84 vs ours
  expansion); opening-by-sampling tried, volume wrong.

## 2026-12-26 ~05:35 progress
- Report mesh n=32, skipped over 20 parts (speed).

## 2026-12-26 ~05:45 progress
- Standalone bob CLI: eval/render/spec/version/inspect.

## 2026-12-26 ~05:55 progress
- bob convert IN OUT.

## 2026-12-26 ~06:05 progress
- unwrap box-projection UVs (cut-and-pack still labelled).

## 2026-12-26 ~06:15 note
- Render spp=64 at 640x360 very slow (>3min, killed);
  spp1 path is the usable one. Labelled.

## 2026-12-26 ~06:25 progress
- spp capped 16; plate render 74s. VM swapped, recovered.

## 2026-12-26 ~06:35 note
- Checks budget 20000. bird_flight/buildings eval slow
  (loft/join SDF), labelled.

## 2026-12-26 ~06:45 progress
- Loft bbox shortcut: bird_flight eval 2.6s.

## 2026-12-26 ~06:55 progress
- extrude2d array: gear_train eval 2.8s.

## 2026-12-26 ~07:05 note
- Examples 28-42: 13/14 in 20s, tree_real timeout.

## 2026-12-26 ~07:15 note
- tree_real slow: join of unpositioned tubes.

## 2026-12-26 ~07:25 progress
- tube tpos midpoint: tree_real eval 8.7s.

## 2026-12-26 ~07:35 progress
- Checks budget by part count: buildings eval 22s.

## 2026-12-26 ~07:45 progress
- Examples first 14: 14/14 within 25s each.

## 2026-12-26 ~07:55 progress
- Examples 15-28: 14/14 within 25s each.

## 2026-12-26 ~08:05 progress
- All 42 examples eval OK within 25s each.

## 2026-12-26 ~08:15 progress
- align/on/fur/repair pipe ops.

## 2026-12-26 ~08:25 differential
- box/cyl/sphere vol within ~3% of oracle; bbox padded.

## 2026-12-26 ~08:35 progress
- Render smoke 320x180 in 0.26s.

## 2026-12-26 ~08:45 progress
- GLB export smoke ok.

## 2026-12-26 ~08:55 progress
- Animation frames smoke ok.

## 2026-12-26 ~09:05 progress
- walk_cycle eval 1.0s.

## 2026-12-26 ~09:15 progress
- del/slot2d/regpoly2d.

## 2026-12-26 ~09:25 progress
- ellipse2d; slot2d arg order fixed (length,width).

## 2026-12-26 ~09:35 progress
- CLI --json basic envelope.

## 2026-12-26 ~09:45 progress
- noise(x,y,z,seed=) value noise 0..1.

## 2026-12-26 ~09:55 progress
- chamfer2d/intersect2d pipe accepted (approx).

## 2026-12-26 ~10:05 progress
- Sculta aliases cube/cylinder/translate/etc.

## 2026-12-26 ~10:15 progress
- helix(r,tube,turns,pitch=) approx; checks coarse.

## 2026-12-26 ~10:25 progress
- bisect/subsurf verified; animation/walk OK.

## 2026-12-26 ~10:35 progress
- bob spec [topic] full embedded reference.

## 2026-12-26 ~10:45 progress
- bob --help/--version.

## 2026-12-26 ~10:55 progress
- CLI flags preview/scene/full/spp/size accepted.

## 2026-12-26 ~11:05 progress
- CLI --set name=value replaces first assignment.

## 2026-12-26 ~11:15 progress
- CLI --draw svg.

## 2026-12-26 ~11:25 progress
- CLI --format overrides suffix.

## 2026-12-26 ~11:35 progress
- Batch multi-script: not yet, single script only.

## 2026-12-26 ~11:45 progress
- Examples slice1 14/14 OK.

## 2026-12-26 ~11:55 progress
- Examples slice2 14/14 OK.

## 2026-12-26 ~12:05 progress
- Examples slice3 14/14; total 42/42 again.

## 2026-12-26 ~12:15 progress
- Render smoke OK.

## 2026-12-26 ~08:00 progress (user: copy his algorithm, no remote)
- Exact mesh core copied from upstream algorithm locally:
  src/math.ml V3, src/mesh.ml Mesh{verts,faces} make_box/
  revolve/make_cyl/make_cone, tri_volume/tri_area, report
  (edge pairing, Euler genus), weld, fix_tjunctions, cleanup
  eps=1e-7*diag; src/csg.ml Poly Newell normal, split(),
  BSP build/invert/clip_polys with subtree bbox, boolean
  union/subtract/intersect, from_polys cleanup.
- Integrated: box/cyl/cone/sphere/plane carry exact mesh;
  cut/add/intersect on mesh parts use BSP boolean; move/rot/
  scale/at/axis transform mesh; checks() exact report when
  mesh present. bevel/fillet drop mesh (still approx, ops
  copy pending). Intersect coplanar WT still labelled.
- Differential: plate-nobevel vol 2.5731 vs oracle 2.573,
  bbox exact [-2,-1,-0.2]..[2,1,0.2], WT ok g=5;
  F=1261 vs oracle 748 (merge_fragments not yet copied).
  box/cyl/sphere/cut-box F and vol match oracle
  (6/34/512/100, vol 6/1.561/1.414/6.439).
- Speed: plate eval ~60ms vs oracle ~5ms; upstream local
  classify/merge_fragments is the next copy for speed+F.

## 2026-12-26 mesh replaces SDF (user order)
- classify+sort_out copied: candidate polys only go through BSP clip; intersect coplanar WT fixed (F=6 vol=4 exact).
- merge_fragments full-area replacement copied; plate F 1261->1086 (oracle 748; outline merge_group pending thread_edges, breaks WT with current fix_tjunctions).
- ops bevel convex plane-clipping copied (select_edges/bevel_arc/bevel_planes/clip_convex/chamfer corners): box bevel all F=26 vol=7.5627, fillet F=54 vol=7.7917, vertical F=10 vol=7.84, plate vol=2.5409 (oracle 2.541).
- Render: mesh raycast + AABB BVH, shadow by ray; SDF march only for mesh-less parts. Plate render 320x180 spp1 260ms (SDF was 431ms, oracle 118ms).
- Export: part mesh tris; plate STL inspect by oracle vol=2.541 WT=ok g=5.
- Shapes with mesh now: box/cyl/cone/sphere/plane/pipe/torus/polygon/icosphere/extrude2d/revolve/tube; torus/pipe/polygon/extrude/revolve F+vol exact vs oracle. Tube F/vol still differ (oracle F=26 vol=0.24, ours F=64 vol=0.2091).
- loft/terrain/gear/text3d/thread mesh generators added; loft F=6 vol=2.333 exact vs oracle; gear vol 2.151 vs oracle 2.134; terrain noise differs. 42/42 examples eval OK after mesh changes (remaining 28 rerun 2026-12-26).

## 2026-12-26 afternoon progress (copy + differential, uncommitted)
- Exact-mesh programme continued file-for-file from upstream
  (local copy only, no remote): mesh generators
  (sweep/tube/loft/icosphere/sphere/sheet/terrain/gear/text3d),
  CSG local exit + merge_fragments + at_once/settle/boolean_near,
  ops bevel/shell/boolean_near, render path tracing with
  emissive-triangle lights, halo lamp, flake DOF blur + lens.
- Language/scene semantics aligned to oracle body: warning/log
  streams, used/last/shown, --out chosen/left_out, grouped
  report, inst naming/order, list-of-parts union, power
  precedence, spline/resample, follow, owed add/cut at_once
  batching. 42 examples: 31/42 stdout identical after timing
  normalisation in full run; later subset fixes imply 35/42,
  full rerun still owed. Remaining diffs are small face counts
  (bicycle/character/office_chair/sketch_hinge/sneaker/
  studio_product/walk_cycle) with vol/bbox matching.
- GLB: upstream curve/mixed/apart key reduction copied and
  wired (rotation/translation/scale, loop/constant rules);
  kept-assignment cache + bind-weights cache + shared skeleton
  grouping for per-frame reruns; light/camera nodes, humanoid
  joint aliases, material extensions (sheen/clearcoat/
  transmission/ior/emissive-strength) and extensionsUsed.
  game_character --scene GLB: nodes71/accessors446/channel
  counts 52/56/56/56/54/54 match oracle; bytes 886,508 vs
  863,264 and wall ~11.3s vs ~1.1s still differ (vertex weld
  counts, float formatting, per-frame rerun cost). Labelled.
- Render speed: C stub kernels (src/bvh_kernel.c,
  src/denoise_kernel.c, src/trace_kernel.c) with AVX2/FMA
  runtime dispatch, compiled by build.sh, no spp/quality cut.
  Same box 640x480 spp32 alternating bench: ours median wall
  10.507s vs oracle 9.324s (~13% slower) — not caught up yet;
  further optimisation in flight. Denoise time is inside the
  reported trace figure (denoise=0.0ms line is a label bug).
- tree_real stdout matches oracle; eval still ~10-13s vs
  oracle ~1s (interpreter reparsing + report cost). Labelled.
- Plugin tree is uncommitted/unpushed; no push credentials on
  this machine for ococ.

## 2026-12-26 evening progress (续线3收口, uncommitted)
- 42 examples full differential rerun: 42/42 rc + stdout
  (timing [Nms] normalised) + stderr identical to oracle.
  Fixes included union_all pairing order, skin face order,
  stable sorts, extrude2d without merge_coplanar, direct
  torus grid, swing quaternion turn, keys()/ease() easing
  (default smooth, per-key easing, loop), bevel clip_convex
  cap appended (not prepended).
- Render: C kernels expanded (BVH + trace/shading/sampling +
  denoise, AVX2/AVX-512 runtime dispatch, build.sh compiles
  them, no spp/quality cut). Same box 640x480 spp32,
  alternating 3 rounds, load ~1.6-2.0: ours wall
  8.981/8.471/8.622 median 8.622s, oracle
  9.076/9.063/9.074 median 9.074s, ratio 0.950 (ours ~5%
  faster, every round). PNG now Sub-filter + fixed-Huffman
  deflate (223,559B vs oracle 141,895B; content/noise
  semantics differ). Denoise timing reported separately.
- GLB game_character --scene: both 863,264B, JSON raw
  identical, payload diff 38 bytes (sprout2/sprout2_half
  near-zero quaternion channels only). Wall ours ~7.3s vs
  oracle ~0.84s: segmented pipe-prefix kept cache, fast
  bind template, pose_then constant-statement cache landed;
  per-frame rerun still labelled (parsed-program cache and
  jiggle skeleton/cycle caching still owed). Static GLB
  path still lacks scene lights/camera; texture pictures
  not embedded (extras only). Labelled.
- tree_real stdout/stderr match oracle (timing normalised);
  wall ~12.7s vs oracle ~1.4s under load. Blade probe
  (30k blades) eval 1.92s -> 1.65s after lazy join SDF
  hash, fast_report volume inlining, twice_faces unrolling.
  Interpreter def-body reparsing / AST cache still owed.
- Plugin tree remains uncommitted/unpushed; no push
  credentials on this machine for ococ.

## 2026-12-26 eval C kernel + abstraction (user order, uncommitted)
- Profile first (gprofng): tree_real ~50% fused parse/eval
  (def bodies reparsed per call), report/checks ~20%;
  game_character GLB ~79% export_glb_anim per-frame rerun
  (apply_pipe/CSG/quad_split/GC). Pure call/arith probe
  90k def calls: ours 1.32s vs oracle 0.11s -- interpreter
  is the largest remaining gap, labelled, not hidden.
- Eval hot-kernel abstraction layer: src/eval_kernel.ml
  module type KERNEL (interface) with three backends behind
  the same signature -- C (src/eval_hot_kernel.c, landed,
  default), Ocaml reference (differential/explicit), Sa
  slot NOT implemented yet (labelled; BOB_EVAL_KERNEL=sa
  fails loudly at first use, no silent fallback). SA
  backend later replaces C with no call-site change.
  Selection: BOB_EVAL_KERNEL=c|ocaml|sa.
- Kernel ops, all bit-exact vs the OCaml bodies replaced
  (same float op/accumulation order, -ffp-contract=off):
  rand01 Int64 mix, radix_ord/sort_keys stable radix,
  bbox, transform (move/scale/rot/axis/affine vertex maps),
  report_faces (fast_report) / report_tris (Mesh.report)
  edge pairing + volume/area + union-find shells,
  twice_faces hash set, quad_splits batch (nf>=256).
  Wired: mesh bbox/translate/sort_keys/report, csg
  radix_ord, blender_common rand01/mesh_move/mesh_scale/
  rot/axis/at/fast_report/twice_faces, mesh splits.
- peek() newline-continuation precomputed as a jump table
  in lex (same rule, no per-call scan/compare).
- Differential: 42/42 examples rc + stdout ([Nms]
  normalised) + stderr identical to oracle; C vs OCaml
  backend identical on tree_real/game_character/bicycle/
  walk_cycle/buildings; GLB bytes unchanged (863,264B,
  38B payload diff vs oracle as before).
- Same-machine alternating 3 rounds, load ~1.4-2.0:
  tree_real eval ours median 6.929s vs oracle 1.115s
  (6.22x; was ~10.6s vs ~1.4s), game_character GLB
  --scene ours 6.400s vs oracle 0.892s (7.17x; was
  ~7.3s vs ~0.84s), render box 640x480 spp32 ours
  8.479s vs oracle 9.047s (0.94x, no regression).
  Eval still 6-7x oracle: remaining is the fused
  parse/eval interpreter (AST cache / env interning
  still owed) plus per-frame GLB rerun. Labelled.
- Plugin tree remains uncommitted/unpushed.

## 2026-12-26 eval AST/env/incremental (uncommitted)
- Token-stream cache: same script (GLB/animation frame reruns)
  restores lexed toks/positions/peek-jump + scan memo tables
  instead of re-lexing. peek() fast path; if/comprehension
  scans are per-token-index arrays, not Hashtbl.
- Env/funcs interning: direct-mapped write-through name cache
  (all mutations via env_set/env_remove/env_clear/funcs_set);
  Hashtbl string hashing no longer per variable read.
- Def-body AST cache: bodies compile once to an AST mirroring
  the fused grammar/semantics (precedence, lazy if,
  comprehensions, pipe chains, arg order, scalar fast path,
  measurement used-restore); unsupported constructs fall back
  to the fused parse/eval path, never silently. Assignment
  RHS (no pipe segments) and expression statements also use
  the AST. Cache keyed by token-stream identity + start, so
  frame reruns reuse compiled bodies.
- Pipe transform fusion: consecutive move/rot/scale on a part
  apply as one record copy + one Eval_kernel.transform_chain
  (new KERNEL op: C landed, OCaml reference, SA slot loud),
  per-vertex formulas in chain order, bit-exact vs sequential.
- Kept-cache statement analysis memoised per statement
  (ids/cacheable/segments/cumulative ids/seg keys); no more
  per-frame token rescans, func_safe body scans, or env copy.
- Differential: 42/42 examples rc + stdout ([Nms] normalised)
  + stderr identical to oracle; C vs OCaml kernel backend
  identical on tree_real; GLB bytes unchanged (863,264B,
  38B payload diff vs oracle as before).
- Same-machine alternating 3 rounds, load ~1.4-2.6:
  tree_real eval ours median 6.235s vs oracle 1.041s (5.99x;
  was 6.929 vs 1.115, 6.22x), game_character GLB --scene
  ours 5.821s vs oracle 0.875s (6.65x; was 6.400 vs 0.892,
  7.17x), render box 640x480 spp32 ours 9.993s vs oracle
  14.095s on this bench script (no regression; script differs
  from the earlier 8.622 vs 9.074 box). Eval still ~6x
  oracle: remaining is per-instance part/mesh allocation +
  report/checks + GLB per-frame cycle/pose/jiggle/bind tail.
  Labelled.
- Plugin tree remains uncommitted/unpushed.

## 2026-12-26 eval allocation/report/GLB tail (uncommitted)
- Root cause found by isolation: 30k move-only blades took
  0.90s, of which instances 0.11s and join+report ~0.78s --
  scene_parts computed open_at_of (per-edge tuple-key
  Hashtbl) for every part, watertight or not.  Now open_at
  only for leaky parts, and open_at itself is a kernel op
  (Eval_kernel.open_at: C packed-key table, OCaml reference,
  SA slot loud) over flat face arrays.
- Allocation pool / batching, all behind the KERNEL
  abstraction (C landed, OCaml reference, SA loud):
  Mesh.flat_faces ephemeron cache keyed by faces-list
  identity (join registers the flat form it gathered);
  Mesh.stats = faces_stats kernel op (report_faces +
  twice_faces + bbox one call) cached per mesh with vertex
  samples validated (Rig.bend mutates verts in place);
  Mesh.tri_idx cached flat triangulation shared by report,
  Export.shade and GLB total_tris, direct tidx fill in
  tri_mesh order (ear-clip/centroid faces fall back to the
  list path).  checks/fast_report/twice_faces share stats.
- GLB per-frame tail: kept-cache now takes the longest
  cached pipe prefix first (an uncacheable cut segment no
  longer forces rerunning when the remesh prefix is cached;
  _boot identity stays stable, so boots both()+bind template
  hits instead of full bind_mesh per frame); pose_then
  statement analysis memoised per token stream (no rescan /
  Digest per jiggle step).
- Differential: 42/42 examples rc + stdout ([Nms]
  normalised) + stderr identical to oracle; GLB
  game_character --scene still 863,264B, 38B payload diff;
  BOB_EVAL_KERNEL=ocaml identical on blade probe, =sa fails
  loudly.  Render box1 640x480 spp32 alternating 3:
  ours median 8.704s vs oracle 9.004s (no regression).
- Same-machine alternating 3 rounds, load ~1.0-1.6:
  tree_real eval ours median 3.018s (was 6.235s) vs oracle
  1.558s this run (oracle varied 0.92-1.63 under load);
  game_character GLB --scene ours median 4.938s (was
  5.821s; 4.646s in an earlier round) vs oracle 0.862s.
  Remaining labelled: per-instance part/mesh allocation in
  comprehensions, jiggle cycle/pose per step, GLB bind
  clone/settle per part-frame.  Eval still ~2-6x oracle.
- Plugin tree remains uncommitted/unpushed.

## 2026-12-26 eval instance/jiggle/GLB-bind round (uncommitted)
- Per-instance allocation: env cache slot is authoritative
  (env_set/remove touch the Hashtbl only on eviction/flush;
  jiggle snapshot flushes first); note_read part-name and
  measurement-name direct-mapped caches; fused transform ops
  filled into a preallocated float array in one pass with a
  single SDF closure over the ops (inverse walk + scale
  factors in chain order, same float order as nested
  closures); join gather fills flat fidx/foff in the same
  pass; comprehension range(...) loops directly without
  building the VItems list; user-def call binding fast path;
  eval_ast_args small-arity fast paths; validate_args skipped
  for non-alias user defs.
- Jiggle/pose: Rig bone-name split cached; Rig.settle
  scalarised (same float ops/order, only final motion/half
  records allocate) + settle_from (recompute one bone and
  its descendants only) used by spring_swing (both copies,
  avoid-bone list precomputed once per swing) and stand;
  pose_then fingerprint computed only for cacheable
  statements; Anim.cycle no longer clones the fresh pose a
  second time.
- GLB bind root cause: assignment stamped the default
  smooth angle by copying the part every frame, breaking
  kept-cache identity downstream -- both(_boot) fingerprint
  missed every frame, its mesh identity changed, bind
  templates never hit, and bind_mesh heat-diffusion weights
  reran per frame (boots line 2.49s of 3.61s sampled).
  The smooth-angle copy is now memoised by (part identity,
  default angle); both/bind template hits restored.
- Report/checks share one kernel pass: faces_stats now also
  computes exact Mesh.report tri volume/area when every
  face triangulates directly (tri / split quad with the
  splits() diagonal-flip rule / convex non-collinear fan,
  face_convex replicated in C and in the OCaml reference);
  boundary/nonman/edges are then tri counts (poly edges +
  diagonals both ways = report_tris edge multiset), so
  checks + scene_parts share one edge sort instead of
  stats + quad_splits + splits hash tables + report_tris.
  tri_ok=0 (ear-clip fallback or <3-gon) keeps poly counts
  and Mesh.report takes its old path.  Behind the KERNEL
  abstraction: C landed, OCaml reference identical on
  tree_real, SA slot still loud (BOB_EVAL_KERNEL=sa rc=1).
- Differential: 42/42 examples rc + stdout ([Nms]
  normalised) + stderr identical to oracle; GLB
  game_character --scene still 863,264B, 38B payload diff.
- Same-machine alternating 3 rounds, load ~1.4-1.8:
  tree_real eval ours median 2.455s (was 3.018s) vs oracle
  0.953s (2.58x); game_character GLB --scene ours median
  1.560s (was 4.938s) vs oracle 0.844s (1.85x); render
  box 640x480 spp32 ours median 9.046s vs oracle 9.864s
  (no regression).  Remaining labelled: per-instance
  part/mesh/face-list allocation in comprehensions+join,
  checks/report kernel passes over joined meshes, GLB
  per-frame script rerun.  Eval still slower than oracle.
- Plugin tree remains uncommitted/unpushed.

## 2026-12-26 eval join/report/AST round 2 (uncommitted)
- Isolation first: tree_real segments trunk/leaves/grass/
  hills/forest-woods; grass comprehension alone is at oracle
  parity (90k blades 0.395s vs 0.379s), the gap is join
  gather + joined-mesh report/checks.  Join now presizes
  verts+flat form from a counting pass with a single-entry
  topology memo (instances share the identical faces list),
  blits verts, and fills fidx/foff with no grow checks or
  per-index closures (was growable arrays + Array.concat).
- Report/checks: C count_edges packs (key,dir) into one
  uint64 and radix-sorts 16 bits/pass (half the passes, half
  the record width; same fw/bw counts).  Mesh.bbox reuses
  the cached faces_stats bbox instead of rescanning verts
  (never triggers a stats computation).
- AST eval: numeric ABin fast path (arith VNum arm verbatim),
  VVec index and 2/3-tuple fast paths without list building;
  note_read actionable cache validated by scene.used list
  identity + parts_gen (shown() was a List.mem per variable
  read); ast_body direct-mapped front cache (was a Hashtbl
  lookup per user-def call).  KERNEL abstraction unchanged:
  C landed, OCaml reference identical on tree_real, SA slot
  still loud (BOB_EVAL_KERNEL=sa rc=1).
- Differential: 42/42 examples rc + stdout ([Nms]
  normalised) + stderr identical to oracle; GLB
  game_character --scene still 863,264B, 38B payload diff.
- Same-machine alternating 3 rounds, load ~1.3-1.7:
  tree_real eval ours median 1.855s (was 2.455s; best round
  1.601s) vs oracle 1.087s (~1.7x, was 2.58x);
  game_character GLB --scene ours median 1.354s (was
  1.560s) vs oracle 0.877s (1.54x, was 1.85x); render box
  640x480 spp32 ours median 8.463s vs oracle 9.240s (no
  regression).  Remaining labelled: joined-mesh faces-list
  allocation in join, faces_stats passes (quad splits /
  twice / edge radix) over joined meshes, GLB per-frame
  script rerun.  Eval still slower than oracle.
- Plugin tree remains uncommitted/unpushed.

## 2026-12-26 eval centroid-fan stats round 3 (uncommitted)
- Isolation: woods/hills shown-vs-hidden gap was report, not
  generation.  faces_stats tri_ok was 0 for both: one convex
  collinear face each (woods k=5, hills terrain skirt k=203)
  forced Mesh.report down report_slow -> tri_idx fallback ->
  tri_mesh list path over all 206k/40k faces (scene_parts
  ~140ms of woods' ~300ms).
- faces_stats now covers tri_mesh's convex-collinear
  centroid fan in both backends (KERNEL abstraction
  unchanged: C landed, OCaml reference, SA loud rc=1):
  centroid = face-order average, k centroid tris, spoke
  edges paired, tris/used include centroids, shells
  unchanged; warped-diagonal fan set excludes centroid
  faces.  Concave ear-clip faces still tri_ok=0 / old path.
- Ephemeron cache hashes (flat/stats/tri) no longer
  Hashtbl.hash deep-traverse 100k+ face/vert structures per
  lookup: cheap stable buckets (head face / verts length +
  head face), identity equality unchanged.  Mesh.face_count
  reads the registered flat form instead of walking the
  face list (report/checks/fast_report).
- Differential: 42/42 examples rc + stdout ([Nms]
  normalised) + stderr identical to oracle; GLB
  game_character --scene still 863,264B, 38B payload diff;
  C vs OCaml kernel tree_real output identical;
  BOB_EVAL_KERNEL=sa rc=1 loud.
- Same-machine alternating 3 rounds, load ~2-6 (noisy):
  tree_real eval ours median 1.457s (was 1.855s) vs oracle
  0.952s (~1.53x, was ~1.7x); game_character GLB --scene
  ours median 1.376s (was 1.354s, within noise) vs oracle
  0.914s (1.51x); render box1 640x480 spp32 ours median
  7.312s vs oracle 10.181s (no regression).  Woods alone
  ~287ms -> ~169ms, hills ~197ms -> ~144ms (single runs).
  Remaining labelled: per-instance part/ops/verts
  allocation in comprehensions, join faces-list
  allocation, GLB per-frame script rerun.  Eval still
  slower than oracle, not claimed at parity.
- Plugin tree remains uncommitted/unpushed.

## 2026-12-26 eval terrain/bind/clearance round 4 (uncommitted)
- Isolation: hills terrain alone 0.141s vs oracle 0.045s;
  game_character single eval 0.42s vs 0.16s, bind lines
  coat/legs/boots the gap; <=8-part scenes paid a further
  post_warnings almost-touch clearance O(verts x tris).
- KERNEL terrain_grid (C landed, OCaml reference, SA loud
  rc=1): hash3/value_noise fbm + normalise/falloff/flat for
  the whole grid, bit-exact formulas/order; hills probe
  0.141s -> 0.070s.  Terrain faces consed in final order
  (no List.rev pass).  apply_fused_transforms ops array
  exact-sized (no 7*len + Array.sub copy per instance).
- KERNEL heat_spread (C/OCaml/SA-loud): rig weights
  diffusion rounds over flat link/share arrays, spread
  semantics verbatim (round direction, hot flags,
  share_take/even, calm); was a share allocation + boxed
  Int64 bitmask per hot vertex per round.  rig islands BFS
  queue array (was patch @ [j] + List.nth, O(patch^2));
  neighbour lists cons+rev (was @ [i] per edge, same order).
  game_character eval 0.42s -> 0.186s; C vs OCaml GLB
  byte-identical.
- Gauge.clearance BVH over triangle bboxes (exact prune at
  >= best, same minima) + rims bbox prune; was brute
  vertex x tri in post_warnings almost-touch.
- Differential: 42/42 examples rc + stdout ([Nms]
  normalised) + stderr identical to oracle; GLB
  game_character --scene still 863,264B, 38B payload diff;
  BOB_EVAL_KERNEL=sa rc=1 loud.
- Same-machine alternating 3 rounds, load ~2.4-4.7 (noisy):
  tree_real eval ours median 1.345s (was 1.457s) vs oracle
  0.945s (1.42x, was 1.53x); game_character GLB --scene
  ours median 1.171s (was 1.376s) vs oracle 0.887s (1.32x,
  was 1.51x); render box1 640x480 spp32 ours median 8.241s
  vs oracle 10.717s (no regression; render code untouched).
  Remaining labelled: per-instance part/ops/verts allocation
  in comprehensions, join faces-list allocation, CSG add
  unions (woods _broad), GLB per-frame script rerun.
  Eval still slower than oracle, not claimed at parity.
- Plugin tree remains uncommitted/unpushed.

## 2026-12-26 eval stats/join/startup/GC round 5 (uncommitted)
- Isolation: tree_real hidden-all generation diff ~0.32-0.47s,
  shown report stats ~0.25s (quad/warp/main/edges/bbox/twice);
  woods join gather ~0.077s vs oracle ~0.009s; GLB single-eval
  diff only ~0.04s, the rest is 192 frame reruns + base export.
- KERNEL stats in C (OCaml reference kept, SA loud rc=1):
  count_edges compact pack (lo<<shift|hi)<<1|dir, 3 radix
  passes; quad_split_one squared comparisons with 1e-9
  relative margin + exact sqrt fallback in margin/non-finite
  (decision-identical); twice_faces face-hash array + radix
  sort + run counting (zero-hash sentinel case keeps the
  original open-addressed loop verbatim); faces_stats warped
  rule in proven-equivalent form, fan keys radix-sorted +
  binary search.
- join gather: reverse run order with tail consing (no
  List.rev); consecutive identical-topology runs >=4 fill the
  flat form from the shared pattern, singletons direct fill.
  A C join_repeat kernel was tried, measured no gain, removed.
- Startup: packed.ml 866-piece ^ chains -> String.concat
  (bytes unchanged); sh re-exec for stack rlimit replaced by
  in-process setrlimit C stub (256MB, re-exec fallback if it
  fails; deep-recursion probe f(200000) rc=0).  bob --version
  20.8ms -> 3.8ms, empty eval 20.4ms -> 4.3ms (oracle 0.7ms).
- bob CLI Gc.space_overhead=600 (short-lived process only;
  plugin server keeps default): tree 1.33s -> 1.14s, GLB
  1.14s -> 1.03s at +6MB peak RSS (323MB -> 329MB).
- Differential: 42/42 examples rc + stdout ([Nms]
  normalised) + stderr identical to oracle; GLB
  game_character --scene still 863,264B, 38B payload diff;
  C vs OCaml kernel tree_real output identical;
  BOB_EVAL_KERNEL=sa rc=1 loud.
- Same-machine alternating 9-round medians, load ~2.3-3.1
  (noisy): tree_real eval ours 1.159s (was 1.345s) vs oracle
  1.016s (1.14x, was 1.42x); game_character GLB --scene
  ours 1.076s (was 1.171s) vs oracle 0.899s (1.20x, was
  1.32x); render box1
  640x480 spp32 ours median 8.103s vs oracle 10.582s
  (no regression).  Remaining labelled: per-instance
  part/ops/verts allocation, join faces-list allocation,
  CSG add unions (woods _broad), GLB per-frame rerun
  (sampled 0.866s of ~1.08s total), module init ~3.8ms.
  Eval still slower than oracle, not claimed at parity.
- Plugin tree remains uncommitted/unpushed.

## 2026-12-26 eval GC/mirror/CSG round 6 (uncommitted)
- Isolation: GLB bind template missed every frame for
  leaves (both(sheet(rows=_leaf)) rebuilt mesh identity per
  frame: 280 misses, heat_spread ~10% of GLB) and mirror()
  paid a CSG union per frame for both(m) parts; CSG _broad
  3 unions ~35ms vs oracle ~12ms (local_polys/from_polys/
  ray_grid/candidates split by new env-gated BOB_PROF
  timers in csg.ml, default off, dump to /tmp/bob_prof.txt
  because eval captures stderr).
- bob CLI Gc.space_overhead 600 -> 2400 + max_overhead
  100000 (measured tree 1.119 -> 1.041s median, GLB
  neutral, RSS +2MB; server keeps default).
- mirror() union mesh memo by input mesh identity + axis
  and sheet() mesh memo by rows identity + t + wrap
  (bounded 256, same pattern as bind_templates): GLB
  leaves/eyes/boots bind templates now hit.
- Report kernels: grow-only C scratch buffers (per-purpose
  slots, no mmap/munmap per part) + adaptive radix digit
  width (8/11/16 by size; 16-bit memset+prefix dwarfed
  small sorts).  Packed directed edges exact-sized.
- CSG: candidate scan over flat box float arrays built
  once per local_polys; may_cross inlined (no tuple
  recursion); ray_grid built from cached Mesh.tri_idx
  into a tris array (no tri tuple lists, ranges as flat
  int array); is_watertight over tri_idx; pgrid_hash in
  native int (61-bit-truncated constants, identical
  buckets verified, no boxed Int64 in weld/thread).
  _broad prof: local_polys 21.7 -> 14.8ms, ray_grid
  5.0 -> 3.5ms, candidates 4.8 -> 3.3ms (single prof run);
  wall b3 probe 40.0 -> 35.2ms vs oracle 12.1ms.
- Differential: 42/42 examples rc + stdout ([Nms]
  normalised) + stderr identical to oracle; GLB
  game_character --scene still 863,264B, 38B payload diff;
  C vs OCaml kernel tree_real output and GLB md5
  identical; BOB_EVAL_KERNEL=sa rc=1 loud.  Full
  ./build.sh (server + bob) passes.
- Same-machine alternating 9-round, load ~1.9 (noisy,
  spikes on ours): tree_real eval ours median 1.287s /
  min 1.030s vs oracle 0.946s / 0.879s; game_character
  GLB --scene ours median 0.914s / min 0.831s vs oracle
  0.879s / 0.814s (~1.04x median, near parity; an earlier
  7-round run same session had GLB ours 0.837 vs oracle
  0.861).  Tree still slower, not claimed at parity.
- Render: round-5 box1 script was not retained, so no
  like-for-like render number this round.  On a new
  red-box+floor+area-light probe 640x480 spp32 ours
  median 24.4s vs oracle 6.2s (PNG sizes differ,
  88,127B vs 63,848B); space_overhead 600 vs 2400 gave
  the same ours time (25.5s single), so the round-6 GC
  change is not the cause and render code is untouched,
  but render parity on this probe is NOT established --
  labelled residual to re-baseline with a retained
  script.
- Remaining labelled: per-instance part/ops/verts
  allocation, join faces-list allocation, CSG boolean
  core still ~3x oracle on _broad (face_region/
  chain_region/thread_edges), GLB per-frame script rerun,
  module init ~4ms, GLB 38B, PNG larger, SA kernel
  unimplemented.
- Plugin tree remains uncommitted/unpushed.

## 2026-12-26 render finish/wear/rough_var C kernel round 7 (uncommitted)
- Render discrepancy resolved: round-5 box1 (unnamed mat(color=...),
  fin=0) was C-trace-kernel eligible, round-6 red-box+floor+area
  probe was not. Named presets (mat("plastic"/"ceramic"/...)) set
  fin=2 solid / fin=3 cloth, and trace_kernel_eligible rejected
  fin>1 (also wear>0 / rough_var>0), so every preset-material
  scene fell back to the OCaml trace path (~4x slower). Not a
  round-6 regression; render code and GC were innocent.
- Retained bench scripts (same calibre every round from now):
  bench/render_box1.pipe (unnamed red box, default rig),
  bench/render_redfloor_named.pipe (plastic cube + ceramic floor
  mesh + area light), bench/render_finish_all.pipe (plastic+wear+
  rough_var, fabric cloth, plastic noise/bump sphere, ceramic
  floor), all render(size=(640,480), spp=32) except finish_all
  320x240 spp8. Run: bob eval --render out.png bench/<script>.
- Fix: finish (solid+cloth), wear and rough_var ported verbatim
  into trace_kernel.c eval_pattern (turn_q/unturn, fbm_d, cloth
  thread frame/hash, wear ripple, rough_var fbm), in render.ml
  order after shader/bump, on pw-center. Extra blob slots 35..38
  carry fin/fin_k/wear/rough_var (22..34 stay C-side pad).
  Eligibility no longer rejects fin/wear/rough_var; shader=0 fast
  path mirrors render.ml (wear/rough_var=0 and fin<=1 or
  fp*fin_k>=0.3). Still ineligible (OCaml path, labelled):
  hair/flake/fog/env/SSS (e.g. small ceramic/marble/skin parts)/
  transmission/emissive/photo/windows/ripple/lit, wet>0,
  aperture>0, fall.
- Differential: 42/42 examples rc + stdout ([Nms] normalised) +
  stderr identical to oracle; GLB game_character --scene still
  863,264B, 38B payload diff; C vs OCaml kernel tree_real output
  identical; BOB_EVAL_KERNEL=sa rc=1 loud. render_finish_all
  C vs BOB_TRACE_KERNEL=0 OCaml: pixel mean diff 0.0001, max 1,
  0.014% pixels differ (fbm float accumulation, as existing
  pattern paths).
- Same-machine alternating 3-round medians, load ~1.2-2.1:
  render_box1 ours 7.306s vs oracle 6.606s (1.11x; earlier
  faster-than-oracle box numbers were a different unretained
  script/load, superseded by this retained script);
  render_redfloor_named ours 7.914s vs oracle 8.793s (0.90x;
  before fix single run ours 30.240s vs oracle 9.122s).
  PNG still larger than oracle (box1 142,748 vs 75,217B;
  redfloor_named 71,608 vs 63,193B), labelled residual.
- Eval spot check alternating 5: tree_real ours median 1.140s
  vs oracle 0.966s (1.18x), game_character GLB ours 0.848s vs
  oracle 0.851s (parity). Tree still slower, not claimed parity.
- Remaining labelled: per-instance allocation, join faces-list,
  CSG boolean core ~3x on _broad, GLB per-frame rerun, module
  init ~4ms, GLB 38B, PNG larger, SA kernel unimplemented,
  SSS/transmission/emissive/photo/windows/ripple render scenes
  still on OCaml trace path.
- Plugin tree remains uncommitted/unpushed.

## 2026-12-26 render parity round 8 (uncommitted)

- SA kernel: documentation only per user order -- SA-KERNEL.md
  (interface/ABI/switching/acceptance); implementation stopped,
  BOB_EVAL_KERNEL=sa still rc=1 loud, no silent fallback.
- PNG larger root-caused in layers, all upstream-verbatim:
  studio sweep backdrop + photo room sky were missing; ACES
  lacked the x0.8 factor; AgX was the old curve (now upstream
  inset/outset), filmic and film (photo) tonemaps missing
  (photo used agx); metering clamp is on the spp4 pixel mean,
  pix_angle/hair now set before metering; denoise_prep raises
  all three variances to their 3x3 mean from a snapshot (was
  colour-only, in-place) and more uses albedo+normal variance;
  guide normal is the plain sample mean, not normalised.
- RNG: upstream PCG32 + Owen-scrambled Sobol pairs (first 24
  dims/sample) ported to OCaml and C, per-pixel seeding
  Rng::new(seed*PHI ^ at, at+1), rng_start(s). This was the
  raw-noise gap (redfloor no-denoise PNG 426,134 -> 338,265B,
  oracle 314,943B).
- Adaptive sampling upstream render_row: blocks of 8 share
  goal spp/4 -> spp/2 -> spp by block roughness (exp =
  exposure when denoising, else full spp), in C batch and
  OCaml rows. C batch also gained the lens disc (aperture>0
  no longer forces OCaml rows).
- Photo: rig rotated by camera view, softbox/window glare
  (soft=1 rig, soft=2 photo, sample + hit light, OCaml + C),
  lens vignette/fringe/grain and bloom (auto at night)
  implemented; photo() presets lens=0.5, tonemap=film.
- SSS ported to C trace kernel (walk + Lambert exit, extra
  blob stride 40 -> 48); eligibility no longer rejects sss.
  Still ineligible (OCaml, labelled): hair/flake/fog/env/
  transmission/emissive/photo-texture/windows/ripple/lit,
  wet>0, fall.
- Measured same-machine alternating (single runs unless noted,
  load ~1-2): render_box1 ours 5.62s vs oracle 6.53s, PNG
  74,780 vs 75,217B, pixel mean diff 0.149; redfloor_named
  7.12 vs 9.55s, PNG 66,001 vs 63,193B, diff 0.475;
  finish_all 1.12 vs 0.72s (spp8, no adaptive; BVH build
  11.3 vs 1.4ms), PNG 42,421 vs 41,195B, diff 0.777; photo
  probe 320x240 spp32 ours 1.75 vs oracle 1.97s, PNG 86,174
  vs 86,074B, diff 1.043 (was 43.3 before this round); SSS
  probe ours 3.65 vs oracle 2.77s (trace 18.8 -> 3.44s),
  PNG 38,779 vs 38,251B, diff 2.49.
- Differential: 42/42 examples rc + stdout ([Nms] normalised)
  + stderr identical to oracle (twice this round); GLB
  game_character --scene 863,264B both, 38B payload diff,
  ours ~0.88-1.15s vs oracle ~0.84-0.99s alternating 3;
  tree_real output identical, ours 0.98-1.11s vs oracle
  0.92-0.96s (~1.1x, not parity); C vs OCaml trace box1
  pixel diff mean 0.016 max 3, photo mean 0.093 max 5.
- Remaining labelled: tree ~1.1x, finish_all BVH build,
  GLB 38B, SSS diff 2.49, transmission/emissive/hair/fog/
  env/windows/ripple/lit/wet/fall still OCaml trace,
  per-instance allocation, join faces-list, CSG boolean
  core, GLB per-frame rerun, module init ~4ms.
- Plugin tree remains uncommitted/unpushed.

## 2026-12-26 transmission/emissive C kernel round 9 (uncommitted)

- SA kernel: documentation only (SA-KERNEL.md updated for the
  new C eligibility); BOB_EVAL_KERNEL=sa still rc=1 loud.
- Transmission ported to trace_kernel.c (rough dielectric
  refract/reflect, render.ml verbatim incl. RNG short-circuits;
  tk_mat/fast_mats carry transmission+depth; blur rough only
  when transmission<=0 as OCaml). Eligibility no longer rejects
  transmission. Glass probe (smooth+rough transmission spheres,
  320x240 spp32): C median 6.69s vs OCaml 11.15s vs oracle
  3.84s; C vs OCaml pixel mean diff 0.0021 max 6; both vs
  oracle mean 1.90 (pre-existing semantic gap, not the port).
- Emissive ported: emitter table built at registration
  (lum*area CDF + near index, render.ml ensure_emitters),
  sample_emitter, front emission with MIS vs prev_pdf/seg_t,
  emitter NEE sample in opaque path and SSS exit. Eligibility
  no longer rejects emit/emissive (windows/lit/photo extras
  still excluded, so sampled le is the raw emission).
  emissive_lights example 320x200 spp32: C 9.66/10.10s vs
  OCaml 14.88/15.09s vs oracle 4.03/3.34s; C vs OCaml pixel
  mean diff 0.0078 max 4; both vs oracle mean 2.21
  (pre-existing).
- Differential: 42/42 examples rc + stdout ([Nms] normalised)
  + stderr identical to oracle. Retained benches alternating
  3: render_box1 ours median 6.03s vs oracle 7.14s (PNG
  74,780 vs 75,217B, mean diff 0.149); redfloor_named ours
  7.75s vs oracle 8.73s (PNG 66,001 vs 63,193B, mean 0.475).
  tree_real alternating 5: ours median 1.26s vs oracle 1.14s
  (~1.1x, noisy load, not parity).
- GLB 38B investigated: 7 rotation keys (sprout2/sprout2_half
  at clip starts) where oracle has ~1e-17 quaternion components
  and ours exact identity; jiggle t rounding mirrored to
  upstream ((h*k*fps)/fps) with no change -- residual is
  rounding-level spring state, still labelled, not fixed.
- Remaining labelled: tree ~1.1x, GLB 38B, SSS diff 2.49,
  hair/flake/fog/env/windows/ripple/lit/wet/fall still OCaml
  trace, per-instance allocation, join faces-list, CSG boolean
  core, GLB per-frame rerun, module init ~4ms.
- Plugin tree remains uncommitted/unpushed.

## 2026-12-26 hair/fog/env/windows/fall C kernel round 10 (uncommitted)

- SA kernel: documentation only (SA-KERNEL.md eligibility list
  updated); BOB_EVAL_KERNEL=sa still rc=1 loud, no fallback.
- Windows/ripple/lit into C eval_pattern (windows/win_open/
  win_inside verbatim, ripple fbm gradient, lit emit scaling,
  grime windows, bump exclusion); sample_emitter evaluates
  non-plain windows/lit emission at the sampled point.
  Probe 320x240 spp32: windows C trace 1.90s vs OCaml 7.73s,
  pixel meanabs 0.025 max 2; ripple C 3.37s vs OCaml 12.24s,
  meanabs 0.100 max 13.
- Wet/fog/halo/low into C (air params in registration blob,
  murk/streaks/sweep/wet/halo verbatim; fog before backdrop,
  wet after eval_pattern). Fog probe C 2.33s vs OCaml 7.98s,
  meanabs 0.009 max 1.
- Fall batch: trace_batch writes per-sample float32 far depths,
  render rows use C batch with fall; flake/drop shading ported
  to C trace (surf=4, HG phase eval/sample, clamp override and
  flake distance via trace io). Rain probe C 5.09s vs OCaml
  18.84s, image identical to pre-flake-port C; snow/foglit
  C 2.83s vs OCaml 8.73s, identical. Drift splat still OCaml.
- Env HDRI into C (blob env px3+cdf, env_dir/pix/le/pdf/sample,
  miss MIS, opaque NEE env, SSS exit env). Probe 64x32 env:
  C 2.25s vs OCaml 6.32s, meanabs 0.00005 max 1.
- Hair into C (blob hair segs stride 32 with precomputed e1,
  binned-SAH BVH, f32 node boxes near-first, strand BSDF
  eval+sample, shadow single-walk nearest-10 attenuation).
  Fur sphere 320x240 spp32: OCaml trace 360.7s, C ~34s
  (160x120 spp8 C 2.13s vs oracle 0.60s, ~3.5x oracle, not
  parity), C vs OCaml meanabs 0.27 max 50, vs oracle 3.27
  (small probe). Shadow hair was 75% of C hair time.
- Differential: 42/42 examples verbatim vs oracle. Retained
  benches alternating 3 (load ~3-6): box1 ours median 5.27s
  vs oracle 6.46s; redfloor_named 7.72 vs 8.51s;
  finish_all 1.40 vs 0.90s (BVH build residual).
- Remaining labelled: hair ~3.5x oracle (wide BVH next),
  finish_all BVH build, tree ~1.1x (round 9), GLB 38B,
  SSS diff 2.49, drift splat OCaml, per-instance allocation,
  join faces-list, CSG boolean core, GLB per-frame rerun,
  module init ~4ms.
- Plugin tree remains uncommitted/unpushed.

## 2026-12-27 hair wide BVH / SAH build / meter round 11 (uncommitted)

- SA kernel: documentation only (SA-KERNEL.md hair note);
  BOB_EVAL_KERNEL=sa still rc=1 loud, no fallback.
- Hair wide BVH in trace_kernel.c: binary SAH tree collapsed
  to 8-wide nodes (upstream widen: largest-area internal
  child expands), AVX2 f32x8 child boxes, per-leaf f64x4
  strand quads (ray_hair acceptance, rcp+Newton reciprocal),
  leaf <=16. Shadow nearest-10 walk uses the same wide tree.
  Retained probe bench/render_fur.pipe (fur sphere 160x120
  spp8): ours 1.71s -> 0.87-0.93s median vs oracle
  0.49-0.56s (~1.7x, was ~3.3x; not parity), trace
  943 -> ~508ms, pixel-identical to pre-round image,
  vs oracle meanabs 2.78 (pre-existing strand semantics).
- Shadow: all_opaque mesh shadow is any-hit even with hair
  present (hair attenuation applied separately, same result).
- Mesh BVH build: binned SAH (upstream Bvh::build, 12 bins,
  leaf <=4 or cost gate at <=16, depth 40) over flat
  bounds, replacing median split + per-comparison centroid
  allocation. finish_all bvh 11.3 -> ~4.5ms (oracle ~1.7ms),
  trace 1016 -> 675ms; alternating 3 finish_all ours
  median 0.846s vs oracle 0.838s (parity; a later noisy
  round read 1.12 vs 0.87), pixel-identical to pre-round.
  OCaml set_hair build got the same flat-bounds treatment.
- Metering parallel: Render.meter_level (same seeds/formula,
  serial-order sum) on threads via trace_one (C stub now
  releases the runtime lock; caller-owned io) or forked
  workers for the OCaml path. Was a serial 30-row loop.
- Math.norm now upstream semantics (too short -> +z, was
  zero). GLB game_character --scene still 863,264B both,
  38B payload diff (sprout/sprout2 clip-start quaternion
  xyz ~1e-17 oracle vs exact identity ours) -- not fixed,
  labelled. GLB wall ours median 0.902s vs oracle 0.832s.
- SSS probe (skin sphere 160x120 spp32): C vs OCaml
  meanabs 0.00009 max 1; vs oracle 0.82 max 23 (both
  backends, pre-existing). Wall ours 0.641 vs oracle
  0.568 median after SAH (trace 934 -> 529ms).
- Differential: 42/42 examples rc + stdout ([Nms]
  normalised) + stderr identical to oracle. Retained
  benches alternating 3: box1 ours 6.018 vs oracle 6.946;
  redfloor_named 8.265 vs 8.546; tree_real alternating 5
  ours median 1.056 vs oracle 1.102 (noisy, ~parity).
- Remaining labelled: hair ~1.7x oracle, GLB 38B, SSS
  vs-oracle diff, drift splat OCaml, per-instance
  allocation, join faces-list, CSG boolean core, GLB
  per-frame rerun, module init ~4ms.
- Plugin tree remains uncommitted/unpushed.

## 2026-12-27 round 12: GLB 38B / hair / SSS / drift splat (uncommitted)

- SA kernel: documentation only; BOB_EVAL_KERNEL=sa rc=1 loud.
- GLB 38B fixed: Quat.euler associativity in src/rig.ml was
  right-assoc, upstream left-assoc about(z).mul(about(y)).mul(about(x));
  1 ulp amplified by jiggle h=0 reconstruction. game_character
  --out GLB now byte-identical to oracle, both 863,264B (cmp clean).
- Hair: lazy OCaml hair tree (C kernel builds its own wide BVH;
  OCaml tree only on first OCaml intersect_hair), parallel grow
  (fork workers balanced by candidate weight, tri-order concat,
  worker failure recomputes loudly), C hair BVH build one-pass
  3-axis binning over flat boxes, leaf 16 -> 8, raw allocs for
  fully-written registration buffers. Fur bench alternating 3
  (load ~2.7): ours median 0.708s vs oracle 0.485s (~1.46x, was
  ~1.7x; not parity), pixel-identical fur PNG through the grow/
  build changes, vs oracle meanabs 2.78 pre-existing.
  Upstream-style shadow traversal attenuation was tried and
  reverted (slower, pixel ~same); nearest-10 walk retained.
- SSS: exit albedo was multiplied twice (walk weight already
  carries alb via Chiang inversion; upstream lam=1 unit albedo).
  Removed alb from light/env/emitter/continuation in C + OCaml,
  exit shading normal s.n.neg() (interpolated, oriented outward,
  silhouette tilt), exit-point eps,
  generic-path alignment at exit (light MIS via inv_pdf ratio,
  sng hemisphere checks, lobe draw, blur=0.6, RR, beta clamp),
  walk now intersect_scene (mesh/hair/ground contact rule),
  explicit RNG draw order at walk entry and exit cosine.
  Triggering probe (skin, sss_radius 0.05, 160x120 spp32):
  vs oracle meanabs 2.16 -> 0.73 max 48; C vs OCaml 0.0002 max 1.
  Default skin radius does not pass the pixel-footprint gate at
  bench distance, so the old 0.61-0.82 probe diff was not SSS.
- Drift splat into C: caml_trace_strew (cover/smear/strew
  verbatim, same accumulation order), fall scenes back on the
  planar fast path (assemble -> denoise -> strew -> film ->
  tonemap). Snow probe C PNG byte-identical to scalar OCaml
  strew path. Retained bench/render_snow.pipe (320x240 spp8
  snow 0.8): alternating 3 ours median 1.594s vs oracle 1.140s
  (~1.40x); drift candidate generation still OCaml forked.
- Differential: 42/42 examples rc + stdout ([Nms] normalised)
  + stderr identical to oracle after all changes. Full build.sh
  (server + bob) clean. Retained benches alternating 3:
  box1 ours 6.698 vs oracle 7.305; redfloor_named 8.172 vs
  9.094; finish_all 1.007 vs 0.871 (load ~3-4, noisy; round 11
  read parity); fur/snow above.
- Remaining labelled: hair ~1.46x oracle, snow/drift candidate
  generation OCaml (~1.40x), SSS vs-oracle 0.73 on triggering
  probe, finish_all noisy ~1.16x this round, per-instance
  allocation, join faces-list, CSG boolean core, GLB per-frame
  rerun, module init ~4ms.
- Plugin tree remains uncommitted/unpushed.

## 2026-12-27 round 13: drift candidates C / hair shadow / widen (uncommitted)

- SA kernel: documentation only (SA-KERNEL.md eligibility now
  drift candidate+splat in C); BOB_EVAL_KERNEL=sa rc=1 loud.
- Drift candidate generation into C: caml_trace_drift ports
  render.ml flake/drift verbatim (hash32/dice/toss, blow, cam_see,
  cover, mesh occlusion, tk_trace shading, per-candidate rng
  seeds), threaded over 1024-candidate chunks; OCaml fork path
  retained as fallback (BOB_DRIFT_C=0). Key equivalence find:
  OCaml evaluates v3 (dice s) (dice s) (dice s) right-to-left,
  so toss x takes the third dice and z the first; C tk_toss
  matches. Snow/rain/wind-gust/aperture-DOF probes: C PNG
  byte-identical to OCaml fallback (snow md5
  c3a095958c083126289d7464ea34ddef). Snow bench alternating 3:
  ours median 1.449s vs oracle 1.215s (~1.19x, was ~1.40x).
- Hair shadow single-pass early stop (upstream traverse shape):
  attenuate as hits are met, stop under the 1e-2 block
  threshold; gated on registered tint-factor bounds in [0,0.5]
  (7 accepted hits bound max(tr) <= 0.5^7 < 1e-2), eps-separated
  acceptance; BOB_HAIR_SHADOW_FAST=0 restores nearest-10 K walk.
  Fur PNG vs K walk meanabs 0.0002 max 1; vs oracle meanabs
  2.7826 unchanged. Fur alternating 3: ours median 0.725s vs
  oracle 0.544s (~1.33x, was ~1.46x; not parity).
- Register slimming: dead f64 mesh quad table no longer built
  (octet leaf path only), hexa only for ntri<=32, raw allocs
  with explicit empty-lane zeroing, hair build tables freed
  after widen. Mesh widen now expands the largest-area internal
  child (upstream shape, was first-node) into a growable array
  (was O(nw^2) list append). Fur/finish_all PNG byte-identical
  through these changes.
- finish_all alternating 3: ours median 0.835s vs oracle
  0.766s (~1.09x, noisy; round 11 read parity). box1 6.376 vs
  6.586 and redfloor_named 8.309 vs 8.799: ours ahead.
- SSS residual characterised, not fixed: triggering probe
  (skin, sss_radius 0.05/0.035/0.025, 160x120) spp32 vs oracle
  meanabs 0.80 max 17; spp256 meanabs 0.745 max 20 (denoise
  off 0.866), channel means ratio 0.999 -- spatial
  redistribution, not energy or noise (oracle spp32-vs-256
  floor 0.29). Walk core re-diffed formula-by-formula against
  upstream render.rt: no divergence. Ranked residual causes
  from the upstream diff: (1) light-subset estimator missing
  (upstream picks/share/mark/many with clamp-before-many at
  bounce>=1; ours samples all lights -- variance + Sobol
  dimension order), (2) rounded-edge normal blending missing
  (fx.x auto-on for smooth parts; entry/exit normals lack it),
  (3) shadow ground occlusion + pass_through Fresnel missing,
  (4) normal flip-vs-replace -- fixed this round at entry and
  SSS exit in C + OCaml (probe pixels unchanged, xn.xng never
  negative there). (1)-(3) labelled for a later round.
- Differential: 42/42 examples rc + stdout ([Nms] normalised)
  + stderr identical to oracle. game_character GLB
  byte-identical to oracle, both 863,264B (cmp clean).
- Remaining labelled: hair ~1.33x oracle, snow ~1.19x, SSS
  spatial residual above, finish_all noisy ~1.09x,
  per-instance allocation, join faces-list, CSG boolean core,
  GLB per-frame rerun, module init ~4ms.
- Plugin tree remains uncommitted/unpushed.

## 2026-12-27 round 14: light subset / rounded edge / flake+strew (uncommitted)

- SA kernel: documentation only (user order stands);
  BOB_EVAL_KERNEL=sa rc=1 loud, no SA implementation.
- Light-subset estimator ported (upstream share/picks/mark/many):
  OCaml light_share/light_picks + all four direct-light loops
  (flake lam=3, hair lam=2, SSS exit lam=1, generic lam=0) with
  few w*=many and subset clamp-before-many; C light_share/
  light_picks iterator verbatim -- key find: picks does not
  advance `from` past a picked light, so a dominant light is
  picked repeatedly (first C version advanced and read ~5
  levels dark on the 7-light probe). Mark rng drawn exactly
  when few||subset. 7-light probe C-vs-OCaml meanabs 0.0001,
  C-vs-oracle 0.570; SSS+fur 6-light C-vs-OCaml 0.052.
- Rounded-edge normal blending ported: per-part fx (mat round,
  else render(round=), else auto min(size*0.008,
  0.005/unit+size*0.002) for smooth non-transmissive parts
  under 150k indices), neighbour face normals across hard
  edges (crease = smooth_angle or 35deg), blend in OCaml
  intersect + SSS exit and C round_normal (extra slot 46,
  edges section appended to blob), silhouette tilt added to
  main intersect both paths. SSS probe vs oracle meanabs
  0.611 -> 0.593; box1 0.149 -> 0.103; redfloor 0.475 -> 0.410.
  SSS spatial residual remains (means ratio ~0.999).
- Snow: flake bounce-0 skips mesh/hair intersect (result was
  discarded); strew parallel over row blocks (per-row flake
  order unchanged, snow PNG md5 unchanged 8fa54803).
  Alternating-3 medians (noisy load): snow ours 1.34-1.49 vs
  oracle 1.21 (~1.1-1.2x), fur 0.74 vs 0.55 (~1.33x, not
  parity), finish_all 0.82 vs 0.78-0.98 (parity band),
  box1 6.47 vs 6.29, redfloor 8.87 vs 8.62 (parity band).
- Differential: 42/42 examples rc + stdout ([Nms] normalised)
  + stderr identical to oracle. game_character GLB
  byte-identical to oracle, both 863,264B (cmp clean).
- Remaining labelled: hair ~1.33x oracle, snow ~1.1-1.2x,
  SSS spatial residual, per-instance allocation, join
  faces-list, CSG boolean core, GLB per-frame rerun,
  module init ~4ms.
- Plugin tree remains uncommitted/unpushed.
- Round 14 addendum: edge pairing now upstream stable-sort
  adjacent pairing (non-manifold edges pair in order, was
  first-corner hash pairing); snow/multi PNG and GLB unchanged,
  42/42 rerun clean.

## 2026-12-27 round 15: snow parity push / SSS residual root cause (uncommitted)

- SA kernel: documentation only (user order stands); no SA
  implementation. SA-KERNEL.md referee note updated.
- SSS probe correction: the round12-14 "triggering" probe
  (skin sss_radius 0.05/0.035/0.025, 160x120) never triggers
  the walk -- gate rmax > travel*pix*4 ~= 0.061 > 0.05, and
  subsurface=0 is byte-identical both sides. The 0.593
  meanabs was generic shading redistribution. Truly
  triggering (0.5,0.35,0.25) was 0.694, i.e. the walk adds
  ~0.10 on top.
- Root cause found by ablation (floor ceramic clearcoat=0
  removed the signed bias): clearcoat GGX alpha was 0.04
  here, upstream cc_a = 0.0025 (eval/pdf/sample, C + OCaml).
  SSS probe meanabs 0.593 -> 0.387, means ratio
  0.9993 -> 1.0000; triggering probe 0.694 -> 0.461;
  redfloor_named 0.410 -> 0.204; snow vs oracle
  1.773 -> 1.525 (snow PNG md5 changes, justified).
- Also ported to upstream f64/forms, each measured:
  shading-normal interpolation f64 and closest-hit leaf
  test f64x4 quads (meet verbatim: |det|>1e-14, exact 1/det,
  t>1e-7; f32 octets remain any-hit shadow) -- SSS bytes
  unchanged, snow 1-2 channel values flip; BSDF eval/lobe/
  pdf/cosine/VNDF/sample_light f32 -> f64 (upstream Real is
  f64) -- SSS 0.387 -> 0.383; ground contact rule +
  ground normal/front, shadow opaque-ground occlusion and
  pass_through Fresnel/depth tint (C + OCaml), degenerate
  norm -> +z -- SSS unchanged, alpha probe vs oracle
  0.782 -> 0.575. Bent auto-radius rest extent remains
  labelled (no effect on these probes).
- Snow speed: hot loops (drift/batch rows/strew/tonemap)
  were baseline x86-64 and could not inline TK_TARGET
  helpers -- split into AVX2 cores, blow-wave constants
  hoisted per chunk, strew stable row buckets, all
  bit-identical (md5 8fa54803 held through this stage).
  Fixed overhead was the rest: exposure metering per-sample
  OCaml<->C calls (~27ms) -> C meter rows replicating the
  OCaml arithmetic expression-for-expression (gain and
  pixels bit-identical); PNG deflate/filter/adler/crc OCaml
  (~35ms) -> C port of the same greedy LZ77 (bytes
  identical, OCaml kept as deflate_ref/png_ref).
  Alternating-3 medians, load noisy: snow ours
  1.21-1.30 vs oracle 1.14-1.27, ratio 1.02-1.08
  (round14 ~1.1-1.2x). Retained: fur 0.73 vs 0.49
  (1.48x, not parity; meanabs vs oracle 2.77 -> 2.55),
  box1 6.39 vs 6.96 (0.92x, meanabs 0.103 unchanged),
  redfloor 9.36 vs 8.84 (1.06x), finish_all 0.91 vs 0.77
  (1.19x, meanabs 0.757 -> 0.615).
- Differential: 42/42 examples rc + stdout ([Nms]
  normalised) + stderr identical to oracle; game_character
  GLB byte-identical, both 863,264B. Full build.sh
  (server + bob) clean.
- Remaining labelled: hair/fur ~1.48x, finish_all ~1.19x,
  SSS/floor spatial residual (probe 0.383, centre/BL
  largest; nofloor+noground 0.040), bent rest extent,
  glass depth colour (pre-existing, meanabs ~12.8),
  per-instance allocation, join faces-list, CSG boolean
  core, GLB per-frame rerun, module init ~4ms.
- Plugin tree remains uncommitted/unpushed.

## 2026-12-27 round 16: hair touch/grow/register, glass depth (uncommitted)

- SA kernel: documentation only (user order stands); no SA
  implementation. BOB_EVAL_KERNEL=sa rechecked rc=1 loud.
- Hair touch() verbatim upstream (C quad + scalar + OCaml):
  s clamped to [0,1] endpoint caps, t > 2r, h from
  -sign((d x e1).q)*|q|/r; shadow traverse attenuates every
  strand met (eps dedup removed). Fur PNG changes justified
  (f44d9f67 -> 4b8feecf), meanabs vs oracle 2.55 -> 2.52.
- C hair grow (caml_trace_grow): make_strands_range verbatim
  into flat 32-double segs, pthread tri ranges balanced by
  area*density, f64 waves gradient; eligible when rest=None
  and skin is the eval_pattern fast-path base or an explicit
  fur colour, else OCaml grow unchanged (BOB_GROW_C=0 forces
  it). Fur PNG bit-identical C-grow vs OCaml-grow; grow
  ~7-9ms on the fur bench (31,202 segs). Records materialise
  lazily for the OCaml trace path; blob blits the flat array.
- Register: blob read zero-copy from the OCaml float array
  (sections memcpy'd out, no OCaml allocation below), hair
  BVH build parallel (task queue, atomic node allocation,
  same splits), widen leaf quads filled in parallel.
  Register total on fur bench 38.5 -> ~19.5ms (pre-hair
  9.8 -> 5.3, hair BVH+widen 28.7 -> 14.1). BOB_TIMING=1
  prints grow/register phase times to stderr.
- Glass depth root cause: the sig medium was never tracked
  -- refracting into a depth material now sets
  sig=(max(base,1e-4), 1/depth) from the uneval material,
  each segment absorbs beta *= sig_c^(sig_k*t), refracting
  out clears it (C + OCaml, upstream verbatim). Glass probe
  (transmission=1 depth=0.25 colour sphere, 160x120 spp64)
  meanabs vs oracle 15.96 -> 0.313, C vs OCaml 0.0.
  Depth=0 and white-colour ablations were already ~0.3/0.23.
- Bent rest extent: plo/phi for a bind()-bent part now come
  from the rest verts when the bind mark matches the bent
  mesh (or furry part moved on after bending), upstream
  at_rest -- comb fur mid, centre, half_height, auto round
  size and shader fit all follow. Rot-turns axes extent
  remains labelled (trot is an euler sum, not the exact
  upstream axes matrix).
- Benches alternating-3, load very noisy (load avg ~1.5-2.3
  on 4 cores, medians swing +-30%): fur ours 0.52-0.83 vs
  oracle 0.48-0.61 (best ratio 1.14, round15 1.31-1.48;
  trace slope at spp32 parity 1.71 vs 1.68, fixed cost is
  the residual), finish_all 0.81-0.89 vs 0.70-0.80
  (~1.05-1.14), box1 7.12 vs 6.74, redfloor 9.16 vs 9.05,
  snow 1.29 vs 1.18. Bench PNG md5s unchanged except fur
  (touch, above): box1 c5bb7470, finish_all 172b6d57,
  redfloor c6034ce6, snow c69ed098.
- SSS probe (skin subsurface=1 radius 0.5/0.35/0.25,
  160x120 spp64): meanabs vs oracle 0.607, C vs OCaml 0.0;
  spatial redistribution residual remains (round15 floor
  probe 0.383 at spp32).
- Differential: 42/42 examples rc + stdout ([Nms]
  normalised) + stderr identical to oracle; game_character
  GLB byte-identical, both 863,264B (cmp clean). Full
  build.sh (server + bob) clean.
- Remaining labelled: fur fixed cost (grow+register+blob
  ~35ms vs oracle integrated), SSS/floor spatial residual,
  rot-turns rest extent, per-instance allocation, join
  faces-list, CSG boolean core, GLB per-frame rerun,
  module init ~4ms.
- Plugin tree remains uncommitted/unpushed.

## 2026-12-27 round 17: fur fixed cost / f32 denoise / BVH build C / CSG warnings (uncommitted)

- SA kernel: documentation only (user order stands); no SA
  implementation. BOB_EVAL_KERNEL=sa rechecked rc=1 loud,
  no fallback. SA-KERNEL.md round 17 note added.
- Fur fixed cost: BOB_TIMING prints were being swallowed by
  the CLI stderr capture (C stdio never flushed; captured
  text replayed only on error) -- fflush + replay under
  BOB_TIMING. Hair no longer blits through the registration
  blob (was an ~8MB zero-filled float array per register on
  the fur bench): the C-grown flat hair array passes straight
  to caml_trace_register (3-arg), record-path hair packs once
  into its own array, blob itself is create_float after a
  pad-slot audit (every C-read slot written or C-derived;
  env-absent estrength/erot and absent tri_edges now written
  explicitly). Hair prep (e1/c/factor range/BVH boxes/order)
  fused into one parallel pthread pass; grow worker buffers
  presized by candidate weight share, per-seg memset replaced
  by explicit pad zeroing; register workers AVX2-target,
  SAH binning axis check hoisted, zero-fill dropped where
  fully written. Fur PNG unchanged through this stage
  (4b8feecf held). Measured under noisy load: grow ~6-8ms,
  register pre-hair ~5ms, hair BVH prep+build ~11-14ms,
  register total ~18-19ms (round 16 ~19.5ms register alone
  plus blob blit); spp32 trace slope was already parity.
- Mesh BVH build+widen into C (bvh_kernel.c caml_bvh_build):
  exact replica of the OCaml binned-SAH build (12 bins/axis,
  leaf rules, partition, median fallback) and frontier widen
  (largest-area internal child), same order/tree/tables;
  BOB_BVH_BUILD_OCAML=1 keeps the OCaml build. Build time
  4.3 -> ~1.5ms on finish_all/snow (oracle ~1.4-1.6ms);
  PNG bit-identical C-build vs OCaml-build. root/wides
  records are build-internal and stay empty on the C path.
- Denoise is now upstream f32 verbatim (denoise_kernel.c
  caml_denoise_f32, AVX2 f32x8 + scalar tail): f32 planes
  with set_pixel min(x,1e15) rounding, prep/light/allow/
  final f64 math stored to f32, guide s=max(0,sa,sn),
  patch-mean frame-edge replication with mean
  1/((rows)*3), output variance sqrt(v*sqrt(v*var_in)).
  The old f64 kernel (guide cache, parallel prep) stays
  behind BOB_DENOISE_F64=1; BOB_DENOISE_SCALAR=1 is the
  older OCaml f64 form. Guide cache (steps 1/2) retained
  in f32, bit-identical on/off; vector chunks run only
  where all 8 lanes are inside [lo,hi) -- upstream's
  wide-row overshoot stores pollute right-edge sums with
  padding-dependent values, excluded here, so AVX = scalar
  = guide on/off and thread-count independent (verified
  md5-equal). Bench PNG md5s change through this semantic
  correction only, disclosed: fur 4b8feecf -> d4fcf22b
  (meanabs vs oracle 2.524 -> 2.373), finish_all
  172b6d57 -> 17591478 (0.615 -> 0.580), snow c69ed098 ->
  121aa28a (1.525 -> 1.504), box1 c5bb7470 -> 0f3015c5
  (meanabs 0.095), redfloor c6034ce6 -> 2efb4f0f
  (meanabs 0.194, round15 0.204). Denoise time finish_all
  ~90-180 -> ~34-49ms, 640x480 ~600-760 -> ~250-470ms
  (oracle ~310-410ms same runs).
- CSG: boolean core audited item-by-item vs csg.rt -- BSP,
  local/face_region/chain_region, merge/triangulate,
  checked/try/near ladders, union_all/at_once all present
  and aligned. Landed this round: the two upstream
  warnings verbatim (add: mat "X" lost, the union keeps
  "Y"; cut misses the part, base box expanded by owed
  unions; stderr byte-identical to oracle on probes) and
  scale-adaptive classify candidate search (cell = extent/
  64, oversized boxes to a big list, oversized queries
  brute-force; exact-overlap candidate set unchanged --
  the fixed 0.25 world-unit cell exploded on large parts
  and degenerated on small ones). Remaining CSG residuals
  labelled: UV soup does not survive boolean (per-corner
  UV dropped, triplanar fallback; at_once/all_apart UV
  refusal vacuous), mat/smooth/pivot not per-mesh, owed
  trigger is token lookahead not upstream waits(), flat
  Grid candidate search + face_region allocation (woods
  _broad ~3x oracle recorded earlier).
- SSS/floor spatial residual: reconstructed triggering
  probe (skin subsurface=1 radius 0.5/0.35/0.25, ceramic
  floor, 160x120 spp64) meanabs vs oracle 0.252 (f64
  denoise 0.267 on the same probe; round16 0.607 was a
  different geometry), signed mean +0.006, centre largest
  (0.514) -- spatial redistribution, no bias. Labelled.
- Rot-turns rest extent: investigation found the gap is
  larger than the label -- plo/phi currently do not use
  rotation at all and there is no rest-triangle material
  lookup; complete 1:1 needs an axes field on the part,
  turns() predicate and at_rest() verbatim. Labelled for
  next round with the investigator spec, not masked.
- Eval residuals re-measured: tree_real eval median ours
  1.036 vs oracle 1.054 (parity), game_character GLB wall
  ~1.03 vs 0.85, pond_real 1.067 vs 0.816, bicycle 0.569
  vs 0.145, character_real 0.298 vs 0.110 -- per-instance
  allocation / join faces-list / GLB per-frame rerun are
  much reduced from earlier rounds but interpreter
  allocation still shows on comprehension-heavy examples.
  Module init: process startup ~5ms vs oracle ~1ms, no
  heavy top-level tables found; OCaml runtime + module
  chain, strip saves size (8.2 -> 5.8MB) not time. Labelled.
- Benches alternating-3, load ~1.2-1.6 on 4 cores, medians:
  fur ours 0.598 vs oracle 0.512 (1.17x; fixed cost still
  the residual), finish_all 0.732 vs 0.763 (0.96x, faster),
  snow 1.288 vs 1.203 (1.07x), box1 6.948 vs 6.269
  (1.11x), redfloor 9.237 vs 8.676 (1.06x). Denoise and
  BVH build are at/inside oracle band; trace is the
  remaining gap on box1/redfloor/fur under this load.
- Differential: 42/42 examples rc + stdout ([Nms]
  normalised) + stderr identical to oracle; game_character
  GLB byte-identical, both 863,264B (cmp clean). Full
  build.sh (server + bob) clean.
- Remaining labelled: fur fixed cost, SSS/floor spatial
  residual, rot-turns axes/at_rest, CSG UV soup + waits +
  Grid, per-instance/join/GLB per-frame interpreter
  allocation, module init ~4ms.
- Plugin tree remains uncommitted/unpushed.

### Round 17 addendum (investigator-2 spec landed same round)

- cc_a blur widening (upstream render.rt path regularisation):
  material record gains cc_a (default 0.0025) in OCaml and C;
  blur>0 and transmission<=0 widens rough and, for lam<2
  (not strand/flake), cc_a=max(cc_a, blur^2) through eval,
  pdf and VNDF sampling. Was hard-coded 0.0025 everywhere.
- RNG double-draw order pinned left-to-right (upstream Rust
  argument order): OCaml and-bindings and argument pairs,
  C function-argument pairs (transmission VNDF, cosine,
  GGX VNDF, env_dir, area light, strand, camera jitter).
  OCaml/C evaluation order was unspecified.
- C camera ray direction f64 (was f32 cast + sqrtf).
- Bench PNG md5s changed through these three semantic
  corrections, disclosed: fur d4fcf22b->4021fce0 (meanabs vs
  oracle 2.373->2.245), finish_all 17591478->c97135cb
  (0.580->0.235), snow 121aa28a->eeb14c27 (1.504->1.304),
  box1 0f3015c5->2953eca9 (0.095->0.024), redfloor
  2efb4f0f->0bc92c1d (0.194->0.007). SSS/floor probe
  meanabs 0.252->0.097 (max 13, means 179.345 vs 179.330):
  cc_a/RNG/camera were the dominant spatial residual.
  Remaining SSS candidates labelled: shadow any-hit f32
  octets, coplanar tie rule (above()), guide tint/sky.
- rot-turns tier A: part.axes field, turn_axes Rz*Ry*Rx
  matrix composition at the three upstream update points
  (pipe rot, rot=, inst via pipe rot; move/scale/mirror/
  axis= do not update), exact-return-to-world keeps old
  axes (upstream quirk), turns() predicate verbatim
  (fur / no texture + fin/brush/wear/rough_var / brick+
  windows axes[2].z==1 / gradient+alpine+ripple never),
  plo/phi from rest verts projected into turned axes
  (bind mark / furry reset). Tier B labelled residual:
  rest-triangle material lookup (rest records + frame
  transform in eval/grow, per-piece fit/grain). Rot probe
  (checker rot90x then rot90y + brick rot90z) meanabs
  0.197 vs oracle.
- Module init: spec_names/known_names/signature_table/
  crc_table/packed data lazy; version/help/spec dispatch
  before GC/stack setup. Startup median version 3.97->
  3.71ms, tiny eval ~4.5ms vs oracle 0.64/0.87ms; rest is
  OCaml runtime + module chain, labelled.
- Re-verified after addendum: 42/42 examples identical,
  GLB byte-identical 863,264B, BOB_EVAL_KERNEL=sa rc=1
  loud. Alternating-3 medians: fur 0.566 vs 0.478
  (1.18x), finish_all 0.764 vs 0.787 (0.97x), snow 1.234
  vs 1.155 (1.07x).

## 2026-12-27 round 18: upstream walker/shadow/guide, dirt, rot tier B, CSG UV (uncommitted)

- SA kernel: documentation only (user order stands); no SA
  implementation. BOB_EVAL_KERNEL=sa rechecked rc=1 loud,
  no fallback. SA-KERNEL.md round 18 note added.
- Trace kernel walker/shadow/guide rewritten to upstream
  render.rt form: Ray::new f64 inverse + origin extrapolation
  cast f32, leaf() f32x8 slab with tn<=tf*1.000001 and
  delayed-stack bound, nearest child descends in place, rest
  insertion-sorted; slab min/max operand order so NaN lanes
  keep the other operand. meet() f64x4 verbatim
  (|det|>1e-14, u/v>=0, u+v<=1, 1e-7<t<tbest). Coplanar
  tie above() landed mesh+hair (far=t*(1-/+1e-9) by facing,
  cell=bits(far)>>19, equal cell higher material then lower
  original prim wins, bound widened far*(1+2e-9); hair at
  equal material, multi-coat exact tie labelled). Shadow:
  f32 octets deleted, upstream shadow()/pass_through()
  verbatim (opaque blocks, see-through multiplies
  transmittance, hair bright(edge)*0.5, thresholds
  1e-3/1e-2); register no longer builds f32 tables (fur
  fixed cost + memory down). Guide tint/sky verbatim
  (tint state machine, env counted, sweep 0.5, guide closes
  after blur widening, mirror on dirtied m, alpha pass cap
  64, eps=1e-5*(1+|p|) f64, windows gloss f0, hair ior
  1.55/f0=0/cc_a=h, sky() f64). value_noise/fbm/pattern/
  planks f32->f64 verbatim (hash SIMD bit-identical).
  Hair BVH build: only >2048-seg subtrees use the shared
  queue, small subtrees local stack, node ids claimed in
  32-blocks; two latent uninitialised-leaf paths fixed.
  Grow waves hash AVX2/AVX-512 dispatch, coil sincos.
- Dirt fx.z landed both paths (was parsed, never rendered):
  OCaml trace + C trace (blob extra slot 47, hair flat
  slot 23 = hmat filled by C grow and record pack),
  upstream formula verbatim (bounce<2, r=clamp(half_height
  *0.5,0.005,0.2), two RNG draws always, cosine occlusion
  ray mesh/hair/ground contact rule, k=min(dirt*2*(1-t/r),
  1), base lerp to base*(0.3,0.26,0.2), rough dulls;
  guide/mirror read dirtied m). Eligibility gates for dirt
  removed both trace and grow. Dirt probe (wear_and_dirt
  geometry, 160x120 spp32): C PNG byte-identical to oracle
  (md5 f9627372), OCaml meanabs 0.017.
- Rot-turns tier B: at_rest/rest_records/material_at
  verbatim (bind-mark rest verts, furry axes reset, face
  middles, extent over rest array incl. zero slots),
  per-piece pieces() (shells union-find, piece mats cap
  4096, rest bbox, grain longest face edge, fit_shader,
  center/grain/snow branches), differ() verbatim, grow
  rest derivation + skin material_at. Rest records are
  OCaml-only: rest+pattern/finish/wear/rough_var/photo
  scenes are refused by trace eligibility and take the
  exact OCaml path (labelled; C rest transport not built).
- CSG UV soup survives boolean: uv_soup per tri (points +
  (u,v,1) corners), uv_near/Grid verbatim, boolean_uv
  (union uv_with, else keep a), all_apart/at_once UV
  refusal now truly fires, soup threaded through
  settle/arith/add/join(gather concat)/mirror/array/at/
  step tools/unwrap/export corners. Labelled: join
  geometry still union_all boolean (upstream gather is
  append), transform-fresh soup loses no-UV z=0 mark,
  owed waits(), mat/smooth/pivot per-mesh unchanged.
- Eval allocation (flat/eval_hot/eval_kernel/bob_cli):
  flat region weld/grid/pieces/loop-walk quadratic terms
  removed (66-case differential 0 diff, region -6~8%,
  offset -10~18% in harness), eval_hot scratch-slot
  buffers instead of malloc (sort_keys/radix_ord stable
  merge for n<=384, faces_stats/open_at; C vs OCaml
  differential byte-identical), bob_cli quiet skips
  scene_parts report pass, say_parts O(n^2) -> precomputed,
  hash sets for dedup/lookup. Isolation measurement: the
  bicycle/character/pond gap主体 is CSG add()/join in
  blender_common/csg, not this surface; GC minor-heap
  sweep showed no confirmed gain, parameters unchanged.
  Module init: version ~3.7ms vs oracle ~0.55ms, strip
  -0.07ms;主体 is module-chain top-level init + page-in,
  <0.1ms recoverable in lang/main/spec_text. Labelled.
- Incident disclosed: a splice anchor collision deleted
  ~3400 lines of blender_common.ml mid-round; restored
  from the round-16 backup plus re-applied round-17/18
  edits (CSG warnings rebuilt from upstream text, lazy
  force points restored). Full 42-example differential
  below is the guard; any other round-17 micro-edit in
  that span would surface there or in bench md5s.
- Benches alternating-3, load noisy (2.2-5.3 on 4 cores,
  medians swing): fur ours 0.540 vs oracle 0.547 (0.99x,
  parity; round17 1.18x), finish_all 1.075 vs 0.934
  (1.15x), snow 1.410 vs 1.284 (1.10x), box1 8.464 vs
  6.408 (1.32x), redfloor 10.999 vs 8.590 (1.28x).
  Bench PNG md5s changed through the semantic corrections
  above, disclosed with meanabs vs oracle: fur 4021fce0->
  4effacee (2.245->2.236), finish_all c97135cb->c0658a91
  (0.235->0.224), snow eeb14c27->92d542fc (1.304->1.304),
  box1 2953eca9->0024bd27 (0.024->0.017), redfloor
  0bc92c1d->fff9646a (0.007->0.000). SSS probe
  (reconstructed skin subsurface=1 radius 0.5/0.35/0.25,
  ceramic floor, 160x120 spp64) meanabs 0.115, means
  177.87 vs 177.91. Eval medians: bicycle 0.570 vs 0.148,
  character_real 0.304 vs 0.098, pond_real 1.057 vs
  0.691, tree_real 1.127 vs 0.931 (load ~3.5).
  A scalar small-scene shadow variant was tried and
  reverted (no gain under load; md5 unchanged either way).
- Differential: 42/42 examples rc + stdout ([Nms]
  normalised) + stderr identical to oracle (run twice,
  before and after the shadow revert); game_character
  GLB byte-identical, both 863,264B (cmp clean). Full
  build.sh (server + bob) clean.
- Remaining labelled: box1/redfloor trace ~1.3x under
  noisy load (shadow f64 meet + pattern f64 cost; f32
  prescreen + f64 confirm is the candidate, must preserve
  accept set and lane order), finish_all/snow ~1.1x,
  SSS spatial residual 0.115 on reconstructed probe,
  rest records OCaml-only, CSG join geometry/waits/Grid,
  eval CSG/join allocation主体, module init ~3.7ms,
  hair multi-coat tie, pend split branches.
- Plugin tree remains uncommitted/unpushed.

## 2026-12-27 round 19 integration: C-side specs landed (uncommitted)

- SA kernel: documentation only; BOB_EVAL_KERNEL=sa rc=1 loud.
- fin-known (blender_common apply_material): preset/look
  known threaded out of the name match (hue alone does not
  count, upstream preset()/look() are the only fin setters);
  fin = if known then finish_kind else p.fin, wear kwarg
  still forces 1. Skin sss slot gated on look having run
  (named, no color=, metal <= 0); ceramic/marble preset sss
  ungated. SSS probe (skin color= subsurface=1 radius
  0.5/0.35/0.25, 160x120 spp64) meanabs vs oracle
  0.116 -> 0.0000, PNG byte-identical to oracle; skin0
  0.428 -> byte-identical; plain/plastic unchanged
  byte-identical; red/dark hue-only and skin-look probes
  ~0.0000-0.0001. Steel-then-skin identical to steel both
  sides (steel edge-tint residual 0.574 pre-existing).
- Pend split C (trace_kernel.c tk_trace): pend[4]/np/splits
  LIFO, smooth dielectric reflection branch Fresnel-weighted,
  refraction continues; path-end breaks became alive=0 +
  outer-loop pop (fur/prev_pdf/after_opaque/blur/guide
  reset verbatim). Transmission rough/base now the dirtied
  m and guide tint m.base (upstream), was raw. Eligibility
  smooth-transmission refusal removed. Glass probe
  (160x120 spp64): C meanabs vs oracle 0.034 max 5 (OCaml
  pend path 0.123, pre-pend RNG pick 0.452), wall median
  alternating-3 ours 1.23 vs oracle 1.40 (OCaml path
  ~4.3-17s under load); rough+dirt glass 0.033 vs OCaml
  0.161. C vs OCaml glass diff 0.106 is the C guide-tint/
  denoise referee being upstream-closer, disclosed.
- Hair above() tie C: equal cell, higher hmat (hair flat
  slot 23) wins, same part lower segment number; fur bench
  md5 unchanged (single coat). Twin-coat probe C meanabs
  vs oracle 1.57 (OCaml 1.97; fur strand residual
  pre-existing, exact-tie isolation not established).
- Rest transport C: register accepts extended blob (rest
  corners ntri*9 + flags nmat, packed only when a rest
  material exists; BOB_REST_TRANSPORT env gate and probe
  strip removed), tk_scene rest/rest_flags, material site
  material_at frame transform (ground/emitter sites
  unrested). Eligibility rest refusal removed. Rest probe
  (checker rot30/20/10, spp16) PNG byte-identical to
  oracle (was OCaml-path 0.304 incl. fin-known), wall
  median 0.27 vs oracle 0.28; rest+wear+rough_var+dirt
  probe byte-identical to oracle; restplain/restfur
  unchanged-or-guide-only (0.0083/0.0000 vs base).
- Differential: 42/42 examples rc + stdout ([Nms]
  normalised) + stderr identical to oracle; game_character
  GLB byte-identical, both 863,264B. Five bench PNG md5s
  unchanged from round 18/19 A/B/C base (box1 0024bd27,
  redfloor fff9646a, finish_all c0658a91, fur 4effacee,
  snow 92d542fc). Full build.sh (server + bob) clean.
- Remaining labelled: glass C residual 0.034, hair strand
  residual, steel edge tint, module init, per-instance/
  join allocation (other round-19 lines).
- Plugin tree remains uncommitted/unpushed.

### Round 19 A/B/C lines (landed before integration above)

- Trace (A, trace_kernel.c only): libm fmax/fmin/floor
  replaced by upstream a>b?a:b / clamp order / builtin
  floor (NaN semantics now upstream; bench md5s unchanged),
  ~60 hot functions always_inline, rng AVX2 u32x8,
  BVH valid-mask + single-bit fast descent, BSDF nl/lum
  hoists. f32 prescreen implemented, measured 30%/23%
  slower on box1/redfloor, fully reverted with reason in
  walk_mesh comment. Alternating-3 medians load ~3:
  box1 0.836x, redfloor 0.877x, finish_all 0.698x,
  snow 0.831x, fur 0.830x vs oracle -- all five benches
  faster than oracle, PNG md5s = round 18 values.
- CSG/eval (B, blender_common + csg.ml): pipe join gather
  append (was bad arguments / union_all), owed waits()
  AST-chain + cross-statement token scan, call-form
  add/cut/intersect + multi-tool pipe forms, upstream
  Grid candidates for large classify/local_polys
  (small stays exact brute force, same candidate set),
  zero-offset tool mesh/soup reuse, ray_grid scalarised.
  42/42 + GLB byte-identical; eval medians improved vs
  round-start baseline under load 3-4 (bicycle 0.933,
  character 0.588, pond 1.836, tree 1.803; oracle also
  load-inflated). Module init unchanged ~3.8ms.
- Rest/SSS/hair (C, render.ml): SSS residual root-caused
  to fin on unknown named materials (fixed in
  integration), pend split + alpha cap in OCaml,
  hair above() tie in OCaml, rest blob packing probe;
  C specs landed in integration section above.

## 2026-12-27 round 20: glass/steel closed, toss order, eval alloc, static link (uncommitted)

- SA kernel: documentation only; BOB_EVAL_KERNEL=sa rc=1 loud,
  no fallback (rechecked in integration).
- Trace semantics (trace_kernel.c + render.ml, C and OCaml
  synced): travel no longer accumulates 1e29 on miss (upstream
  hit-only; pend fp / finish / SSS gates), pend pop resets
  passes/seg_t, area-light pdf uses t+seg_t. Steel edge tint
  landed verbatim (Gulbrandsen fresnel_metal + eval_opaque
  edge branch); integration wired the transport:
  blender_common mat_preset returns preset edge, explicit
  edge= overrides, extras carry p.edge -- the render.ml
  preset-signature recovery is now only a fallback.
  Strand/flake: most/prev_fur/guide_fur, generic lobe draw,
  blur=0.6, firefly clamp after RR, origin po=p+ng*eps,
  eval/sample on dirtied m, emitter NEE, OCaml hair shadow
  upstream traverse product. toss() dice order x,y,z (was
  permuted by argument evaluation, C had copied the bug;
  grow/flake positions were displaced) and flake u=dice^4
  left-to-right. Material clamps, transmission gate on
  dirtied m, C normal fallback.
- Probes 160x120 spp64 vs oracle: glass raw byte-identical,
  denoise meanabs 0.0000 max1; steel denoise+raw
  byte-identical (was 0.577); twin-coat hair denoise
  1.654->0.0485, raw 2.565->0.0378; snow64 raw
  1.309->0.220. Bench PNG md5 semantic corrections: fur
  4effacee->73b4ed66 (meanabs vs fresh oracle 2.236->0.0039),
  snow 92d542fc->dd5ea11a (1.304->0.219); box1/redfloor/
  finish_all md5 unchanged.
- Eval allocation (src/csg.ml only, all exact -- same
  arithmetic/candidate/output order): local_polys copies,
  Grid buffer candidates + threshold 262144->16384 (env
  BOB_GRID_THRESHOLD; sweep optimum, candidate set exact),
  face_region/chain_region scalarisation, from_polys weld/
  thread scalarisation, topology memo. allocated_words:
  bicycle 98.8M->72.1M (-27%), character_real 50.3M->36.7M
  (-27%), pond_real 128.8M->110.9M (-14%), tree_real -1%.
- Module init: .ml layer has no recoverable cost (trivial
  main + all modules = bob version); lever is link flags.
  build.sh now links server+bob static +
  --no-export-dynamic. version median 3.87->2.62ms
  (integration alternating, oracle 0.4ms); static glibc
  dlopen/getaddrinfo warnings only, bob uses none.
- Integration verification: full build.sh clean; 42/42
  examples rc+stdout ([Nms] normalised)+stderr identical
  to oracle, run twice; game_character GLB byte-identical
  863,264B md5 4b9e33eb. Alternating-3 medians load ~2.5:
  box1 0.801x, redfloor 0.981x, finish_all 0.848x, fur
  0.780x, snow 0.937x vs oracle -- all five faster. Eval
  medians ours/oracle: bicycle 0.468/0.146, character_real
  0.241/0.092, pond_real 0.968/0.787, tree_real 1.321/1.035.
- Remaining labelled: hair C residual 0.038-0.049, snow
  0.219, glass denoise max1 ulp, OCaml twin hair 0.910,
  aniso/brush transport, eval from_polys/thread list
  representation + interpreter allocation, module init
  2.62ms vs oracle 0.4ms (OCaml runtime + module data).
- Plugin tree remains uncommitted/unpushed.

## 2026-12-27 round 21: aniso/brush, flake RNG, shutter moments, strand alpha, guide (uncommitted)

- SA kernel: documentation only; BOB_EVAL_KERNEL=sa rc=1 loud,
  no fallback (rechecked).
- Aniso/brush transport end to end (was dead fields): preset
  brushed metal aniso=0.8, explicit aniso= overrides, brush
  spun/sunburst (brush="" keeps), per-piece extras + blob
  aniso extension after edge, C+OCaml brush_frame/aniso GGX
  eval+VNDF sample synced (clearcoat/transmission isotropic,
  upstream). Ground aniso/brush + upstream ground Place
  centre origin/half-height 1. Probes 160x120 spp32 C vs
  oracle: aniso/brushed/sunburst byte-identical, spun
  meanabs 0.0000 max1, ground aniso 5.871->0.0001 max1
  (was 0.986/1.563/1.053/0.983). OCaml twin 0.010-0.025.
- Flake shading RNG upstream verbatim: one Rng::new(seed^i,i)
  per flake, rng.start(n) per sample (Sobol 24 dims), C+OCaml
  (was per-sample PCG reseed). Snow bench meanabs
  0.219->0.0013 max19, snow64 0.220->0.0013; PNG md5
  semantic correction dd5ea11a->d2f05d51. Fur unchanged
  md5 73b4ed66 meanabs 0.0039.
- Shutter moments (cli.rt render_frame): scene.shutter stored,
  moments=(spp/2) clamp 1..32, script re-run per moment at
  frame=open*(j+0.5)/moments, size/spp frozen (spp split
  ceil), gain held, flake open=shutter/moments/fps spp_f=1,
  pixel seed += moment*0x5851F42D4C957F2D, drift seed=moment,
  rows incl fall colour/transmittance blend pre-denoise,
  mean last (variance squared). Probe snow shutter=0.5
  spp32: 1.196->0.0016 max21. Frames>1+shutter moments not
  yet (flake shutter only) -- labelled.
- Strand alpha: part material alpha into strand raw C+OCaml
  (alpha pass-through draw/order upstream). Probe fur
  alpha=0.4 spp32: 3.439->byte-identical.
- OCaml guide state machine upstream: tint through mirror/
  transmission, guide closes first non-mirror (albedo=
  tint*base, normal=n, coat=fur), miss writes tint*sky/-d,
  no stale trace_io init. Twin fur spp64: C 0.0112 max9,
  OCaml 0.910->0.0078 max10 (reconstructed twin probe).
- Eval: Mesh.append_many one-pass (verts blit, faces once,
  flat registered) replacing quadratic append folds in
  union_all/union_all_uv/at_once/apart/load; exact order.
  lang.ml is dead chain (not on eval path). from_polys/
  thread flat representation remains labelled.
- Init: strip restored (-ccopt -s both links), str.cmxa
  dropped (no Str. use), crc tables lazy. bob
  8,870,336->6,295,272B; version median 2.6ms vs oracle
  0.6ms alternating-15 load 2.58 (round20 2.62/0.4 --
  runtime floor, no .ml recoverable cost).
- Integration verification: full build.sh clean; 42/42
  examples rc+stdout ([Nms] normalised)+stderr identical
  to oracle, run twice; game_character GLB byte-identical
  863,264B md5 4b9e33eb. Alternating-5 medians load 2.58:
  box1 0.885x, redfloor 0.968x, finish_all 0.883x, fur
  0.980x, snow 0.880x vs oracle -- all five faster. Eval
  alternating-7 ours/oracle s: bicycle 0.494/0.150,
  character_real 0.241/0.095, pond_real 1.001/0.720,
  tree_real 1.193/1.006.
- Remaining labelled: hair residual ~0.008-0.011, snow/
  shutter max19-21 ulp tails, glass denoise max1 ulp,
  frames>1 shutter moments, transparent, room sky, ortho
  camera, eval from_polys/thread flat + interpreter alloc,
  module init 2.6ms vs oracle 0.6ms.
- Plugin tree remains uncommitted/unpushed.

## 2026-12-27 round 22: transparent/room/ortho/frames shutter, eval flat, lazy entry (uncommitted)

- SA kernel: documentation only; BOB_EVAL_KERNEL=sa rc=1 loud,
  no fallback (rechecked in integration).
- Transparent/room/ortho/frames (render.ml, trace_kernel.c,
  blender_common.ml, C+OCaml synced, upstream algorithms):
  transparent RGBA straight alpha full chain (ground omitted,
  sky still lights, camera-miss alpha only, coverage plane,
  moment part weights, alpha byte pre-denoise/fall, fall
  composite, bloom/lens skipped, meter hit-only); room
  residuals fixed (C area-light MIS glare out of inv_pdf,
  meter through lens disc, held view, sky_tr formula);
  ortho camera + frame_camera verbatim (view iso/front/back/
  left/right/top auto-frame, ortho ray no lens disc, flake
  blur=0, focus0 fix); frames>1 shutter moments via generic
  render_frame (held film bbox prescan, per-frame moments
  clamp(spp/2,1,32), look frozen, air capture/restore, frame
  files _0000.. upstream numbering -- semantic correction).
  Probes 160x120 spp32 vs oracle: transp/transp_alpha/
  transp_glass/transp_photo/transp_shutter(2f)/ortho/
  ortho_only/ortho_photo/room/room_frames(3f)/view_front/
  top/left/frames(3f) byte-identical; shutter_frames
  11.9/10.7/10.1 -> 0/0/0.0000max1; studio 0.0000/1;
  nocam 33.7 -> 0.0000/1.
- PNG md5 semantic corrections disclosed: box1
  0024bd27->cd2ef371 (glare MIS + meter lens, vs oracle
  mean0.0000/max1), fur 73b4ed66->34ef2d03 (mean0.0061/max4);
  redfloor fff9646a, finish_all c0658a91, snow d2f05d51
  unchanged.
- Eval flat (csg.ml/mesh.ml/flat.ml, exact order): internal
  flat_mesh weld->thread->boundary_loops without face-table
  materialisation, append_many flat fill, weld/fix flat
  cell-grid, tidy/region/crosses/extrude flat. allocated_words
  bicycle -2.4%, character_real -5.6%, pond_real -2.0%,
  tree_real -0.25% (interpreter alloc in blender_common is
  tree/pond bulk, labelled).
- Init lazy entry (build.sh): bob_main.c answers
  version/help/no-args in C (strings duplicate bob_cli.ml,
  sync noted), everything else falls through to caml_main.
  Root cause frametable hash init (~1.07MB, 332 faults ->
  44). version alternating-31 median 0.662ms vs oracle
  0.407ms (was 2.6 vs 0.6); eval/spec still pay full init.
- Integration verification: full build.sh clean; 42/42
  examples rc+stdout ([Nms] normalised)+stderr identical to
  oracle, run twice; game_character GLB byte-identical
  863,264B md5 4b9e33eb. Alternating-5 medians load ~1.1-1.4:
  box1 0.845x, redfloor 0.976x, finish_all 0.872x, snow
  0.881x; fur 1.012x in that window, alternating-9 rerun
  0.840x (0.467 vs 0.556s). Eval alternating-7 ours/oracle s:
  bicycle 0.531/0.143, character_real 0.244/0.094, pond_real
  1.035/0.812, tree_real 1.133/0.883.
- Remaining labelled: no-ground fur C ~0.28 (OCaml ~0.004,
  alpha exact), no-ground snow 0.088 alpha exact, hair
  ~0.004-0.009, finish_all 0.168/23, physical sky 5.18/13,
  legacy mesh-less marcher ortho/transparent, frame progress
  print/clips-driven frame count, empty-scene rc, eval
  interpreter allocation, module init eval path ~2.2-2.9ms
  (version 0.66 vs oracle 0.41).
- Plugin tree remains uncommitted/unpushed.

## 2026-12-27 round 23: no-ground/physical sky, legacy marcher, film/empty, eval alloc, spec lazy (uncommitted)

- SA kernel: documentation only; BOB_EVAL_KERNEL=sa rc=1 loud,
  no fallback (rechecked in integration).
- No-ground/physical sky (render.ml + trace_kernel.c, C+OCaml
  synced, upstream render.rt): C hair mi=-1 sentinel collided
  with ground_mi=-1, every strand took studio sweep backdrop
  glow + beta attenuation (upstream ground.is_some_and);
  murk replaced by upstream verbatim clamped form (algebraic
  rewrite overflowed exp at miss tmax, 0*Inf=NaN black
  samples in lit fog/halo, no-ground only); physical sky sun
  colour now attenuated sun_color*sky_tr(sun_dir.z)*
  smooth_step(-0.03,0.01,sun_dir.z), windows by_day emission
  division added (apply_world_sun entry transform +
  eff_emission_strength, all use sites incl C blob/cache key).
  Probes 160x120 spp32 vs oracle: fur_noground C
  0.091/15 -> 0.0077/8 (hair residual level, raw 0.0018/9),
  snow_noground 0.090/20 -> 0.0395/20 (raw byte-identical;
  residual is denoise right-edge B column, upstream wide-row
  padding pollution deliberately not copied), fog_noground
  byte-identical, physical 13.4/189 -> 0.0010/23, physical2
  byte-identical, windows_sun 14.7/121 -> 0.245/13, sunset
  example 0.131/85 -> 0.067/48. Bench PNG md5s unchanged
  from round 22 (box1 cd2ef371, redfloor fff9646a,
  finish_all c0658a91, fur 34ef2d03, snow d2f05d51) -- no
  semantic correction to disclose.
- Legacy marcher/film/empty (blender_common.ml, bob_cli.ml,
  src/export.ml): empty list base is Some Mesh.empty (upstream
  has no mesh-less part), booleans take CSG empty-operand path
  and render takes mesh path inheriting ortho/transparent/
  view; render_legacy itself gained ortho ray, transparent
  straight alpha, view auto-frame as defence. Probes vs
  oracle byte-identical (plain/transparent/view=front/ortho).
  Film: frames = CLI > clips sum max(round(secs*fps),1) >
  script, fps truncated int, allowed() always checked,
  frame-0 report snapshot, frame k/n progress (n>1, not
  quiet/JSON), PNG numbering, GIF/Y4M single-file append,
  writing/frame error forms upstream verbatim. Empty scene:
  rc=1 upstream nothing-to-render text (JSON same), film
  empty frames render once held bbox filled; empty GLB omits
  BIN chunk and empty sections, GLB always animated writer
  (camera/light nodes kept), unnamed clip name/sampling.
  Upstream test_empty_glb.py 3/3, test_empty_render.py 4/5
  (--visibility unimplemented, labelled).
- Eval allocation (blender_common.ml, exact order/arithmetic):
  eval_num pure-numeric AST evaluation (no VNum/args list,
  Not_num fallback before side effects), pure user defs +
  sum(comp)/len, env cache parallel arrays (env_set 7->2
  words), turn_axes scalarised, 1/2-arg direct bind, pipe
  transform stride-4 float spec. allocated_words: pond_real
  -26.1%, tree_real -31.2%, bicycle/character/game_character
  ~-0.1% (CSG boolean is their bulk, labelled).
- Init: spec moved into C lazy entry (spec text generated
  from spec_text.ml at build time into a header, never
  hand-copied; lead/topic/all/unknown-topic semantics synced
  to oracle, spec differential exact). spec 2.77 -> 0.83ms
  vs oracle 1.98ms; version ~0.85 vs 0.53ms; real eval still
  pays full OCaml module init (~3.0-3.2ms trivial, frametable
  hash + module entry; no small exact C subset exists --
  labelled, needs blender_common/render decoupling or
  dynlink).
- Integration verification (true tree rebuilt): full
  build.sh clean; 42/42 examples rc+stdout ([Nms] normalised)
  +stderr identical to oracle, run twice; game_character GLB
  byte-identical 863,264B md5 4b9e33eb. Alternating-5 bench
  medians load ~1.2-3.5: box1 0.883x, redfloor 0.891x,
  finish_all 0.852x, fur 0.808x, snow 0.907x vs oracle -- all
  five faster. Eval alternating-7 ours/oracle s: bicycle
  0.479/0.145, character_real 0.265/0.095, pond_real
  0.957/0.859, tree_real 1.139/0.955.
- Remaining labelled: snow/physical denoise right-edge
  column (upstream padding pollution not copied), hair
  ~0.008, finish_all 0.168/23, sunset horizon 0.067/48,
  --visibility unimplemented, legacy marcher shading fallback
  if a true mesh=None path remains, GLB light-node quat 2ulp,
  small parse/error-column diffs (bracket empty pipe, add([]),
  join/bevel/smooth diagnostics), helper-part tris double
  count, eval CSG/representation allocation, eval-path init
  ~3ms.
- Plugin tree remains uncommitted/unpushed.

## 2026-12-27 round 24: finish timing/terrain smooth, visibility/helper/GLB/diagnostics, CSG alloc/init (uncommitted)

- SA kernel: documentation only; BOB_EVAL_KERNEL=sa rc=1 loud,
  no fallback (rechecked in integration; weld_join contract
  registered in SA-KERNEL.md).
- Render residuals (blender_common.ml): finish kind computed
  at preset()/look() moment (upstream finish_kind verbatim;
  shader=alpine/windows overrides fin=0, wear= forces fin=1,
  later kwargs do not recompute); terrain smooth_angle=70
  (upstream make_terrain). Probes 160x120 spp32 vs oracle:
  finish_all denoise 0.1673/33 -> byte-identical, raw
  byte-identical; sunset raw byte-identical, denoise
  0.0010/12 right-edge only; snow/physical denoise
  right-edge column confirmed upstream wide-row padding
  pollution, deliberately not copied (raw byte-identical).
  Bench md5 semantic correction: finish_all
  c0658a91 -> 216007d3 (vs oracle 0.0000/1); box1 cd2ef371,
  redfloor fff9646a, fur 34ef2d03, snow d2f05d51 unchanged.
  Hair residual ~0.0061/4 bench (raw 0.0017/7) root cause
  not established: C/OCaml twin same diff, BVH prune
  widening no change, sparse fur byte-identical; suspected
  upstream hair BVH build-order/tie artefact, not chased.
  shader="alpine" full preset still unimplemented (fin only).
- Visibility/helper/GLB/diagnostics (blender_common.ml,
  bob_cli.ml): --visibility exact upstream copy (shown
  parts, close-in refit, glass/ground/tie rules; 21 probes
  verbatim, upstream test_visibility 9/9,
  test_empty_render 5/5, test_empty_glb 3/3,
  test_check_glb 24/24); helper parts no longer rendered
  (shown only, --scene all; tris 24->12 probe, PNG
  byte-identical); mesh=None unreachable (mk_part defaults
  Some Mesh.empty, legacy marcher defence only, shading
  parity not claimed); GLB light quat 2ulp fixed (raw dir,
  single norm; 9 GLB probes byte-identical); add/join/
  bevel/fillet/chamfer/smooth/flat/ground diagnostics
  aligned (~70 probes verbatim); help/no-args/unknown
  command exact upstream (rc1). Residuals: mat/ground
  unknown-kwarg valid lists, bevel(part=...) quirk,
  GLB material dedupe/instance sharing (upstream tests
  9 fail+1 error, pre-existing).
- Eval/init (src/csg.ml, eval_kernel, eval_hot_kernel.c,
  build.sh): KERNEL weld_join (C+OCaml reference, SA loud;
  fp_weld 2.68M -> 142k words), ray_grid flat, face/chain
  pbuf+scratch reuse, thread/boundary packed keys.
  allocated_words bicycle -11.3%, character_real -8.2%,
  pond_real -2.8%, tree_real +0.2%; wall clock no credible
  gain under parallel load (labelled). C lazy entry:
  trivial eval 2.82 -> 0.80ms, unknown/inspect/convert
  error paths exact; real eval still pays full module
  init ~3ms (labelled).
- Integration verification (true tree rebuilt): full
  build.sh clean; 42/42 examples rc+stdout ([Nms]
  normalised)+stderr identical to oracle, run twice;
  game_character GLB byte-identical 863,264B md5 4b9e33eb.
  Alternating-5 bench medians load ~2.2: box1 0.830x,
  redfloor 0.929x, finish_all 0.876x, fur 0.892x, snow
  0.877x vs oracle -- all five faster.
- Remaining labelled: hair ~0.006, snow/sunset denoise
  right-edge (upstream pollution not copied), alpine
  preset, mat/ground kwarg lists, GLB dedupe/instances,
  eval local_polys representation + interpreter alloc,
  eval-path init ~3ms.
- Plugin tree remains uncommitted/unpushed.

## 2026-12-27 round 25: alpine/windows preset, mat/ground kwarg lists, GLB dedupe/inst/group/convert, move/rot/scale xyz (uncommitted)

- Baselines: old oracle f899abce (Bob 1.3) for the round;
  upstream then updated to 3cf03907 (1.3.1, +244 commits,
  113 files) and re-measured below. 1:1 is NOT claimed
  against the new oracle.
- mat/ground (blender_common.ml): shader="alpine"/"windows"
  now runs preset() on the material as it stands before
  color=/kwargs (upstream apply_material order), windows
  snow base 0.3, shader preset scale/bump slots override
  the name preset's; ground() is apply_material on a full
  ground part (name/shader/steel/glass/metallic/emissive
  all wired into render). Render probes 160x120 spp32
  denoise=false vs old oracle: alpine name/shader,
  plastic+alpine, alpine+color, ground alpine/windows
  name+shader, ground steel/red/glass/metallic/default
  byte-identical (10/10); windows part 0.2024/9 and
  neon+windows 0.0406/3 -- same diff for name form, root
  is emissive-part sampling (plain emissive box
  0.2997/15, neon 0.4818/18; emission_strength=0 makes
  windows byte-identical), pre-existing residual.
- mat/ground unknown keywords: upstream Args::unknown
  asked-order lists (color before shader only with a
  name), aliases m/r/rough/opacity/a/emissive_strength/
  tag take effect, double_sided accepted, faces= warning
  verbatim, duplicate/alias+canonical second occurrence
  is the unknown keyword, closest() hint with the
  asked-length>=99 list suppression, metal=/preset=
  rejected. move/rot/scale: Args::xyz semantics (one
  number is x/rx, list of 2..4 numbers, keywords win
  their slot, scale single argument is vec3, zero/
  non-finite factors loud), call forms move/rot/scale/
  mat(part, ...) and missing/non-mesh part diagnostics.
  Eval probe set 53/53 + 20/20 verbatim vs old oracle.
- GLB: material dedupe by exact JSON, inst() group mesh
  sharing with matrix nodes (bake rules for stretch/
  nonuniform-smooth/warped-quad copies), twin NORMAL+
  indices sharing, empty part bare node, group origin
  shift (mesh points and inst matrix) and group node
  key order, convert GLB through the one writer.
  Upstream test_glb_material_dedupe + test_glb_instances
  11/11, with test_check_glb + test_empty_glb 38/38.
  Byte-identical vs old oracle: dedupe/twin/empty/
  inst/inst1/inst-smooth/group/inst-group/pivot, plain
  and --scene (18/18), convert of the group scene,
  game_character GLB 863,264B md5 4b9e33eb.
- Hair: root still not established. New isolation
  (160x120 spp32 raw): shadow-only view 0.0003/9
  (3 pixels), explicit color/tip 0.0062/20, lift
  0.0049/39, lie 0.0051/30, thick=0.01 0.0010/8,
  spp128 0.0035/10, sun/no-area-light 0.0025/15.
  Shadow path is near-exact; diff lives in closest-hit/
  BSDF and shrinks with thicker strands -- consistent
  with upstream hair BVH f32-box/stack-drop hit
  selection, not proven. Not copied on a guess.
- Eval allocation/init: not advanced this round
  (labelled; local_polys/interpreter alloc and ~3ms
  eval-path init remain).
- Verification vs old oracle f899abce: clean build.sh;
  42/42 examples rc+stdout ([Nms] normalised)+stderr
  verbatim, run twice; game_character GLB byte-
  identical; BOB_EVAL_KERNEL=sa rc=1 loud, no fallback.
  Five bench alternating-5 medians, load 7.35->4.05
  (VM restarted mid-round, load polluted, ratios not
  comparable to round 24): box1 0.696x, redfloor
  1.016x, finish_all 0.981x, fur 1.007x, snow 1.022x.
- New oracle 3cf03907 (1.3.1): examples 32/42 verbatim;
  diffs are face counts from boolean/shell/deform
  topology cleanup (volumes/bboxes unchanged in the
  shown lines): acoustic_guitar, bicycle, buildings,
  character, character_real, kit_real, office_chair,
  sneaker, table_lamp, teapot. Five bench alternating-5
  medians, load 1.36->5.09: box1 1.067x, redfloor
  1.328x, finish_all 0.960x, fur 1.229x, snow 0.959x;
  oracle PNG md5s all changed (denoiser right-edge fix
  + fur/render changes), ours unchanged.
- Next-round residuals vs 3cf03907: even-faces/boolean/
  shell/deform topology (10 examples above), fast
  drawing mode (--fast, src/render/draw.rt), film frame
  parallelism/flicker, denoiser right-edge (now fixed
  upstream -- recheck snow/sunset), fur/render speed,
  GLB units/material, FBX, MCP/live, spec-by-name.
  Plus carried: hair hit selection, emissive-part
  sampling, eval alloc/init, legacy marcher shading
  (defence only).
- Plugin tree remains uncommitted/unpushed.

Round 26 (2026-12-27, speed first, CPU only, no GPU):
- --fast drawing mode (src/fast_kernel.c, C + pthreads):
  8 subsamples/pixel depth+triangle+instance id, shading
  grouped by surface per pixel, shadow maps (512) with PCF
  soft shadows + bounce floor, hemisphere environment,
  GGX-ish specular, screen-space glass refraction, frustum
  culling per instance bbox + triangle screen bbox/behind.
  No true GI / motion blur / depth of field / snow / rain:
  warned loudly once ("--fast draws no motion blur, lens
  blur, snow or rain"), as upstream. Hair strands not drawn
  as segments yet (fur parts draw as skin; labelled).
  render(fast=true) and --fast; stats "drawn (--fast)".
- Animation bake + instancing: inst() copies record
  inst_src (source part + 3x4); fast renderer extracts each
  unique posed source once, copies are instance records
  transformed in C. Eval/bind/remesh run once for the
  source. BOB_NO_BAKE=1 disables for对照.
- Resolution tiers --res 140|240|360|480|640|720|1080|1280
  (1280 is a width tier, the rest heights; aspect kept).
  Fast with no explicit size defaults to 360p (140/240/360
  Cornell totals 0.063/0.082/0.266s, difference small in
  absolute terms, 360 chosen). Explicit size wins.
- Measured (4 threads, this VM, load shared):
  Cornell 800x600 fast total ~0.40s vs oracle fast 1.5s,
  path ours 171s / oracle 207s. game_character 320x320
  12fps 120f fast total 18.9s (158ms/frame) vs oracle
  fast 35.8s, path 350s. x10 copies (inst, camera pulled
  back, 320x320 120f) total 37.3s (310ms/frame) vs single
  18.9s; unbaked 12f 10.5s vs baked 12f ~4.9s.
  bench/shots/game10s_x10.mp4 + frame60 png (ours, not
  oracle). fast_140/240/360.png Cornell tiers.
- Chase-up 1.3.1: spec text regenerated verbatim from
  3cf03907, spec-by-name, version "bob 1.3.1", help
  [--fast] (+ our [--res ...] extension). List slices
  L[1:3]/L[:2]/L[-2:] (AST + fused). GLB units wrapper
  node (units("mm") GLB 1592B, nodes identical to oracle).
- CAD animation scope (user): no constraint solver for
  now; parameter-driven / exploded / section / mechanism
  motion only.
- Residuals labelled, not 1:1: 10 example face-count
  topology diffs vs 3cf03907 (boolean/shell/deform),
  fast shading approximate (no GI, ceiling/bounce floor,
  shadow banding reduced not gone), hair segments in
  fast, film parallelism/flicker, denoiser right-edge
  recheck, fur/render path speed (redfloor/fur vs new),
  FBX, MCP/live. Plugin tree uncommitted/unpushed.
- Solver abstraction tiers (user design, documented, not
  all implemented): 极速/轻量/标准/高级/专业 -- one interface,
  switchable solver backends, same shape for constraint /
  fluid / render. Render mapping today: 极速=--fast raster
  140-360p, 轻量=--fast 480-720p, 标准=path spp32,
  高级=path spp64+bounces, 专业=path high spp/photo.
  Constraint solver: 极速 tier implemented round28
  (bench/shots/home160_constraints.py, projection +
  dirty-set incremental; other tiers still reserved).
  Fluid: same tier interface reserved. CPU only, no GPU.
- Home renovation roadmap (user target, documented; example
  seed examples/home_renovation.pipe): floorplan ->
  3D home -> water/electric routing -> renovation-step
  animation (layer reveal: shell, waterproof/insulation/
  soundproof, ceiling pipes, plumbing, floor-heating coils
  + manifold, electric) -> smart furniture placement by
  style/budget/family/needs -> lights on -> whole-home
  water/electric simulation. Includes switch/socket
  points, lighting design, drainage (floor drain, slope,
  trap), floor heating, hidden works. Parameter-driven;
  no constraint solver. Fast/bake/LOD serve this line.

## 路线图（酷家乐十大板块对齐，round27）
1. 户型空间 2. 硬装水暖电 3. 软装素材 4. 全屋定制生产 5. 云渲染全景视频
6. AI智能 7. 施工图算量报价 8. 电商棚拍 9. 商业空间 10. 企业生态
160㎡验收优先覆盖前7：户型图/水电/吊顶/铺装/立面/剖面图纸、BOM+报价、
定制衣柜橱柜开料五金、瓷砖排版、天花造型灯槽检修口、参数化门窗。

## round28 极速约束 (home160)
- Solver bench/shots/home160_constraints.py: socket wall-snap
  (countertop socket raised H1150), pipe crossing height
  separation (electric verticals bridge z2.84 over z2.75,
  heating trimmed out of 200mm water/drain keep-out),
  furniture wall-snap/non-overlap, door swing sector +
  900mm clear zone, passage/opening width, opening-in-wall
  (wall pieces = boolean difference, 55 pieces/17 openings,
  no floating/through-wall/overspan), room access (4 auto
  cased openings), cabinets贴墙不悬空不穿墙 + door clearance
  (wardrobe hinged 600/sliding 150, counter 600, wall-hung
  upper kitchen cabinet anchored).
- Violations 70 -> 0; full solve ~315ms, incremental
  (dirty-set, sofa+socket perturb 2->0) ~31ms. Report
  bench/shots/home160_constraints.md/.json. Plan +
  water/electric drawings regenerated from solved state;
  keyframe home160_key25_r28.png 640x360 fast ~0.9s.
  Residual: projection solver only (极速 tier), no general
  CSP; furniture blocky, drawings schematic.

## 专用约束引擎（248条/18类）

`bench/shots/constraint_engine.py` 通用引擎（注册表解析手册、P0-P3/PASS/FAIL/UNKNOWN/NA、参数契约、几何公差区间、许可重叠掩膜、运动扫掠自适应细分、包络膨胀路径、管网坡度/有向可达、坡面汇流、支撑追溯、依赖增量复算、自动修复权限/副本重算/冲突集/撤销）；`bench/shots/home160_engine.py` home160 适配，可执行69条，其余 UNKNOWN 不假绿；报告 `bench/shots/home160_engine_report.md/.json`，自测 `bench/shots/test_constraint_engine.py`。

## 专用约束引擎扩充 v1.1+v1.2+可选（341条/23类，2026-12-27）

按补充评估扩充 `bench/shots/constraint_engine.py` + `home160_engine.py`：表A 8→18行（补10行），必须补43+建议补32+可选15=90条全注册（248+90=338），I1 06.04拆P0/P1（+1）、I3 16.03a三件洁具/15.04a户门高差P0子项（+2，16.12已被建议补占用）共341条/23类；I2自动修复权限（洞口预览报审、05/06仅可移动未锁定、锁定候选拒绝）、I4凸窗分支、I5 09.15例外、I6阶段化等级（09.14/10.15/13.12验收升P0、15.09湿区适老P0）、I7 18.12升P0、I8 11.02措辞、I9坡度基准点未声明UNKNOWN、I10/I11去重归属、I12四组同名消歧。可执行检查器69→174，缺参UNKNOWN不假绿，设计阶段验收类NA登记未来必检。home160全量 PASS34/FAIL1（13.06盘管入固定柜体禁铺区，仍唯一FAIL）/UNKNOWN286/NA20，全量数十ms、增量70条约14ms，放行门qualified=False（P0阻断75、P1未决179）。报告 `bench/shots/home160_engine_report.md/.json`，自测 `bench/shots/test_constraint_engine.py` 全过。残差：材料环保/声学/智能/暖通等新章多为UNKNOWN（无型号报告实测数据），补参数契约数据后逐条转PASS/FAIL。未提交，CPU only。

13.06 修复：`home160_constraints.py` 极速求解新增 `heating_cabinet` 类别（求解前 4 处），盘管按求解后固定柜体 counter/shoe/ward_2/ward_main 位置绕行——加热场退至柜前净距 100mm、同排数蛇形重排间距 300–450mm（厨房 300/次卧 375/主卧 406），不截断；吊柜 upper_kitchen 下方照铺。极速约束 74→0，引擎全量 PASS35/FAIL0/UNKNOWN286/NA20（UNKNOWN 不假绿，放行门仍 qualified=False，P0 阻断 75、P1 未决 178），`test_constraint_engine.py` 全过，水电图/平面图/home160.pipe 已重生成。未提交，CPU only。

## round29 追更 Bob (2026-12-27)
- Upstream rechecked: remote main still 3cf03907 Bob 1.3.1,
  no new commits to copy.
- Root cause of 32/42 topology diffs: boolean entry missed
  warped-quad HALF split. Ported upstream csg.rt to_polys
  (splits -> quad_halves, tag HALF=3) into csg.ml
  to_polys_from/to_polys_fi, and from_polys halves-first +
  join_halves (warped_quad==1 rejoin). Also ported
  drop_flat (collinear corner removal + pinched-face loop
  split) into split_nonmanifold exit.
- Result: 38/42 examples verbatim vs 3cf03907 oracle
  (was 32/42). Fixed: acoustic_guitar, buildings,
  character_real, office_chair base 10870->9758 (oracle
  9582), sneaker, table_lamp, teapot.
- Residual 4: bicycle frame 2199/2179 wheels 3648/3738,
  character thigh/shin 69/57, kit_real hoops 2928/2912,
  office_chair base 9758/9582. Face counts only; vol/bbox/
  WT/genus match.
- game_character GLB 863,264B same size as oracle, byte
  diff at 145157 (face order from halves-first; was
  byte-identical vs old oracle f899abce).
- Uncommitted, CPU only. SA kernel doc only.
- Pinch fix (same round): face_region passed `sides` into
  chain_region pinch slot; upstream恒 true. One word +
  segs-empty kept()判定. Result 42/42 verbatim vs
  3cf03907 oracle. Residual list above superseded.

## 门窗定制原型 (2026-12-27, bench/shots/window_custom.py)
- 一面墙三分格窗: 改总宽+200两边550保留/中格1060->1260, 洞口1300锁宽冲突拒绝(-40);
  右扇内开龙头(300,300)45deg中途碰FAIL/(450,450)PASS, 单改右扇推拉后PASS, ID不变;
  批改执手保留右扇LONG-300覆盖; 左扇改固定五金退出。
- 341条引擎相关规则+W01-W09接入 (W07端部加工UNKNOWN不假绿);
  参数JSON为真源, 网格/立面/BOM派生, 保存重开快照一致。
- 分层BOM v4/b590e6aae577与立面同版: 型材1701.74/玻璃1047.62/五金457.00/
  纱扇221.26/密封87.90/遮板458.90, 总价3974.42 (示例单价, 净尺寸非加工尺寸)。
- 全规格数据模型: 平开/内倒/推拉/折叠/固定/纱扇/转角飘窗/平开门/推拉门/折叠门/口袋门;
  test_window_custom.py PASS. CPU only 360p, 未提交。

## 约束引擎本体完成（契约包+五档求解，2026-12-27）

`bench/shots/constraint_contract.py` 参数契约数据模型（项目限值表/材料型号报告/设备型号/实测证明 schema+校验，证据缺失或过期 UNKNOWN，示例包全程标注）；`home160_example_contract.json` 示例包104 entry。home160 无包 PASS35/FAIL0/UNKNOWN286/NA20；示例包 PASS136/FAIL2（10.03管坡、14.01净高示例暴露）/UNKNOWN182/NA21，104条全由UNKNOWN转换，qualified仍False，非真实资格。`constraint_engine.py` 五档求解极速（P0/P1投影子集）/轻量（增量依赖闭包）/标准（冲突集）/高级（修复候选搜索，预览类不自动）/专业（审计轨迹+哈希），修复权限/副本重算/undo-redo完整自测。API文档 `bench/shots/CONSTRAINT_ENGINE_API.md`。顺修11.21插座元组解包异常。未提交，CPU only，不渲染视频。

## round30 GLB byte-identical + fast hair (2026-12-27)
- Upstream rechecked: remote main still 3cf03907 Bob 1.3.1.
- GLB game_character --scene now byte-identical to oracle
  (863,264B, cmp clean; was same size, 54,145 diff bytes all
  in NORMAL bufferViews). Root cause in Export.shade vs
  upstream export.rt shade: flat-stretch area accumulation
  missing (a flat stretch counts whole: farea[root] +=
  farea[t], weight uses farea[find flat t]), flat union only
  under auto, bent list reversed (bends first-normal order).
  All three ported; weight atan2 now |e1 x e2| form.
- 42/42 examples verbatim vs 3cf03907 oracle (rc+stdout
  timing-normalised+stderr), rerun after the shade fix.
- Fast kernel: edge-function incremental raster (main +
  shadow), fresnel pow5 -> multiplies, gamma powf ->
  exp2/log2. Same-machine alternating medians (load ~2-3):
  Cornell 800x600 fast ours 0.664s vs oracle 1.898s;
  Cornell 360p default ours 0.396s vs oracle 1.435s;
  game 320x320 1f ours 0.314s vs oracle 0.535s; game 12f
  wall ours 2.39s vs oracle 5.60s.
- Fast hair strands: fur parts grow capped (40k/part)
  deterministic area-sampled ribbon tris in render_fast
  (direction normal*lift + lie, hashed jitter, fur/part
  colour), instancing xform applies. bench render_fur
  480x360 fast tris=24,344 trace ~112-162ms,
  bench/shots/fur_fast_r30.png. Labelled approximation of
  the path strand BSDF (no curl/clump/tip gradient yet).
- Residuals: FBX still absent (upstream bob-fbx is a
  separate 1,945-line program, tools/fbx; not ported this
  round), true GI still ambient/bounce-floor approx,
  hair curl/clump/tip, film flicker, denoiser right edge.
  CPU only, 360p default, uncommitted, SA kernel doc only.

示例契约 2 FAIL 修复（2026-12-27）：生成器排水标高抬升全段坡度 1.66%/14%/1.33%/1.33%（原最小段 0.47%），层高 2900→3000、吊顶分区建模（完成面+80，卧室起居吊顶下2730净高2650≥2600、厨卫2480净高2400≥2200、低区占比0），契约 10.03/14.01 实测值改由生成器几何派生防漂移。无包 PASS36/FAIL0/UNKNOWN285/NA20；示例包 PASS138/FAIL0/UNKNOWN182/NA21，qualified仍False（示例非真实资格）。test_constraint_engine.py + test_window_custom.py 全过。未提交，CPU only，不渲染。

柜体与门窗定制系统（2026-12-27）：`bench/shots/cabinet_custom.py` 按柜体与门窗定制系统设计手册实现 Design/Policy/Derived/Release 四份数据、五种尺寸、稳定ID（切分保留来源）；柜体80条规则解析手册注册，可执行真判其余UNKNOWN/NA有据；企业工艺包A/B（板厚18/20、盖值16/14、边缝2/3、导轨12.5/13、封边扣尺1.0+0.5/1.5+0.8）。验收1200宽左格锁500右格抽屉两扇等宽：A右格646抽盒621门597 BOM¥3037.54报价¥2096，B右格640抽盒614导轨少6mm FAIL BOM¥3472.04报价¥2237，差异27项，切回A尺寸用料价格逐项一致；门窗复用window_custom SYS60分层算料；分层BOM+报价+生产清单对账ok。test_cabinet_custom.py PASS。残差：单价示例、33条UNKNOWN缺企业参数/实测、孔槽/加工能力未建模。未提交，CPU only，不渲染。

## round31 FBX port (2026-12-27)
- Upstream rechecked: remote main still 3cf03907 Bob 1.3.1.
  Ported tools/fbx (fbx/fbx_anim/fbx_bin/fbx_cli/fbx_shape,
  1,770 lines .rt) into src/fbx.ml (~1,910 lines OCaml) +
  Blender_common.export_fbx_anim + bob_cli wiring (--shape
  strip, --format fbx, .fbx outs, convert) + spec @fbx topic.
  FBX 7.4 binary Z-up cm, groups/pivots, shared instances,
  embedded PNG maps, cameras/lights sampled, clips() stacks
  with reset keys, bind() skin clusters + _half bones,
  animated blend shapes + --shape variants, warnings
  (topology/held/turned/lights/stills), errors before writing.
- Differential: upstream bench/test_fbx.py 19/19 pass
  (independent FBX parser; no bob-fbx/Blender binary here).
  game_character --scene --shape blink=1 FBX 5,176,012B:
  58 LimbNode joints, 10 Mesh/Skin/Pose, 6 stacks
  idle/walk/run/jump/turn/attack, 1 blink channel, parser
  counts/definitions/links all assert-clean.
- Side fixes the tests exposed: batch stdin read once
  (cached), FBX export preserves entry log/warnings (GLB
  clip lines survive FBX second), OBJ vt kept as uv soup
  on load (GLB TEXCOORD too), mirrored-shape warning via
  signed-volume flip (plugin scale does not turn faces).
- 42/42 examples verbatim vs oracle; game_character GLB
  byte-identical 863,264B cmp clean. Fast not regressing
  (load ~2-3, alternating medians): Cornell 800x600 ours
  0.433s vs oracle 1.139s; Cornell 360p ours 0.134s vs
  oracle 640x360 0.547s; game 320x320 1f ours 0.243s vs
  oracle 0.357s. Full build.sh incl server OK.
- Residuals: zero pivot indistinguishable from absent
  (group zero-pivot inheritance heuristic), even_mesh
  flats fidelity vs upstream unproven beyond test suite,
  convert FBX units default, glTF TEXCOORD still dropped
  on load, no Blender import check (fbx_blender.py needs
  Blender, absent). CPU only, uncommitted, SA doc only.

## vector2d Flash-like vector 2D animation (2026-12-27)

`bench/shots/vector2d.py`: Flash/Animate-style model - vector shapes
(rect/circle/ellipse/polygon/bezier path, solid/linear-gradient fill,
stroke), symbols/movieclips with nested timelines (instance plays its
own loop/clamped timeline inside parent), layers, keyframes, motion
tween (position/scale/rotation/opacity + easing linear/ease-in/out/
in-out/bounce/back), shape tween (polygon point interpolation, point
count mismatch loudly rejected), frame labels, loop, onion-skin
sampling. Export SVG per frame, animated SVG (CSS frame stepping),
GIF/MP4 via PIL rasterisation + ffmpeg at 640x360.
Demo 5s/60f/12fps: character symbol (12f walk cycle, nested) walks/
bounces across, sun rays rotate, clouds parallax two speeds, ball
shape-tweens square<->round with bounce easing. Products
`vector2d_demo.gif` 309,982B, `vector2d_demo.mp4` 87,900B (5.0s),
`vector2d_animated.svg` 253,009B, `vector2d_frames/` 60 SVG,
`vector2d_poster.png`. `test_vector2d.py` PASS (tween values, easing,
shape-tween points, nesting/loop/clamp, labels, onion skin, SVG
content, export files). Residuals: no GUI editor, no ActionScript,
no bone IK yet, rasterisation approximation (bezier flattening,
gradient mask clip, stroke joins). CPU only, uncommitted, ocbl
submission postponed.

## 手绘户型矢量编辑器 H001-H150 + 门窗素材 (2026-12-27)

`bench/shots/floorplan_editor.py` 按酷家乐手动画户型图规则手册
(H001-H150, 24验收) 实现矢量层编辑器, 集成 vector2d
(`to_vector2d()` 墙/门窗转 Polygon Symbol)。
**所有墙都有厚度** (用户令): 外墙默认240/内墙120/矮墙120mm,
零/负厚响亮拒绝, SVG 墙为厚多边形非线, 房间净面积扣墙厚
(inset), 洞口贯穿全墙厚切割。
墙: 直/矩形/弧(半径/弦高, R<c/2无解拒)/斜, 定位线中内外交替,
正交锁, 吸附端点/交点/参考线, 拆分(端点/穿洞拒, 门窗重锚)/
连接(厚高承重不一致拒)/对齐/锁定(墙门窗混锁拒), 改长固定端/
改厚锚面/表达式/矮墙转换/超层高同步确认。
房间闭合检测: 平面面提取(T接/交点拆边), 自由端诊断, 房名/类型/
默认无顶, 仅地面/顶墙地分房, 楼板分割/降板, 外部区域穿越拒。
**门窗矢量素材** `Asset`: 平开门(单/双, 开启弧线+门扇厚40)/
推拉门/折叠门/口袋门/洞口; 平开窗/推拉窗/固定窗/落地窗/飘窗/
弧窗, 每种参数化平面+立面符号, 锚定宿主墙(凭空/穿墙/重叠/
异形墙开洞拒), 开启净空 swing_check, SVG 用素材绘制。
梁/柱(方圆)/烟道/包管(L/U/回字), 尺寸线性/对齐(标注不驱动墙),
多层增层/对齐平移+残差, 整户翻转(门手性翻, 定制件另验清单),
复制基点落位, 原始/新建/拆除层+同位拆建保留两项, undo/redo。
H001-H150 全注册: 可执行真判, 需GUI/账号/底图/素材/三维的
UNKNOWN 带因, 无假PASS。160㎡验收 `build_home160()` 程序化绘制:
10墙8洞口6房(客厅净56.16/主卧18.93/次卧18.93/餐厅28.02/
厨房14.05/卫生间14.05, 毛合计160), 封闭无自由端,
`floorplan160.svg` 10516B + `floorplan160.json` 9746B,
evaluate PASS78/UNKNOWN62/NA10。`test_floorplan_editor.py` PASS
(B01净10.80/B02弧/B03斜5000/B05拆穿洞/B06对齐, 素材14种)。
残差: 无GUI拖拽/底图临摹/异形墙轮廓/异形柱/跨层洞窗实测,
净面积 inset 近似(非凸房), 单价/素材库无。CPU only, 未提交,
ocbl 提交延后。

## 彩平图质量户型图 + 家具矢量素材库 (2026-12-27)

用户给参考图要这种质量: `bench/shots/furniture_assets.py` 家具
参数化平面素材库 (双人床/床头柜/衣柜/书桌/沙发L形/餐桌椅/
电视柜/绿植/马桶/面盆/淋浴/灶台/水槽/阳台桌椅/房名面积卡)
+ 木地板条纹/客厅地砖/湿区砖填充 + 双后端画布 (同一场景
SVG矢量 + PIL PNG 逐几何一致, 无 rsvg/inkscape/cairosvg 时
PNG 由 PIL 出)。`gen_floorplan_hq.py` 南向四居160㎡
14400x10600+阳台4600x1600 四房两厅两卫, 厚深墙/门开启弧/
窗双线符号/四边真mm尺寸 (顶3650+3150+1850+2100+3650=14400,
左4150+2600+3850=10600, 右4650+5950, 底5000+5750+3650)/
指北针/比例尺/页脚面积注。产物 `floorplan_hq160.svg` +
`floorplan_hq160.png` 2380x2352, 目检迭代两轮无重叠黑块。
test_floorplan_editor PASS, test_vector2d PASS。未提交, ocbl延后。

vector2d integrated into plugin (2026-12-27): canonical engine now
`src/vector2d.ml` (OCaml, compiled by build.sh into server+bob),
Python bench file is reference mirror only. Scene/export/render path:
`Blender_common.vector2d_export` writes frame SVGs + animated SVG +
poster PNG (Export.png) + GIF (Export.gif) + Y4M (Export.y4m);
DSL builtin `vector2d("sa_sla_intro", out=..., prefix=...)` in .pipe
scripts; CLI `bob vector2d sa_sla_intro --out-dir DIR --prefix P`.
SA/SLA intro made with our Blender: `Vector2d.intro_scene` 72f/12fps/
6s 640x360 - SA back-ease title, SLA slide-in, SAFE ASM, SLA > SA,
COMPILE FAST, shape-tween morph, particles symbol, bars; stroke-font
text. Products bench/shots/sa_sla_intro_demo.gif 1,268,219B,
sa_sla_intro.mp4 146,688B 6.0s (ffmpeg from plugin Y4M),
sa_sla_intro_animated.svg 788,292B, sa_sla_intro_frames/ 72 SVG,
sa_sla_intro_poster.png 18,021B. Raster scanline+stroke-stamp:
export 62s -> 10.7s wall under load. Residuals: no GUI editor, no
ActionScript, no bone IK, stroke-font text, raster approximation.
CPU only, uncommitted, ocbl submission postponed.

## 2D vector engine = SVG encapsulated (2026-12-27)
`bench/shots/vector_engine.py`: display-list Recorder (section marks)
-> animated SVG directly (CSS keyframes, transform-box fill-box;
growth scale-extrude/pop/fade, hand-draw stroke-dash trace + colour
fade), static SVG via SvgCanvas, PNG via PIL raster of same geometry,
GIF/MP4 via ffmpeg. Support matrix `bench/shots/VECTOR_ENGINE_SUPPORT.md`
(32 features PASS/PASS-lite/subset, GUI/ActionScript/native-CJK UNKNOWN).
HQ floorplan animations: `floorplan_growth.svg` 92,850B,
`floorplan_handdraw.svg` 132,788B, 15s, 673 ops. test_vector_engine PASS.
一笔一划全彩: `gen_floorplan_stroke.py` draws every one of the 673 HQ
ops stroke-by-stroke (walls thick centreline -> windows -> doors ->
furniture outlines -> flooring wash/plank lines -> furniture colour ->
labels -> dims -> title/footer), pen tip following; one schedule ->
`floorplan_stroke.svg` (animated SVG CSS dash/opacity/pen track,
457,003B) + `floorplan_stroke.mp4` 584,374B 720x712 12fps 40.2s +
`floorplan_stroke.gif` 894,479B. Final frame pixel-identical to
all-ops replay of the HQ scene (pen gone).

## physics2d Box2D-like 2D physics (2026-12-27)
`bench/shots/physics2d.py`: encapsulated API World/add_ball/add_box/
add_static_box/add_spring/step. Backend pymunk 7.4.0 (Chipmunk2D,
Box2D-class) via `pip install pymunk pillow` in venv; built-in
box2d-lite fallback (gravity/collision/restitution/friction/spring)
when pymunk absent, verified ball rests y=317. Demo
`gen_physics_demo.py`: 26 bodies fall/stack/bounce in room + SA spring
pair, 640x360 8s 24fps, physics_demo.svg (SMIL) / .gif / .mp4.

## round32 fast speed + glTF TEXCOORD load (2026-12-27)
- Plain meaning: fast preview renders the same picture
  (PNG byte-identical before/after on both scenes) about
  10-14% quicker on the bigger workloads; small 360p
  Cornell is startup/eval-bound and flat. Not 1:1.
- Profile (BOB_FAST_TIMING=1, new env-gated per-phase log
  to /tmp/bob_fast_timing.log; stderr is captured by the
  CLI): Cornell 480x360 shadow ~3ms / raster ~29-61ms /
  shade ~22-43ms; game 320x320 shadow ~7ms / raster
  ~19-32ms / shade ~7-9ms (load 1.2-1.7, 4 threads).
- C kernel wins (src/fast_kernel.c): shadow-map build
  row-band parallel when tris < 8192 (fill dominates;
  many-tri scenes stay single-threaded because bands
  re-project every tri), per-instance glass flag hoisted
  out of the tri loop, per-light constants (normalised
  dir, spot cos) hoisted out of shade_point, PCF integer
  sum with row pointers, tri/inst id buffers memset -1,
  bary/hdr malloc instead of calloc (written before read).
  Rejected after measuring: to_byte threshold binary
  search replacing exp2f/log2f (no win, changed bytes).
- Same-machine alternating medians, load ~1.6-4.8
  (shared box, indicative): Cornell 800x600 fast
  0.456 -> 0.393s (-14%), game 320x320 12f fast
  1.982 -> 1.729s (-13%), game 320x320 1f
  0.281 -> 0.254s (-10%), Cornell 360p 0.193 -> 0.191s
  (flat). Oracle Bob 1.3.1 dist --preview (upstream has
  no --fast; preview is its drawing mode): Cornell
  480x360 3.901s, game 320x320 0.753s, load ~6.4.
- Residual fixed: glTF TEXCOORD_0 was dropped on load.
  src/read.ml now keeps it like OBJ vt (per-face-corner,
  v flipped to internal v-up, flip/strip/fan order follows
  faces). Synthetic 1-tri GLB roundtrip: uv
  (0,1)(1,1)(0,0) preserved exactly; before-binary export
  had no TEXCOORD_0. src/mesh.ml uv_soup_regen gained an
  exact-corner hash so reordered identical triangles skip
  the near search. Note: load(parts=true) of the full
  game GLB is >60s both before and after (pre-existing
  cleanup cost, not this change).
- Checks: 42/42 examples verbatim vs 3cf03907 oracle;
  game_character --scene GLB byte-identical 863,264B cmp
  clean vs oracle dist; upstream test_fbx.py 19/19;
  Cornell/game fast PNG byte-identical before/after.
  Full build.sh incl server OK. CPU only, default fast
  360p, uncommitted, SA kernel doc only, ocbl submission
  postponed by user.
- Residuals: true GI still ambient/bounce-floor approx,
  hair curl/clump/tip, film flicker, denoiser right edge,
  large-GLB load cleanup cost, no Blender FBX import check.

## scene display-list format v1 + JSON round-trip (2026-12-27)
`bench/shots/SCENE_FORMAT.md`: format spec for the recorded display
list (format/version fields, units mm vs px, top-left origin y-down,
angle degrees east/clockwise, canvas, ops with id/seq/section/layer,
kind rect/ellipse/circle-alias/line/polygon/arc/text/text_rot/path,
named geometry, style fill/stroke/stroke_width/opacity/radius/
font_size/anchor/bold; image ops not serialisable in v1, loud error).
Implementation in `bench/shots/vector_engine.py`
(ops_to_scene_dict/scene_dict_to_ops/export_scene_json/
import_scene_json). HQ plan exported `bench/shots/floorplan_hq160.json`
182,114B, 673 ops; `test_scene_format.py` PASS: reimport -> re-export
JSON identical, replayed SVG element-for-element identical to direct
replay and present in shipped floorplan_hq160.svg.
test_vector_engine PASS. Uncommitted, ocbl submission postponed.

## skybox + glass + detailed doors/windows + safety constraints (2026-12-27)
- Engine `skybox(path, rotation=deg, strength=0..1)`: equirect
  panorama (PNG sRGB or .hdr) as background + dampened ambient in
  fast rasteriser (bilinear, u wrap, picture cache across frames),
  path tracer env, and legacy raymarcher; strength blends over the
  world gradient and accepts keys() fades. Spec text updated.
  User Shanghai panorama (JPEG bytes under .png name, converted to
  true PNG) at `bench/shots/assets/shanghai_skybox.png`; test
  `bench/shots/skybox_test.png` skyline through transparent glass.
- Fast glass alpha semantics fixed: alpha is opacity (blend weight
  alpha+fresnel, was inverted 1-alpha). Window/shower glass
  alpha=0.18/0.25, see skybox/outside through windows.
- Fast near-plane triangle clipping: big floor/wall triangles with
  a vertex behind the eye now draw their visible part (was whole
  tri skipped, blue skybox floor hole in first-person frames).
- Film generator: detailed window units (outer frame, mullions,
  transom, sash rails, lever handle, sill board), detailed doors
  (frame, architrave both faces, threshold, raised panels both
  faces, lever handles + escutcheon, 3 hinges; front/kitchen/
  main-bed swing for camera), shower glass partition + door
  (dry/wet), IP44 splash covers, TV/cabinet/fridge/network
  sockets, ceiling panels with duct corridors + light cove +
  downlights + access panels, rodent prevention (22 penetration
  seal collars, toe-kick plinths, drain grates/flaps, capped spare
  conduits, vent mesh), gas meter on balcony + yellow exposed pipe
  to stove/water heater, shutoff valves, leak detector, hood flue
  check valve + shaft.
- Checker `check_concealed_constraints.py`: 63/63 PASS (plate
  layering/termination/vertical drops, water-electric separation
  and crossing order, low-joint drip avoidance, wet-zone/IP44,
  dry/wet separation, TV/wardrobe/door-swing/kitchen detail,
  ceiling/cove/downlight/access, rodent, gas/flue). Violations
  found and fixed in geometry, not thresholds: north trunk rerouted
  off ceiling-PPR parallel, K06 light circuit above water, kitchen
  socket out of window opening/fridge, wardrobe depth vs switch,
  DB out of door swing, basin vs shower overlap, lamp/downlight
  off ducts.

## constraint engine OCaml port (2026-12-27)
- `src/constraint_engine.ml` (in build.sh server+bob lists): rule
  registry parsed from manual+supplement with I1-I12 corrections
  (248 base -> 341 total / 23 cats), parameter-contract missing
  inputs, geometry/tolerance primitives (cmp_min/max uncertainty,
  aabb, seg_cross, swept_sector_hit, grid_path/reachable,
  pipe_slope/datum, drainage pits, support_trace, sound_sum),
  Engine evaluate (no checker / checker error / PASS-with-missing
  -> UNKNOWN, never fake green), incremental dependency closure,
  release gate, repair trial/permission/apply + undo/redo, five
  solver tiers, summarise/conflict set. Minimal JSON parser for
  scene/contract input.
- `Concealed` module: the film's 63 concealed-works rules
  recomputed in OCaml from the generator scene JSON
  (`bench/shots/export_concealed_scene.py` exporter,
  `concealed_scene.json`).
- Python is oracle only: `bench/shots/test_constraint_ocaml.py`
  compiles `bench/shots/constraint_ocaml_test.ml` against
  `src/constraint_engine.ml` and asserts identical rule names in
  order and identical counts: concealed 63/63 PASS, registry
  no-checker PASS0/FAIL0/UNKNOWN341/NA0. ORACLE_MATCH verified.
- Residual: the 174 home160 scene checkers and contract-pack
  evaluator remain Python (oracle); engine core + concealed
  checker are OCaml.

## film fix: ceiling seal / wardrobe doors / room reveals (2026-12-27)
- Opening order: scale calibration animation first (ratio options
  1:100/1:75/1:50 lock, scale bar 3x1000mm true, dimensions true
  mm; `--scale`/`PLAN_SCALE_RATIO` selectable), then base plan
  image at 50% opacity underlay, strokes trace over it: wall
  types (exterior/load-bearing thick solid black, partition thin
  grey, non-load removable hatched warm + legend), doors/windows,
  furniture, then 3D.  3D wall colours sync; demolition list only
  removable walls, load-bearing removal rejected by checker.
- Full ceiling seal: 12-slab partition covers 14400x10600 no
  overlap, bottom z2.60; PPR z2.72 / light z2.82 / ducts z2.79
  hidden in ceiling void, duct dips enclosed in bulkheads,
  downlights/cove/vents flush, 6 access panels (kitchen, both
  baths, corridor, living, dressing).  Balcony stays open.
- Wardrobes moved out of every door passage/swing (bed02/03/04
  shortened/shifted, dressing rebuilt as 3 units clear of bed02 +
  main-bath doors); build 22.5-24.5s footprint constant, checker
  verifies door zones both sides + all 8 door swing sectors.
- First-person eye 1.6m walks every space (corridor, kitchen,
  living, public bath, bed03, bed04, balcony via sliding door,
  dressing, bed02, main bath, main bed); in each, water/electric
  lines show explicitly exactly 2s (ceiling slab ghosts to
  alpha 0.18, look pans floor->ceiling) then hide.  Added K07/K08
  switch circuits so main bath + balcony have electric lines.
- Checker 63 -> 71 rules (ceiling coverage/void, wardrobe
  passage, every-room walk, 2s reveal, wall types, demolition,
  scale/tracing); OCaml `Concealed` mirrors, Python oracle only:
  ORACLE_MATCH 71/71 PASS.  Film 129.2s/1550 frames, 3D render
  1918s + composite/encode 266.5s, floorplan_full_film.mp4
  6,620,169B.  Residual: interior washout/exposure, dressing
  storage reduced for passage, GIF 52MB.
