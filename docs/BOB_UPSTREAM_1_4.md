# Bob 1.4 chase-up (segment I)

User order 2026-12-30 12:30: restart the OCaml Bob (ocbl,
sealed 2026-12-29 evening at segment H 232/236) and chase
upstream. Permanent rule (2026-12-29 20:27): copy every face
whole from upstream semantics/algorithm/tables; no local port
plus invented approximation, no substitute algorithm, no
tuning to pass; upstream approximations (draw.rt fast) copied
exactly; an incomplete copy is reported incomplete.

## Upstream taken

- Bndrwe/bob (MIT) tag `v1.4` =
  `59e8bde13b324a676246b1bc1ca6f25852b2ec04`; main is one
  commit past it, `7f6ec917` "Benchmarks of Bob 1.4 against
  Sculta 0.6.0 and Blender" (benchmarks only).
- Taken per-file through the GitHub API (no clone):
  recursive tree of the tag, 830 blobs, every blob's git
  sha1 verified against the tree, 0 mismatches, into
  `~/workspace/bob-upstream-1.4` (the 1.3.3 tree at
  `~/workspace/bob-upstream-1.3.3`, v1.3.3 = `1eb7333`,
  is kept as the differential baseline).
- Official binary `dist/bob-linux-x86_64` (1,232,658 B)
  answers `bob 1.4`.
- v1.3.3..v1.4: 145 commits, 110 files changed
  (compare API). New source files: `src/fall.rt` (1000
  lines, physics), `src/jpeg.rt` (407 lines),
  `tools/glb_bake.py`, `tools/strip/src/pack.rt`;
  new examples dominoes/falling_apples/wrecking_ball;
  new upstream tests test_physics (305), test_textures
  (567), test_surfaces (130), test_indexed_mesh (56).

## Semantic faces (release notes + spec diff + commits)

| # | upstream face | ocbl at 8035cd5 | verdict |
|---|---|---|---|
| 1 | `drop(parts, speed=, spin=, bounce=0.2, friction=0.5, density=1000\|mass=, gravity=9.81, floor=)`: parts fall/hit/bounce/stack/roll; still = at rest, film from t=0, animated GLB; inst copies by name; `src/fall.rt` whole solver | missing (`unknown function 'drop'`) | **抄段 I.2** (below): whole fall.rt port |
| 2 | GLB/glTF PNG+JPEG textures load (base colour, roughness, normal, glow/emissive), several materials via `load(parts=true)` | GLB vertex colours only; pictures dropped | **需抄**: read.rt dress/texture faces + jpeg.rt |
| 3 | `texture="f.jpg"` JPEG everywhere (baseline+progressive), sRGB | texture= PNG/HDR only | **需抄**: jpeg.rt whole decoder |
| 4 | PNG alpha cuts holes (leaves/fence/lace), also light/shadows, fast sift | alpha not cut | **需抄**: render + draw.rt sift/there() |
| 5 | `plane(sx,sy,t=0)` / `sheet(rows,t=0,wrap_u=)`: one layer, both sides, UVs 0..1, WT=NO, doubleSided in GLB/merge; t in (0,1e-6] and t<0 are `sheet:` errors; copies/array/radial/mirror/join keep open parts whole; subsurf on open sheet | plane has no `t` kw (error); sheet t=0 thickens to a closed solid (faces 6 vs upstream 1) | **抄本段** (below) |
| 6 | `mesh(vertices,faces,uvs=)`: polygons by corner numbers, per-vertex UV, error wording `mesh: faces[i] must be 3 or more...`, unused verts dropped, seam duplicates welded by close() | missing (`unknown function 'mesh'`) | **抄本段** (below) |
| 7 | `flip()`: turn faces over (`Mesh::invert`), volume sign flips | missing | **抄本段** (below) |
| 8 | Films keep still parts once (tris/trees/materials/strands), remake only what moves; blurred frame stays traced if fast= turns on mid-shutter; strands in files same with/without film | per-frame remake | 需抄 (perf + strand identity) |
| 9 | Live preview: fly from current view, aspect kept, material pictures with holes | no live tool | gap (tooling) |
| 10 | `tools/glb_bake.py`: bake shader patterns into GLB textures; glb_atlas keeps scenes, reflected normals; glb_merge keeps transmissive separate; glb_shapes reports no-move shapes | atlas/uv/shapes/merge copied 1.3.3; bake missing | 需抄 (tool, verbatim MIT) |
| 11 | MCP: eval reports only changed parts; truncated PNG rejected; shorter shapes line | no MCP tool | gap (tooling) |
| 12 | Batch: linked outputs rejected within a job before writing any; Windows volume/file-id identity; GPU linked outputs one worker; shared asset cache reconciled | batch exists; linked-output guard not verified | 需抄/核 |
| 13 | fast render: clip geometry behind orthographic cameras (draw.rt clip_eye); empty pictures in blocks; no per-ray calls | fast RMS 19.233 red (segment H); ortho clip not copied | 需抄 with fast face; RMS stays red until whole draw.rt face lands |
| 14 | `mat()`: a cloak is not oak (word starts in the name itself) | preset name matching exists; cloak case not verified | 核/抄 small |
| 15 | repair(): tell a face from the same one without point 0 | repair exists | 核/抄 small |
| 16 | GLB: untransformed nodes reuse parent transform; nodes turn about the middle; atlas without material list; OptiX streamed buffers | read/export exist | 核/抄 small |
| 17 | FBX: pictures of loaded models with alpha/glow; motion as now | FBX write exists, pictures of loaded models not verified | 需抄 |
| 18 | TIFF float heights finite; srgb_convert nested colours in color(); check_glb triangle counts; fuzz partial/skipped | partly | 核 small |
| 19 | spec.txt wording: drop/mesh/sheet t=0/texture jpg/load pictures lines; many lines shortened (size round) | spec at 1.3.3 + ocbl extras | **抄本段** for the semantic lines; wording-only shortenings not chased line by line |
| 20 | Size round: binary 1,249,792 -> 1,232,658 B, inlining/closure/list rewrites, strip pack.rt | own OCaml binary | n/a (no semantic delta) |
| 21 | Kernel/proofs (Lib.antt, Invariants) | n/a | n/a |
| 22 | Examples dominoes/falling_apples/wrecking_ball | missing | **抄段 I.2** with drop() |

Segment H reds carried: fast RMS 19.233 (gate <16) and
batch timeout. Upstream 1.4 touches draw.rt (ortho clip +
alpha-hole sift) and batch (linked outputs); neither is
claimed fixed here. Bench stays 232/236 until re-measured
at the same calibre; no full suite in daytime.

## This segment (I.1): one-layer surfaces + mesh() + flip()

Copied whole from upstream `mesh.rt thicken` thin branch,
`lang.rt sheet_prim/mesh_prim/plane/flip`, `cli.rt close`
(weld 1e-6 * bbox diagonal) and `export.rt` doubleSided
rule (`mat.thin && (one.is_some() || is_open(m))`), adapted
only in representation (part record gains `thin`, UVs ride
the existing per-corner uv list / uv_soup):

- `Mesh.thicken` t=0: single quad layer, no back/side
  faces, no orient; UV (c/nu, r/l) per corner; wrap_u
  seam u reaches 1 on the closing quad.
- `plane(sx,sy,t=0)` via the same thicken of the 2x2 grid;
  `plane()`/`plane(1)` defaults sx=1, sy=sx, t=0.001
  (upstream defaults; ocbl before required both sizes).
- `sheet(...,t=0)` thin; `t<0` or `0<t<=1e-6`, bad rows:
  upstream `sheet:` error wording.
- `mesh(vertices,faces,uvs=)` with upstream validation and
  error wording, drop_unused, close() weld; thin=true.
- `flip()` pipe op: faces reversed (upstream invert).
- GLB material `doubleSided:true` when thin and open
  (merge path: thin kept when the merged mesh is open).

Not in this segment, honestly: drop()/physics, JPEG,
GLB textures, alpha holes, film still-part reuse, live,
MCP, glb_bake, batch linked-output guard, fast ortho clip.
Version string stays 1.3.3 until the semantic faces above
land; spec lines for the copied faces are synced now.

## Segment I.1 readings (2026-12-30, targeted only)

- Own differential probe `bench/bob14_surfaces/probe.py`
  (ocbl vs official 1.4 binary, same scenes): **20/21**.
  Sole red: `mesh(...,[(0,1)])` must be rejected as a
  face of fewer than 3 vertices; ocbl's value
  representation turns the 2-tuple `(0,1)` into the vector
  `(0,1,0)`, losing tuple arity, so it is accepted as an
  empty part. Explicit `(0,1,0)` matches upstream exactly.
  Kept red, not papered over.
- Upstream's own tests run against ocbl
  (`BOB=ocbl/bob python3 -m unittest test_surfaces
  test_indexed_mesh` in the 1.4 tree): **12/13**, sole
  failure `test_bad` (the tuple-arity case above).
  Passing includes copies staying whole
  (array/radial/mirror/at=/add/join), halves closing to
  watertight, merge doubleSided, plane/sheet t=0,
  polygon UVs (concave, point-on-side centroid fan,
  clockwise), indexed quad/tetrahedron/grid.
- Ordinary regression spot checks vs 1.4 binary
  (box, plane(2,3), cyl+add, box+box move): verts/faces/
  watertight/volume identical.
- Build: serial kernels (`BOB_JOBS=1`, added to build.sh
  for low-memory machines), ~87 s.
- Bench stays **232/236** (not re-measured; daytime, no
  full suite). Fast RMS 19.233 and batch timeout remain
  red and untouched by this segment.

Next segment order: (1) whole `drop()`/`fall.rt` physics
port; (2) `jpeg.rt` decoder + GLB/glTF texture loading +
PNG alpha holes; (3) film still-part reuse; (4) batch
linked-output guard + fast orthographic clipping (with
the segment H reds re-measured only after the whole
faces land).

## This segment (I.2): drop() physics, whole fall.rt

Copied whole from upstream `src/fall.rt` (1000 lines) into
`src/fall.ml`, function by function, constants included:
convex-hull corners (<=200, 1000-direction selection), ball
as one point with thick skin, still parts as triangle bodies,
Gilbert apart iterations, face outlines clipped
Sutherland-Hodgman, slept-pair touch reuse, impulse carrying,
press passes (bounce/friction/spring), six parts of five
passes per step, work cap MOST=2,000,000, path kept per step.
Integration copied from `lang.rt drop()/fall()`: drop() only
records names + four vectors, last line naming a part wins,
inst copies by name, shown parts only, still = at rest
(30 s cap), film from t=0, world kept across frame reruns
for the clip (here keyed by script digest + clip), pivot at
the body middle (mode 1), GLB placement transform
premultiplied, log `drop: at rest/still moving after X.XX s`,
upstream error wording. Animated GLB: pivot parts get
absolute pivot translation + axes-relative rotation channels
(upstream movers; curve drops still ones).

Representation only differs: upstream lanes are f32x4 with
points packed eight to a row; here lanes are f64 arrays.
The still-triangle grid query is the ascending box-overlap
scan its sorted/deduped result equals. No missing-assets
state exists here, so that upstream skip has no counterpart.
GLB scale channel for movers is not written (2 of upstream's
3 channels per falling part; translation/rotation exact).

## Segment I.2 readings (2026-12-30, targeted only)

- Upstream `bench/test_physics.py` against ocbl
  (`BOB=ocbl/bob FUZZ=0:40`): **16/16 OK** in 33 s,
  including free fall/bounce, perfect bounce, slide, slope
  24-32 deg, rolling, many-triangle floor, momentum, free
  spin angular momentum, 10-stack in m and mm, bowl,
  thin-and-fast, same-bytes GLB (repeat/threads=1/batch),
  wrong input, piles, carrier, 40 random scenes.
- Own differential probe `bench/bob14_drop/probe.py`
  (ocbl vs official 1.4, still bbox/log + errors):
  ball/pipe/slide/stack/thin-fast/spin/last-wins/still-
  stands bbox worst <= 0.0056, log identical; mm stack
  worst 0.15 mm; 8/8 errors upstream wording (unknown-kw
  valid list order differs). Chaotic piles diverge as
  f32-vs-f64 chaos, both plausible: bowl apple worst
  0.129 (46/50 vs 45/50 apples in bowl), slope-29 rest
  6.77 s vs 6.88 s, carrier top worst 0.033.
- Examples: film GLB frame-0 bbox identical, log identical
  (falling_apples rest 2.28 s vs 2.27 s); channels
  106/100/402 vs upstream 159/150/603 (no scale channel).
  Still-rest: dominoes worst 0.0125 (4.66 vs 4.51 s),
  apples/wrecking chaotic as above (wrecking rest
  23.70 vs 23.79 s). Speed ~4-6x slower than official
  (wrecking film GLB 10.5 s vs 1.7 s).
- Bench stays **232/236** (not re-measured; daytime, no
  full suite). Fast RMS 19.233 and batch timeout remain
  red and untouched.

Next segment order: (1) `jpeg.rt` decoder + GLB/glTF
texture loading (faces 2-3) + PNG alpha holes (face 4);
(2) film still-part reuse (face 8); (3) batch
linked-output guard + fast orthographic clipping.
