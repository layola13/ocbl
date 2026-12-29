# Bob upstream chase-up

Upstream: https://github.com/Bndrwe/bob (Bob-Pipe, MIT).
Reference semantics for ocbl; see README.md.

## Chase log

| date | from | to | notes |
|---|---|---|---|
| 2026-12-28 | 3cf0390 (1.3.1) | 6896039 (v1.3.2) | geometry/read/write + render batches, bench/bob132_geo_rw, bench/bob132_render |
| 2026-12-29 | 6896039 (v1.3.2) | 1eb7333 (v1.3.3) + main 7534cf7 | this file; main past the tag is benchmarks only (README + bench/results) |

v1.3.3 released 2026-12-28 (100 commits, 118 files vs v1.3.2).
Checked 2026-12-29 via the GitHub API (read-only; no clone,
no upstream code run). Release headline: smaller Linux binary
(1,249,792 B), big textures load in half the time,
`eval --merge` one mesh/one material, GLB/glTF vertex colours
load, fewer MCP tokens, motion-blur films faster, FBX fur
follows shape, live preview watches all loaded formats,
bob-gpu/Metal fixes, many small reader/tool fixes.

## Difference table (v1.3.3 vs ocbl at 5554e33)

| upstream change | ocbl before | verdict |
|---|---|---|
| `bob eval --merge`: GLB one mesh/one material, colours in 4x4-square pictures (base/metal-rough/emissive, clearcoat in red of metal-rough), parts that can't merge (fur/moving/see-through/sheen/textured) stay apart and are named in a warning; spec + help lines | missing (unknown option) | **copied this segment**: Cli.merge, Export.glb_merged (merge.rt semantics), Blender_common.export_glb_merged eligibility, convert --merge, spec/help/version 1.3.3. Residual: merged writer has no lights/camera/animation/group nodes (export_glb_anim still owns those); moving = bound skin only |
| GLB/glTF COLOR_0 vertex colours load: area-weighted mean times material colour (white without material), 2..64 colours split into `name_colorN` parts under load(parts=true), >64 mean only, VEC4 alpha stepped over | missing (dropped; TEXCOORD_0 key also absent from read.ml key table) | **copied this segment**: Read.shades + shading, keys TEXCOORD_0/COLOR_0/type, VEC4 stride, parts=true expansion |
| version/spec 1.3.3 | 1.3.2 | **copied this segment** (bob_cli, build.sh C stub, spec_text) |
| tools/glb_atlas.py: textured parts into one mesh via texture atlas | missing | **copied 2026-12-29** with glb_uv/glb_shapes/glb_merge (verbatim, MIT) |
| FBX fur follows fixed-topology blend shapes + bones; fur spec lines | fur export exists, shape-follow missing | gap |
| Live preview watches every mesh/texture format Bob loads; commented asset paths ignored; GLB reload regression | no live preview tool | gap (tooling) |
| MCP: live_preview keyed by script+cwd, render/batch reports as lines not JSON, shorter tool texts (66 vs 92 tokens/variant) | no MCP tool in tree | gap (tooling) |
| Motion-blur films faster when only camera moves; materials/tree kept between moments; --set first-line keep fix; shutter in keep gate | motion moments copied in 1.3.2 batch; keep-across-moments missing | gap (perf; semantics same) |
| Big textures/models load faster, in parallel, kept between moments/scripts; picture cache by path_key | serial load, no cross-frame cache | gap (perf) |
| Path tracing perf: surface-to-lights once, f32 ray lanes, light sample not copied | own OCaml+C tracer |口径不同 (perf only, no semantic delta claimed) |
| Smaller binary: strip leaves writable data out, inlining choices, heap proofs | own OCaml binary | n/a |
| totex flat RGBE scanlines <8px; srgb_convert positional channels | tools not in tree | gap (tooling) |
| HDR decode tightening (cli/compare): scanline width check, packet bounds | decode_hdr exists; bounds partly | gap, small |
| glb/mcp reject non-finite float32s | normalized_factor clamps; accessor min/max not rejected | gap, small |
| Empty loft section guard (z_sections first-element) | loft rings filter empty; no crash path found | already safe /口径不同 |
| Metal glass contact fix; bob-gpu shutter samples/time, RX 6900 XT check; OptiX validation | CPU only by direction | n/a |
| bench/check_glb bad counts/huge rotations reported not raised; bench/test_* additions | own probes | n/a (upstream tests) |
| Reader/tool small fixes: filename splitting unified, empty mesh one place, triangles joined one place, backslash one place, morph correspondence skips, GLB morph shared-vertex rescan, terrain normals speed, glob iterative, handle cleanup, sparse/normalized accessor preservation in glb_merge/fbx/rig tools | mostly internal/perf; behaviour already aligned where probed in 1.3.2 batches | no semantic delta identified; not copied |

## Probes

bench/bob133_glbtools/probe.py: synthetic GLBs through
glb_uv (TEXCOORD_0 + double-sided), glb_merge (same-material join,
part nodes meshless), glb_shapes (morph delta + targetNames,
topology-change and non-finite float32 rejection), glb_atlas
(textured+plain one mesh/material, atlas image, UVs in 0..1) — 22/22.

bench/bob133/probe.py: --merge one mesh/one material/colour
squares/TEXCOORD_0, scene regression two meshes, see-through
left apart + warning text, COLOR_0 shade names + mean factor
+ material multiply (VEC4 and VEC3), version/spec.

## Appendix: v1.3.2..v1.3.3 commits (100)

| date (UTC) | sha | title |
|---|---|---|
| 2026-12-27 | 7f46bb1802 | read: load the vertex colours (COLOR_0) of a GLB or glTF |
| 2026-12-26 | 669a9897c8 | totex: use flat RGBE scanlines for textures narrower than eight pixels |
| 2026-12-26 | 1562a45760 | srgb_convert: count positional RGB channels separately from keywords |
| 2026-12-27 | 60edcc6412 | mcp: key live_preview sessions by script and working directory |
| 2026-12-27 | 71c814a109 | live: watch all mesh and texture formats that Bob loads |
| 2026-12-27 | 0017f4b82b | bench/check_glb: skip index bounds checks for invalid POSITION counts |
| 2026-12-27 | d2aeb22c5d | bench/check_glb: report bad counts and huge rotations instead of raising |
| 2026-12-27 | 71d815dceb | One mesh with one material: eval --merge for plain colours, tools/glb_atlas.py for textured parts too |
| 2026-12-27 | 85622a3e47 | FBX: carry exported fur along fixed-topology blend shapes |
| 2026-12-27 | 8c5bf27452 | Merge #208 |
| 2026-12-27 | 11b8832302 | Merge #209 |
| 2026-12-27 | 3bb1632bff | Merge #238 |
| 2026-12-27 | 6237784d2a | Merge #239 |
| 2026-12-27 | 9d5e1446cd | Merge #242 |
| 2026-12-27 | 1adff826d9 | glb, mcp: reject non-finite float32s and speed up Up filter and opaque 2x2 shrink |
| 2026-12-27 | 3fedc67fee | strip: leave the writable data out of the file and write them at the start; the file ends with the code |
| 2026-12-27 | 35fe7e2d3b | mcp: reports of renders and batches as lines, not JSON; shorter tool texts and skill |
| 2026-12-27 | d39fa12270 | cli: names of files taken apart in one way |
| 2026-12-27 | 9374246460 | files, export: the empty mesh in one place |
| 2026-12-27 | a16e362a85 | merge, files: triangles joined in one place |
| 2026-12-27 | 9b0bb97ea8 | fbx: names of files by the same function as in cli |
| 2026-12-27 | 9cad02e376 | native: one place for the backslash in names of files |
| 2026-12-27 | 240cb24ec8 | better choices of what is inlined |
| 2026-12-27 | 56c753344c | render, csg, lang: better choices of what is inlined |
| 2026-12-27 | f3d3699a1a | Merge #243 |
| 2026-12-27 | 0832f7eb24 | Read textures and models faster and side by side, and keep them between moments and scripts |
| 2026-12-27 | dece3f794b | Unpack pictures with less code |
| 2026-12-27 | a9485db56f | mcp: test canonical cwd reuse and guard state fetch in live_preview |
| 2026-12-27 | 0a9139727e | live: ignore commented asset paths and add GLB reload regression |
| 2026-12-27 | 879a8cbd71 | Test files that the scripts of a batch share |
| 2026-12-27 | 5d1e079f26 | Merge #235 |
| 2026-12-27 | 207cae30a6 | Let the lists of a picture grow into memory that is already there |
| 2026-12-27 | f67cdb3f04 | Merge the faster reading of pictures and models |
| 2026-12-27 | 5f38c61a80 | read: the colours of a part with less code |
| 2026-12-27 | 5c46702d97 | Pictures kept like models, unpacking and long numbers with less code |
| 2026-12-27 | 64b66aceb4 | Colours of loaded parts named where they are taken, less code |
| 2026-12-27 | 9b311dcde1 | fix(gpu): preserve binary HDR fixtures on Windows checkouts |
| 2026-12-27 | c213cb46cd | perf(gpu): build triangle boxes from the input bytes without a second corner array |
| 2026-12-27 | 7dd5a0e32f | Avoid copying scene suffixes during colour migration |
| 2026-12-27 | 59b02167b2 | perf(gpu): divide BVH builder threads in proportion to child sizes |
| 2026-12-27 | c3b55f0ccf | Better choices of what is inlined, tables of a code without calls |
| 2026-12-27 | b76346ec08 | Skip unchanged morph mesh corner correspondence |
| 2026-12-27 | 3a98023ca5 | Test skipping unchanged body meshes during facial morphs |
| 2026-12-27 | 6f7c653833 | Better choices of what is inlined, second round |
| 2026-12-27 | 5d69d5bcf3 | uv: a shift that the proof can follow |
| 2026-12-27 | 31ac6433eb | metal, gpu, fbx: the places where pictures are read now |
| 2026-12-27 | 53bfa28ac8 | Smaller copies of pictures without looking for their end at each pixel, adler as fast as before |
| 2026-12-27 | 83a749ce1e | Merge #245 |
| 2026-12-27 | 00efdb8951 | 优化 GLB 变形匹配，避免重复遍历共享顶点的相邻三角形 |
| 2026-12-27 | 7576e73fba | mesh, uv, step test: binary search dup, hoist PNG filter dispatch, linearize STEP regex |
| 2026-12-27 | 6c9abaa982 | Merge #238 |
| 2026-12-27 | 6497f07801 | Merge #239 |
| 2026-12-27 | 5f9cb2cfd6 | Merge #250 |
| 2026-12-27 | 59c382f113 | Merge #251 |
| 2026-12-27 | 62912d9611 | Merge #253 |
| 2026-12-27 | bb7aa259b2 | Merge #254 |
| 2026-12-27 | ed0aee1242 | Merge #252 |
| 2026-12-27 | 01b2124466 | Merge #255 |
| 2026-12-27 | 17f7e5e6a1 | lang, reel: guard empty loft sections and reject failed reel runs |
| 2026-12-27 | d9afdb1c6f | Path tracing: work out once what a surface sends to every light, pass vectors by reference, no branches in circle |
| 2026-12-27 | 2466b2502e | Path tracing: set up rays as lanes in single precision |
| 2026-12-27 | efdaee0619 | Films with motion blur: keep the tree and materials from moment to moment while the parts stay the same |
| 2026-12-27 | 07926fb16a | Metal: the sums of a frame's moments have a new type |
| 2026-12-27 | 459bea9b5a | Path tracing: the sample of a light is not copied |
| 2026-12-28 | fa24acf77e | Films with motion blur: move the materials on instead of copying them |
| 2026-12-28 | 33c5fc75c9 | Metal: the patch follows the moved materials |
| 2026-12-28 | 76459f5ea5 | gpu, metal: handle waitpid/spawn errors and empty material list |
| 2026-12-28 | 940337f6ab | live, compat, srgb: close HTTP/child handles and drop quadratic scans |
| 2026-12-28 | c0032ddc51 | gpu, strip: validate bridge inputs, fix weather accum, guard empty ELF sections |
| 2026-12-28 | 9e7d9d247c | Merge #256 |
| 2026-12-28 | abfc833315 | Merge #258 |
| 2026-12-28 | 94d0a477d2 | Merge #261 |
| 2026-12-28 | 24c6335e1f | Merge #260 |
| 2026-12-28 | 90e29e566e | ops: find the segment of a curve by halves (from #257) |
| 2026-12-28 | ac11fffb4d | render, read, metal: a floor inside the root, stop at the look found, used parts in a set (from #262) |
| 2026-12-28 | 939cea6a50 | draw: only the directions of the sky that count (from #259) |
| 2026-12-28 | de7f8d1014 | Pass floats to functions by call in float registers, and count the triangles in one of its own |
| 2026-12-28 | 720a8c727d | optix, gpu bench, decimate test: validate headers and avoid partial scene updates |
| 2026-12-28 | a13af95aba | Heap: a call that takes or frees a block passes on only what is not known there |
| 2026-12-28 | 63b0ffabef | host, blender, live test: iterative glob match, validate GLB headers, clean up handles |
| 2026-12-28 | b3677097d8 | Sum up counts in one place, fill the cells of a grid from their ends, and keep cold loops from being unrolled |
| 2026-12-28 | 5b652c964c | cli, bench, compare: tighten HDR decode and add file/exit checks |
| 2026-12-28 | 6634fc2788 | Metal, GPU and Windows builds: find the functions of real.rt and the options where they are now |
| 2026-12-28 | aa6cf8367e | glb_merge, fbx, rig, tokens: preserve normalized/sparse accessors and reuse buffers |
| 2026-12-28 | f71d9bc988 | metal: prefer entering surfaces on contact rays |
| 2026-12-28 | c8670b2f14 | Merge #263 |
| 2026-12-28 | 693888e043 | Merge #264 |
| 2026-12-28 | 8896f71395 | Merge #267 |
| 2026-12-28 | 945ada30a0 | Merge #265 |
| 2026-12-28 | 6b679c4ba5 | Merge #266 |
| 2026-12-28 | 4b85ee2a32 | docs(gpu): record the RX 6900 XT check on native Windows 11 |
| 2026-12-28 | 4f39053411 | Check subprocess exit status and close files in bench scripts |
| 2026-12-28 | c34a5f35d6 | fix(gpu): report samples and timings for the full shutter interval |
| 2026-12-28 | 1d57bebe91 | Speed up area-weighted terrain normals on the CPU |
| 2026-12-28 | 2d3565efdd | Merge #269 |
| 2026-12-28 | bc83148fcc | Merge #270 |
| 2026-12-28 | c0071a4441 | Merge #271 |
| 2026-12-28 | 882ddf8849 | Merge #272 |
| 2026-12-28 | 5025c96d01 | Check image dimensions in prepare (part of #268) |
| 2026-12-28 | 1eb7333bbe | Bob 1.3.3: notes, sizes and the program |
Plus main past v1.3.3: 7534cf796d 2026-12-28 Benchmarks of Bob 1.3.3 against Sculta 0.5.1 and Blender (README, bench/results only).

## Complete-copy gap table (user order 2026-12-29: copy Bob whole)

Calibre: every upstream semantic/structure/algorithm surface is in
scope; "have" means same semantics verified by a probe/differential,
not merely a same-named stub. MPFB plugin surface is our extension
and stays. Upstream v1.3.3 tree: 880 entries; src 28 .rt modules
(+render/draw.rt, spec/anim/files/lines .txt), tools/* (blender,
fbx, glb_*, gpu, live, mcp, metal, native, optix, reel, strip,
text, totex, srgb_convert, installers), bench (cases ~190,
test_*.py ~70, fuzz/tokens/compare), examples 42 .pipe, docs,
heap/kernel formal proofs (.antt), skills/bob.

### src modules

| upstream | ours | status |
|---|---|---|
| math.rt | src/math.ml (26 lines, V3 only) | partial: rest inlined in blender_common/render; consolidate |
| real.rt / conv.rt / num.rt / text.rt / at.rt | src/real.ml conv.ml num.ml text.ml at.ml | have (1:1 headers) |
| lang.rt (6100 lines) | src/lang.ml 1459 + blender_common handler | partial: evaluator split; semantics mostly have, structure differs |
| mesh.rt | src/mesh.ml | have-most; density diffs in 19/42 examples |
| csg.rt | src/csg.ml | have-most; bevel_fill_short F=178 vs 176; plate outline merge_group/thread_edges residual |
| ops.rt / inset.rt | src/ops.ml inset.ml | have-most; sharp/bevel residuals labelled in README |
| render.rt + render/draw.rt | src/render.ml + C trace/fast kernels | have-most; --fast divergence residual; SSS/hair spatial residuals; buildings shader slow |
| export.rt | src/export.ml + blender_common | have-most; anim channels all-frames, unnamed clip frames+1, merged writer no lights/camera/group |
| read.rt | src/read.ml | have-most; COLOR_0 added this chase; parallel load/cache missing (perf) |
| cli.rt | src/cli.ml + bob_cli.ml | have-most; parallel texture load/cache missing (perf) |
| anim.rt / rig.rt | src/anim.ml rig.ml | have-most; channel/keyframe residuals above |
| blend.rt | src/blend.ml | have (flagged .blend reader semantics) |
| coat.rt (fur) | blender_common fur | have-most; FBX fur shape-follow missing |
| decimate.rt / unwrap.rt / uv.rt | src/decimate.ml unwrap.ml uv.ml | have-most; density diffs labelled |
| flat.rt / gauge.rt / mend.rt | src/flat.ml gauge.ml mend.ml | have |
| merge.rt (1.3.3) | export.ml glb_merged | have this chase (lights/camera/group residual) |
| packed.rt | src/packed.ml | have (message table; re-sync each chase) |
| files.rt | src/files.ml | have-most |
| spec.txt/anim.txt/files.txt/lines.txt | spec_text.ml | have, re-sync each chase |
| main.rt | src/main.ml + bob_cli.ml | have |

### tools / bench / examples / docs

| upstream | ours | status |
|---|---|---|
| tools/totex.py, srgb_convert.py | tools/ (copied this chase, MIT) | have |
| tools/glb_atlas.py (1.3.3) | tools/glb_atlas.py (copied, MIT) | **have** (2026-12-29 segment; bench/bob133_glbtools probe) |
| tools/glb_merge.py / glb_shapes.py / glb_uv.py | tools/ (copied, MIT) | **have** (2026-12-29 segment; non-finite float32 rejection probed) |
| tools/mcp/bob-mcp.py | tools/mcp/ (verbatim MIT, segment E) | **have**: probe + test_mcp 3 fails root in our bob (preview size, huge-size error, live faces); docs/BOB_COMPLETE.md |
| tools/live/bob-live.py+html | tools/live/ (verbatim MIT, segment E) | **have**: test_live staged 21/23, 1 skip, 2 fails (env network, preview size) |
| tools/blender/bob_import.py | tools/blender/ (verbatim MIT, segment E) | **have**, bpy verification owed (no Blender in VM) |
| tools/fbx/* (bob-fbx) | src/fbx.ml (own) | partial: fur blend-shape follow missing |
| tools/gpu, metal, optix, native, strip, reel, text, bob_cad.py, install.sh/ps1 | reel+bob_cad+installers verbatim (segment E); gpu/metal/native/optix/macos README only | partial: GPU/Metal/OptiX/native/strip renderers missing (build scripts alone would be placeholder; CPU-only calibre call owed) |
| bench/cases (182) + test_*.py (59) + fuzz.py/tokens.py | bench/bob133_corpus (imported 2026-12-29, sha-verified) + own probes | differential set live: cases 179 SAME/0 DIFF/3 SKIP, tests 46/9/4, combined 225/236 = 95.3% excl env-SKIP; fuzz.py/tokens.py harness not imported |
| examples 42 .pipe | examples 21 + 11 upstream fetched segment E (10/11 eval rc=0, sketch_hinge assert gap) | partial: 23 SAME / 19 DIFF at 1.3.2 oracle; full name list needs tree API |
| docs (FAQ/FBX/3d-printing/STEP) + README | FAQ/FBX/3d-printing + logos verbatim (segment E) + own docs | have-most; STEP doc not found upstream at pinned SHA |
| heap/ + kernel/ .antt proofs | — | missing: formal heap/kernel proofs (structure only; no runtime semantics) |
| skills/bob | skills/bob/SKILL.md+scenes.md (verbatim, segment E) | **have** |
| dist/ release binary + workflows | build.sh | partial: no release packaging/SHA256SUMS, binary size not 1.25MB class |

### Algorithm/perf residuals (labelled, not hidden)

- 19/42 examples density DIFF (remesh/smooth multiples, small
  vol/bbox); bevel_fill_short F diff; plate F 1086 vs oracle 748.
- --fast renderer divergence; SSS/hair spatial residuals;
  buildings shader/eval slow; motion-blur keep-across-moments.
- Parallel texture/model load + texture cache (1.3.3) not copied.
- FBX fur follows body/shape (1.3.3) not copied.
- Anim export: rotation/scale channels, skin/bind in GLB,
  keyframe thinning (all-frames today).

### Follow-up segments, dependency order

1. ~~glb tools: glb_uv + glb_shapes + glb_merge + glb_atlas~~
   done 2026-12-29 (verbatim MIT copy, probe 22/22).
2. ~~bench corpus import~~ done 2026-12-29: bench/bob133_corpus,
   182 cases + 59 tests, name-set accounting in RESULT.md there;
   honest bench-surface rate 225/236 = 95.3% after test-fix
   segments A+B (see below).
3. Density residuals: 19 DIFF examples by family
   (remesh/smooth, bevel_fill_short, plate thread_edges).
4. Anim/rig export completion: channels, skin/bind, thinning,
   merged lights/camera/group.
5. FBX fur shape-follow; coat parity probes.
6. ~~MCP server + live preview~~ done segment E (verbatim; our-bob preview-size gap remains).
7. ~~Blender importer addon; bob_cad.py~~ copied segment E; bpy/OCP verification owed.
8. Parallel load + texture cache; motion-blur moments (perf).
9. --fast parity; SSS/hair spatial; buildings shader speed.
10. GPU/Metal/OptiX/native/strip/reel/installers; release
    packaging; heap/kernel proofs; skills/bob; docs sync.

## Bench corpus differential (2026-12-29, follow-up 2)

Imported upstream v1.3.3 bench/cases (182 .pipe) + bench/test_*.py
(59) + check_glb/fixtures into bench/bob133_corpus/upstream, every
blob sha1 verified against the GitHub API tree (per-file fetch, no
clone; examples/buildings.pipe likewise into examples/).  Our
run_corpus.py runs our bob against the corpus expectations
('# check:' headers in no-Sculta mode; test assertions as-is,
BOB=ours); no upstream binary/harness run.  Full name sets:
bench/bob133_corpus/RESULT.md + results.tsv.

- cases: 179 SAME / 0 DIFF / 3 SKIP (sculta-kind, no Sculta;
  full re-run 2026-12-29 after merging alias/positional +
  silent-accept and group/watertight/alpha/crash fix segments).
- tests: 46 SAME / 9 DIFF / 4 SKIP (2 env: OCP, fuzz harness;
  2 feature: tools/live, tools/metal not copied).
- Combined honest rate 225/236 = 95.3% excluding env-SKIP
  (feature-SKIP in denominator); cases 100% of runnable, tests 80.7%
  file-level.  This is the measured bench-surface rate; whole-tree
  copy is lower (tools/docs/proofs gaps above).
- Case DIFF families all fixed 2026-12-29 (alias/positional +
  silent-accept segment, 25 cases; group/watertight/alpha/crash
  segment, 13 cases).  Test DIFF 42 -> 9 by parallel test-fix
  segments A (12/21) + B (21/21) integrated 2026-12-29, full
  name-set re-run, no SAME regression.  Remaining 9 DIFF tests:
  batch (15/182 batch-vs-single, state cross-talk), buildings
  (grime strength), convex_bevel (deep revolve bevel), decimate
  (bound skinning gap), even_faces (planar re-triangulation),
  fast + film (render quality), fbx (fur follow), first_try
  (thread+cyl boolean watertight).  These feed follow-up 3 onward.
