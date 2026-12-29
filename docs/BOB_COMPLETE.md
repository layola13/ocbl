# Bob whole-repo completion inventory (segment E, 2026-12-29)

User order: copy Bob whole (v1.3.3, 1eb7333), not only the bench
surface. Calibre: same semantics verified by probe/differential;
a same-named stub does not count. Upstream tree 880 entries
(GitHub API recursive tree, earlier chase); this segment fetched
per-file via raw.githubusercontent at the pinned SHA (API was
rate-limited this round, so no fresh tree listing; blob sha1 of
each fetched file was computed locally and is reproducible from
the pinned SHA). No upstream clone, no upstream binary run.
Bob is MIT; copied Python/text files are verbatim upstream.

## Gap count by class (before segment E)

| class | gaps | notes |
|---|---|---|
| bench tests DIFF | 9 | segments C/D own these; E did not touch |
| tools missing | 12 groups | mcp, live, blender, bob_cad, installers, reel, gpu, metal, optix, native, strip, text(rest) |
| docs/skills | 5 | FAQ, FBX, 3d-printing, logos, skills/bob |
| examples | 42 upstream, ~21 ours, 19 DIFF at 1.3.2 oracle | full name list needs tree API |
| bench harness | 4 | fuzz.py, tokens.py, compare.py, live_view.js (+blender_bench, fbx_blender) |
| src structure/perf | 8 | math consolidation, lang structure, parallel load/cache, motion-blur keep, anim channels/thinning, merged lights/camera/group, FBX fur follow, density residuals |
| proofs/packaging | 4 | heap .antt, kernel .antt, release packaging/SHA256SUMS, binary size class |

## Landed in segment E (verbatim MIT, probed vs our ./bob)

- tools/mcp/bob-mcp.py + README + test_mcp.py. Probe: initialize,
  tools/list = spec/eval/render/live_preview/inspect, eval box
  WT=ok. Full upstream test_mcp.py vs our bob: 3 fails only —
  preview 400px (our --preview ignores requested size, gives
  400x400), huge render(size=(100000,100000)) error text missing
  "at most", live_preview same-script-other-cwd faces mismatch.
  All three root in our bob, not the copied server.
- tools/live/bob-live.py + bob-live.html + README. Upstream
  test_live.py staged at repo root layout: 21/23 pass, 1 skip
  (Playwright), 2 fails — network-reachable check (this VM's LAN
  address routes to localhost; environment) and render size
  400x400 vs 560x373 (same --preview size gap as MCP).
- tools/blender/bob_import.py + README + test_import.py
  (needs bpy; not run here, no Blender in VM).
- tools/bob_cad.py (needs OCP; test_cad_inspect stays env-SKIP).
- tools/install.sh + install.ps1 (upstream URLs verbatim;
  BOB_URL/BOB_DIST_URL/... env overrides are upstream's own;
  pointing them at an ocbl release needs a release to exist).
- tools/reel/reel.py + README (needs ffmpeg; scenes/*.json+pipe
  not fetched, names unknown without tree listing).
- skills/bob/SKILL.md + scenes.md.
- docs/FAQ.md, docs/FBX.md, docs/3d-printing.md, logo svgs;
  heap/README.md, kernel/README.md, tools/{gpu,metal,native,
  optix,macos}/README.md (docs only; the renderers themselves
  are NOT copied — see remaining).
- examples: animation, breakfast_photo, character,
  character_real, game_character, material_spheres,
  rounded_edges, sketch_hinge, table_lamp, terrain_mountains,
  threejs_scene + textures/{make_textures.py,fetch.sh}.
  Eval vs our bob: 10/11 rc=0; sketch_hinge assert fails
  (pin clearance -0.000001 >= 0.15 false) — real geometry gap.
- bench/fuzz.py, tokens.py, compare.py, live_view.js,
  blender_bench.py, fbx_blender.py (harness now present;
  test_fuzz_retry still env-SKIP in corpus runner layout).
- Probe: bench/bob133_tools/probe.py, 29/29 ok.

## Remaining, in dependency order

1. ~~Our-bob gaps exposed by copied tools~~ done segment F:
   --preview honours --size/aspect (upstream cli.rt eval_at:
   --size wins, else script size scales to 400 wide, spp
   capped at 8), huge render size loud error "render: size
   is at most 8192x4096 pixels in all" (prepare_frame),
   live_preview faces (single-mesh formats are one part
   named by file stem, OBJ o/g ignored), sketch_hinge
   clearance 0.199 (gap = upstream boolean-intersect
   volume, not a containment heuristic). test_mcp 0
   failed; test_live 1 env-network fail + 1 skip left.
2. ~~Examples full 42 + density DIFF~~ done segment G:
   42/42 present, 42 eval rc=0 with segment F sketch_hinge;
   tube() default segs 32->12 (upstream lang.rt) closed the
   last four density families (spoon/lamp/head/gloves) onto
   the recorded oracle parts; bench/bob133_examples/.
   bevel_fill_short + plate outline remain (segment C area).
3. ~~Anim/rig export~~ verified segment G (probe 8/8):
   rotation/scale channels, skin/bind, keyframe thinning,
   merged lights/camera all present; merged group drop
   matches upstream export.rt.
4. Parallel texture/model load + texture cache; motion-blur
   keep-across-moments (perf, semantics same).
5. ~~FBX fur shape-follow~~ done segment D (test_fbx OK).
6. GPU/Metal/OptiX/native/strip: upstream build.py files
   compile upstream .rt/Rust sources we do not have; copying
   build scripts alone would be a placeholder, so not copied.
   Real copy = port renderers to our stack (CPU-only direction
   currently; needs user calibre call). test_walk stays
   feature-SKIP until metal exists.
7. heap/kernel .antt formal proofs: structure only, no
   runtime semantics; fetch needs tree listing for names.
8. Release packaging: dist binaries + SHA256SUMS + workflows;
   binary size 1.25MB class not reachable with OCaml runtime
   as-is; installer URLs repoint once a release exists.
9. src structure: math.ml consolidation, lang.rt structure
   parity (semantics mostly have; structure differs).
10. Blender importer verification under real bpy; bob_cad
    under OCP; reel scenes fetch + ffmpeg run.

## Segment C integration (2026-12-29)

Segment C be4a054 integrated onto 9a60498 (conflicts resolved by
upstream semantics, see bench RESULT). Bench name-set now
229/236 = 97.0%; remaining DIFF 5: test_batch, test_buildings,
test_fast, test_fbx, test_film (segment D).

## Segment D integration (2026-12-29)

Segment D f8120d9 integrated onto 5a30240. test_fbx and
test_film green; item 5 (FBX fur shape-follow) done.
Bench name-set now 230/236 = 97.5%; remaining DIFF 4:
test_batch (300s internal timeout under load, D's 200/200
not reproduced here), test_buildings 1F, test_fast 1F,
test_shell_points 2F (pre-D red, verified on 5a30240).

## Segment H integration (2026-12-29)

Segment H (shell/denoise/fast draw.rt port) integrated onto
93b0072. test_shell_points and test_buildings green.
Bench name-set now 232/236 = 98.3%; remaining DIFF 2:
test_fast 1F (RMS 19.233 vs <16), test_batch (240s runner
timeout, cumulative render time). feature-SKIP test_live/
test_walk remain. Next: segment I fast spot-side raster +
batch parallel/cache semantics.
