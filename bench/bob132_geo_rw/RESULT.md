# Bob 1.3.2 chase: geometry + read/write batch (2026-12-28)

Oracle 6896039 vs 3cf0390, files mesh/csg/ops/flat/export/read/uv/files/packed/rig.
Probe: probe.sh (result probe_result.txt), fixtures gen_rw_fixtures.py.
42 examples: examples42.py (result examples42_result.txt), eval --json
normalized (elapsed dropped); render-class compared on counts/log only.

## Upstream behaviour changes and verdicts

Fixed (same defect present):
- mesh volume/tri_volume + orient fan about a mesh vertex, local-edge
  cross (far translation: vol 2e8 -> 1). Also C kernels report_faces/
  report_tris/faces_stats (5 sites), blender_common signed_vol, and
  volume()/bbox()/size_* now exact mesh values (was SDF octree approx
  near origin only: box vol 1.018, moved box 0).
- csg/flat area2 about a loop point; flat sides/tidy size = half span
  (far sketch union2d failed at at=1e5, Invalid_argument leak; now ok).
- ops chain_cutter: fill run narrowing (negative run, tip rings) +
  1.3.2 k scaling (runs take at most 3/4 of edge, thinner on short);
  caller run computation copied; ray_inside_tris = upstream laps
  (+x ray, pi/e 1e-10 offsets, signed crossings).
- ops shell: empty faces returns dup (already passed, guard added).
- export/files solid: report volume; files wording = export wording
  (watertight counts / empty-flat-inside-out).
- read glTF: normalized signed clamp -1 (TEXCOORD_0 + v-flip already
  present, byte-identical GLB round-trip).
- read 3MF: _rels/.rels root plate only, unit from root file (fallback
  non-root plate if root empty), attr whitespace around '='.
  load(parts=true) report order = file order.
- uv face / soup_of_read: warped quad fan rotated when quad_split=2,
  as tri_mesh cuts it.
- load errors: unsupported mesh format / reading PATH: ... (os error 2)
  / PATH: the file is empty, broken or cut short.

Already aligned / no behaviour:
- csg/files/export loop rewrites, rig inline(never), packed spec data,
  uv inflate speed, mesh Img f32 px (render-internal, not probed here),
  export glb fur-strand primitives + take-by-index (fur byte-identical
  previous round; part names unique so take lookup equivalent).

## Probe results

SAME: vol_far, flat_far, shell_empty, load_glb_uv, load_glb_norm,
load_mf3_root, load_mf3_spaces, load_mf3_norels, load_warped_uv,
neg_load_missing (+ unsupported-format and broken-glb negatives,
error text identical). Inspect SAME on all 7 fixtures.
Export byte-identical: glb_uv obj/glb/stl, warped_uv obj/glb/stl,
vol_far obj/glb/stl/3mf. 3mf on open quad: both rc=1, same text.

Residual: bevel_fill_short F=178 vs oracle 176, vol/bbox identical
(4.736), exports differ (obj 10808/10714, glb 13540/9624,
stl 25284/24084, 3mf 7362/7017). Present before this batch too;
chain_cutter/run/ray now copied, remaining diff is downstream
boolean/cutter batching, not isolated. Not claimed parity.

## 42 examples

23 SAME, 19 DIFF (breakfast_photo, buildings, character,
emissive_lights, evening_round, game_character, game_kit,
interior_table, kit_real, office_chair, pond, pond_real,
sketch_hinge, studio_product, table_lamp, teapot, threejs_scene,
tree_real, walk_cycle). Diffs are pre-existing density/shape
residuals (remesh/smooth face counts multiples, small vol/bbox
deltas; sketch_hinge clearance log differs), not introduced by
this batch as far as isolated probes show; no baseline run was
available to prove zero regression per-example. Not full parity.
