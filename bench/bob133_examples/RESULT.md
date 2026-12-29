# Bob examples 42 + anim export (segment G, 2026-12-29)

Base fd6c774. Upstream Bob v1.3.3 (1eb7333)
https://github.com/Bndrwe/bob examples/ listing taken from the
GitHub tree page (API rate-limited); missing .pipe files fetched
per-file via raw.githubusercontent at the pinned SHA, no clone,
no upstream binary run. Oracle values for density comparison are
the recorded 1.3.2 differential in
bench/bob132_geo_rw/examples42_result.txt (23 SAME / 19 DIFF).

## Examples name set

42 upstream .pipe now all present in examples/ (28 fetched this
segment: acoustic_guitar, alpine_valley, bicycle, camera_lens,
emissive_lights, evening_round, furnace_test, game_kit,
gear_train, hdri_lighting, interior_table, kit_real,
night_skyline, office_chair, outdoor_sun_sky, photo_textures,
physical_sky_sunset, pond, pond_real, shader_showcase, sneaker,
studio_product, teapot, terrain_alpine, tree, tree_real,
v8_engine, wear_and_dirt). Eval --json with our bob
(eval42.py): 41/42 rc=0 watertight; sketch_hinge rc=1
(clearance assert, segment F owns it).

## Density DIFF families

Most of the recorded 19 DIFF parts were already SAME at base
(revolve straight edges etc. from earlier segments). Remaining
four families shared one root: tube() default segs. Upstream
lang.rt tube primitive defaults segs=12; ours defaulted 32
(blender_common both branches, src/lang.ml 16). Fixed to 12.

Before -> after (faces), each landing exactly on the recorded
oracle part (full part dict equal, not just faces):
- breakfast_photo spoon 1193 -> 1053 = oracle
- buildings lamp_0..6 84 -> 44 = oracle
- evening_round head 1410 -> 1390 = oracle
- walk_cycle gloves 4384 -> 4308 = oracle

Full 42 before/after: only those four examples changed; the
other 38 byte-identical eval JSON. Against the recorded oracle
parts, every recorded DIFF part is now SAME except sketch_hinge
(knob/leaf/pin, segment F). Caveat: oracle was 1.3.2; example
files fetched at 1.3.3, parts compared as recorded.

bevel_fill_short (F=178 vs 176) and plate outline
merge_group/thread_edges remain: bevel/fillet is segment C
territory (convex_bevel), plate script not isolated; both stay
registered, not claimed.

## Anim export verification (probe.py, 8/8)

Already landed by earlier segments, verified here, docs were
stale: translation/rotation/scale channels, keyframe thinning
(linear translation/scale 11 frames -> 2 keys, rotation kept),
skin/bind GLB (walk_cycle: 46 joints, JOINTS_0/WEIGHTS_0,
34 rotation + 3 translation channels, keys 3..25), merged
writer keeps lights (KHR_lights_punctual) and camera; group of
merged parts is dropped upstream too (merged node carries no
group tag in export.rt glb()), so ours matches.

## Tests

- bench/bob133_examples/probe.py: 8/8 ok
- upstream test_anim.py vs our bob: 39 tests OK
- tests/run_tests.sh: TESTS_OK (see commit)
