# Bob v1.3.3 bench corpus differential — result (2026-12-29)

Corpus: upstream 1eb7333 (v1.3.3), 182 cases + 59 test files
(PROVENANCE.md).  Runner: run_corpus.py against our ./bob
(1.3.3), serial, case timeout 15s, test timeout 240s.
Expectations are the corpus' own ('# check:' headers re-implemented
in no-Sculta mode; test_*.py assertions run as-is with BOB=ours).
No upstream binary/harness executed.  Caveats: 'all' cases skip the
Sculta volume sub-check (upstream no-Sculta mode); 'glb' kind uses a
basic structural GLB check, weaker than upstream check_glb.py;
test verdict is file-level (one sub-failure = DIFF).

## Counts (name-set)

Update 2026-12-29 (test-fix segments A+B integrated): segment A
fixed 12 of its 21 test files, segment B all 21 (inset already
green at segment base); integration conflicts in blender_common.ml
(apply_pipe color vs pose/bind-warn, decimate bound path, material
extras/textures) and src/read.ml (unicode name decode) resolved
keeping both sides; two integration regressions found by the full
name-set re-run and fixed (skeleton parent=0 is root; named-clip
joint nodes rest at identity).  Full re-run, all 182 cases + 59
tests against the merged binary; no SAME name regressed vs the
previous full run (31 test names DIFF->SAME, 0 SAME->DIFF).
tests/run_tests.sh: TESTS_OK.

| set | SAME | DIFF | SKIP | total |
|---|---|---|---|---|
| cases | 179 | 0 | 3 | 182 |
| tests | 46 | 9 | 4 | 59 |
| combined | 225 | 9 | 7 | 241 |

Honest rate: SAME / (total - env-SKIP) = 225/236 = **95.3%**
(env-SKIP = 3 sculta-kind cases + test_cad_inspect + test_fuzz_retry;
feature-SKIP test_live/test_walk stay in the denominator).
Cases alone 179/179 = 100% (excl. 3 sculta SKIP); tests alone
46/57 = 80.7% (file-level).
This is the bench-surface rate; it is not a whole-tree percentage
(tools/docs/proofs still missing per docs/BOB_UPSTREAM.md).

## DIFF tests (9)

- `test_batch.py` — timeout 240s in harness; segment A full run 3m22s: 167/182 batch-vs-single agree, 15 disagree (bevel-intersect family, batch state/cache cross-talk suspected); not env-SKIP
- `test_buildings.py` — 1 sub-assertion: windows wall grime=1 vs 0 dark-pixel share ~unchanged (0.61477 vs 0.61488); grime active but strength/distribution differs
- `test_convex_bevel.py` — 1F: revolve bevel(all,0.3) volume 5.444 vs want 5.1684; deep bevel on revolve fan caps
- `test_decimate.py` — 1F: bound skinning gap 0.050 vs <2e-6 after decimate (weight top4 truncation/blend differs)
- `test_even_faces.py` — 5F+2E: GLB planar face re-triangulation / coplanar merge / collinear-point removal not done
- `test_fast.py` — 1F: --fast vs traced RMS 40.7 vs <16; render quality
- `test_fbx.py` — 5F: fur shape follow (known residual)
- `test_film.py` — 1F: film 8 samples quality 1.751 vs <1.65; render quality
- `test_first_try.py` — 1F: nut thread+cyl union boolean not watertight (genus); deep boolean

## SKIP cases (3)

- `37_bevel_concave_fill.pipe` — expectation is agreement with Sculta engine; no Sculta here
- `47_bevel_short_neighbour.pipe` — expectation is agreement with Sculta engine; no Sculta here
- `48_bevel_no_loose_sliver.pipe` — expectation is agreement with Sculta engine; no Sculta here

## SKIP tests (4)

- `test_cad_inspect.py` — env: needs OCP (OpenCascade) + tools/bob_cad.py, neither present
- `test_fuzz_retry.py` — env: imports upstream bench/fuzz.py harness, not imported
- `test_live.py` — feature: tools/live live-preview not copied yet
- `test_walk.py` — feature: tools/metal not copied yet

## SAME tests (46)

test_3mf.py, test_anim.py, test_assert.py, test_blend.py, test_chains.py, test_check_glb.py, test_closed_sweep.py, test_contact.py, test_default_look.py, test_deform_more.py, test_dense_cuts.py, test_draw.py, test_empty_glb.py, test_empty_render.py, test_first_guesses.py, test_flush_cut.py, test_formats.py, test_fur.py, test_gear_bore.py, test_glb_instances.py, test_glb_material_dedupe.py, test_inset.py, test_inspect_json.py, test_material_colors.py, test_merge.py, test_non_ascii.py, test_obj_uv.py, test_output_format.py, test_photo.py, test_photo_maps.py, test_pivot.py, test_read.py, test_remesh.py, test_rig.py, test_section.py, test_shaders.py, test_sharp_rims.py, test_shell_points.py, test_sketch.py, test_step.py, test_stick.py, test_unwrap.py, test_version_help.py, test_vertex_colors.py, test_visibility.py, test_weather.py

## SAME cases (179)

00_identical_boxes.pipe, 01_identical_cyl_chain.pipe, 02_touch_face.pipe, 03_touch_edge.pipe, 04_touch_vertex.pipe, 05_inside.pipe, 06_inside_tangent.pipe, 07_coplanar_tops.pipe, 08_sliver_1e-6.pipe, 09_cone_apex_on_face.pipe, 100_deform_curve.pipe, 101_load_missing.pipe, 102_gear.pipe, 103_gear_three_teeth.pipe, 104_gear_fraction_teeth.pipe, 105_gear_bore_too_big.pipe, 106_gear_pressure_angle.pipe, 107_thread.pipe, 108_thread_bad_radii.pipe, 109_thread_short.pipe, 10_coaxial_cyl_segs.pipe, 110_thread_fraction_segs.pipe, 111_warped_quad_split.pipe, 112_shell_slanted_open.pipe, 113_sculta_keyword_aliases.pipe, 114_lone_part_is_result.pipe, 115_mat_faces_warns.pipe, 116_bevel_batch_turned.pipe, 117_inst_then_mat.pipe, 118_realism_options.pipe, 119_bevel_horizontal.pipe, 11_cyl_half_seg_rot.pipe, 11_sliver_union_1e-3.pipe, 120_bevel_bad_selector.pipe, 121_bevel_bad_edges_type.pipe, 122_loft_repeated_point.pipe, 123_tube_u_turn.pipe, 124_bevel_plate_holes.pipe, 125_bevel_sharp_cylinder.pipe, 129_bevel_revolve.pipe, 12_tiny_scale.pipe, 130_group_nested.pipe, 131_group_inst.pipe, 132_group_prefix.pipe, 133_group_pivot_inherit.pipe, 134_group_no_part.pipe, 135_join.pipe, 136_join_bad.pipe, 13_large_scale.pipe, 140_add_shell_crash.pipe, 141_bevel_cut_rot_crash.pipe, 142_bevel_mirror_crash.pipe, 143_cut_shell_crash.pipe, 144_add_shell_watertight.pipe, 145_mirror_radial_shell_watertight.pipe, 146_coaxial_cut_watertight.pipe, 147_bisect.pipe, 148_bisect_zero_normal.pipe, 149_bisect_tangent.pipe, 14_bevel_cyl12_rot.pipe, 150_sharp_wavy_prism.pipe, 151_many_craters.pipe, 152_small_prism_hole.pipe, 153_thin_prism_rim.pipe, 155_short_fill.pipe, 156_remesh.pipe, 157_remesh_negative.pipe, 158_remesh_empty.pipe, 159_bevel_scale.pipe, 15_bevel_array_rim.pipe, 160_sharp_prism_rims.pipe, 161_bevel_tilted_scale.pipe, 162_nurbs.pipe, 162_text3d_turkish.pipe, 163_nurbs_weight_count.pipe, 164_inset_faces.pipe, 164_nurbs_zero_weight.pipe, 165_inset_collapse.pipe, 165_nurbs_one_point.pipe, 166_inset_depth.pipe, 167_inset_selector.pipe, 16_sphere_rings2.pipe, 170_sharp_any_direction.pipe, 171_sharp_plate_holes.pipe, 172_cut_hole_grid.pipe, 173_bisect_thin_slices.pipe, 173_sliver_union_1e-3_translated.pipe, 175_holes_in_line.pipe, 176_shell_radial_closed.pipe, 177_shell_self_crossing.pipe, 178_cut_flush_ring.pipe, 179_cuts_corner_of_two_faces.pipe, 179_loft_overlap.pipe, 17_mirror_diamond_edge.pipe, 180_cuts_leave_tiny_triangle.pipe, 181_cuts_short_edge_of_four_faces.pipe, 18_cone_array_vertex.pipe, 19_shell_then_cut.pipe, 20_nested_comprehension.pipe, 21_segs_out_of_range.pipe, 22_counts_out_of_range.pipe, 23_sphere_torus_rings.pipe, 24_tube_mitre.pipe, 25_mm_scale_weld.pipe, 26_bevel_slanted_vertical.pipe, 27_bevel_concave_untouched.pipe, 28_radial_axis_x.pipe, 29_extrude2d_reversed_z.pipe, 30_bevel_width_clamp.pipe, 31_inspect_bad_obj.pipe, 32_hdri_huge_header.pipe, 33_far_from_origin.pipe, 34_render_huge_size.pipe, 35_shader_far_scale.pipe, 36_tjunction_spike.pipe, 38_missing_texture.pipe, 39_anim_zero_frames.pipe, 40_anim_negative_frames.pipe, 41_anim_huge_frames.pipe, 42_anim_y4m_length.pipe, 43_revolve_smooth_normals.pipe, 44_render_unknown_view.pipe, 45_render_unknown_tonemap.pipe, 46_render_huge_spp.pipe, 47_render_alpha_passthrough.pipe, 48_render_alpha_zero_emit.pipe, 49_quarter_turn_exact.pipe, 49_render_alpha_light_mis.pipe, 50_near_miss_warns.pipe, 51_near_miss_quiet.pipe, 52_bevel_intersect_rot.pipe, 53_intersect_bevel_sphere.pipe, 54_expr_deep_parens.pipe, 55_expr_deep_chain.pipe, 56_shell_thin_face_union.pipe, 57_bevel_fill_slit_translate.pipe, 60_sweep_loft_booleans.pipe, 61_mirrored_bent_tube.pipe, 62_complex_office_chair.pipe, 63_complex_acoustic_guitar.pipe, 64_complex_teapot.pipe, 65_complex_gear_train.pipe, 66_complex_bicycle.pipe, 67_complex_table_lamp.pipe, 68_complex_sneaker.pipe, 69_complex_v8_engine.pipe, 70_sculta_sweep.pipe, 71_sculta_loft.pipe, 72_sculta_sheet.pipe, 73_bevel_star_prism.pipe, 74_bevel_star_all.pipe, 75_unknown_kwarg.pipe, 76_positional_segs.pipe, 77_revolve_bowtie.pipe, 78_extrude_crossing.pipe, 79_revolve_closed_ring.pipe, 80_bad_axis.pipe, 81_unknown_name.pipe, 82_discarded_part.pipe, 83_default_uses_param.pipe, 84_json_control_chars.pipe, 85_bare_words_loft_segs.pipe, 86_issue34_bevel_vertical_box.pipe, 87_issue34_cut_cyl.pipe, 88_inst.pipe, 89_inst_bad_scale.pipe, 90_deform.pipe, 91_deform_bad_mode.pipe, 92_text3d.pipe, 93_text3d_bad_char.pipe, 94_bevel_all_prism.pipe, 95_revolve_closed.pipe, 96_revolve_crossing.pipe, 97_sheet_closed.pipe, 98_bevel_holes.pipe, 99_bevel_rim_wide.pipe, edge_cells.pipe, grid_order.pipe, spaced_tools.pipe

## dot branch integration (2026-12-29)

dot-sol-bob133-fixes head 8b10812 (6 commits: revolve segs, grime order,
decimate endpoint weights, CSG untangle retry, array function,
even_faces balanced triangulation) cherry-picked onto fd6c774, no
conflicts, no test files touched. Local re-verification of the 9 DIFF:
test_convex_bevel OK, test_decimate OK, test_even_faces OK (3 fixed);
test_buildings still 1F, test_first_try still 1F, test_fbx 5F,
test_film 1F, test_fast 1F (unchanged); test_batch timed out at its
internal 300s under parallel segment load (unverified this round).
tests/run_tests.sh TESTS_OK; bench/bob133_tools probe FAILURES 0.
Cases full set not re-run this round (dot verified 179 SAME/3 SKIP,
zero regression). Rate by name-set: 228/236 = 96.6% (batch counted
DIFF as before).

## Segments F+G integration (2026-12-29)

F 01b11a5 (preview size/aspect, huge-size loud error, single-mesh
load stem, clearance gap) cherry-picked clean as 47d2ca5; G ca1b4cb
(examples 42/42, tube segs=12, anim export verified) as 7cd81df,
one docs/BOB_COMPLETE.md conflict resolved keeping both done-items.
Rebuilt ./bob (6m15s wall under parallel C/D load). Acceptance:
examples 42/42 eval rc=0 all watertight incl. sketch_hinge
clearance 0.1990; bench/bob133_tools probe FAILURES 0;
bench/bob133_examples probe FAILURES 0; tools/mcp/test_mcp.py
PASS 0 failed; test_live staged 23 ran, 1 env-network fail +
1 skip; tests/run_tests.sh TESTS_OK.
9 DIFF re-run individually: test_convex_bevel OK, test_decimate
OK (1 skip), test_even_faces OK (dot fixes hold); still DIFF:
test_batch (167/182 identical, mismatch only 48/52/53, 8m15s),
test_buildings 1F (0.61477 vs 0.61488), test_fast 1F,
test_fbx 5F, test_film 1F, test_first_try 1F.
Name-set: cases 179/0/3, tests 49/6/4, combined SAME 228,
rate 228/236 = 96.6% (env-SKIP excluded as before; F/G gains
are outside the corpus denominator: test_mcp/test_live/examples42).

## Segment C integration (2026-12-29)

C be4a054 (even_faces/convex_bevel/first_try/decimate) cherry-picked
onto 9a60498; 6 conflicts resolved by upstream v1.3.3 semantics:
decimate nearer-source src (no blend/top4), even_mesh in Mesh with
GLB even only without UV/bind (dot even_idx kernel kept), pipe-op
part-first list union, csg boolean_in drop_unused wrapper kept.
Rebuilt ./bob. Acceptance: 4 target tests OK (even_faces 7,
convex_bevel 7, first_try 21, decimate 12/1 skip); cases full
179 SAME/0 DIFF/3 SKIP (172_cut_hole_grid SAME on re-check);
remaining DIFF: test_batch 1 failed, test_buildings 1F,
test_fast 1F, test_fbx 5F, test_film 1F;
tests/run_tests.sh TESTS_OK.
Name-set: cases 179/0/3, tests 50/5/4, combined SAME 229,
rate 229/236 = 97.0%.

## Segment D integration (2026-12-29)

D f8120d9 (3 commits: render trio fast/film/grime, fbx fur
follow, batch flag reset) cherry-picked onto 5a30240; one
comment-only conflict in src/render.ml (grime order note) taken
from D. Rebuilt ./bob (1m44s). Full corpus re-run: cases
179 SAME/0 DIFF/3 SKIP, tests 51 SAME/4 DIFF/4 SKIP.
test_fbx OK (24 tests), test_film OK (2 tests) — both new
green. Remaining DIFF: test_batch (runner 240s timeout;
standalone original re-run twice hit its internal 300s
subprocess timeout under load ~3-4, segment D's 200/200 not
reproduced on this machine/load — counted DIFF),
test_buildings 1F (grime dark share 0.61477 vs 0.61488),
test_fast 1F (close_to_traced_picture), test_shell_points 2F
(verified also red on pre-D 5a30240 binary: not a D
regression, earlier SAME not reproduced).
tests/run_tests.sh TESTS_OK.
Name-set: combined SAME 230, rate 230/236 = 97.5%.

## Segment H integration (2026-12-29)

H 2d9c0e5/5978b8a/430121b (shell upstream turned>0 +
offset_raw most=1e-9 + boolean_try + convex invert-append;
denoise upstream guide apart/far scaling/patch replicate/corner
skip; fast draw.rt near/around/light + lit maps + net +
sky/room tables) cherry-picked onto 93b0072 clean.
Rebuilt ./bob (OCaml 4.14.2, BOB_SKIP_SERVER=1).
Full corpus re-run: cases 179 SAME/0 DIFF/3 SKIP,
tests 53 SAME/2 DIFF/4 SKIP. test_shell_points OK (10 tests)
and test_buildings OK (9 tests) — both new green.
Targeted: test_draw 4/4, test_default_look 7/7,
test_shaders 2/2, test_film 2/2 OK; tests/run_tests.sh
TESTS_OK. Remaining DIFF: test_fast 1F (RMS 19.233 vs <16;
far-table/spot-side raster residual, see segment I),
test_batch (runner 240s timeout; cumulative render time,
not a hang — segment H profile 311.6s total over 239 lines).
feature-SKIP test_live/test_walk stay in denominator.
Name-set: combined SAME 232, rate 232/236 = 98.3%.
