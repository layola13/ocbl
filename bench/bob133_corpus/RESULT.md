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

| set | SAME | DIFF | SKIP | total |
|---|---|---|---|---|
| cases | 141 | 38 | 3 | 182 |
| tests | 13 | 42 | 4 | 59 |
| combined | 154 | 80 | 7 | 241 |

Honest rate: SAME / (total - env-SKIP) = 154/236 = **65.3%**
(env-SKIP = 3 sculta-kind cases + test_cad_inspect + test_fuzz_retry;
feature-SKIP test_live/test_walk stay in the denominator).
Cases alone 141/179 = 78.8%; tests alone 13/57 = 22.8% (file-level).
This replaces the earlier ~70% whole-copy estimate for the bench
surface; it is not a whole-tree percentage (tools/docs/proofs still
missing per docs/BOB_UPSTREAM.md).

## DIFF cases (38)

- `102_gear.pipe` — crash: line 5 col 5: gear: unknown keyword 'm' (valid: teeth module h pressure_angle bore rot z0 at)
- `107_thread.pipe` — crash: line 3 col 5: thread: takes 0 positional arguments, got 4; name the others
- `111_warped_quad_split.pipe` — crash: line 6 col 66: bezier: unknown keyword 'segs' (valid: pts n)
- `113_sculta_keyword_aliases.pipe` — crash: line 3 col 5: thread: bad arguments (see `bob spec`)
- `114_lone_part_is_result.pipe` — crash: line 5: expected part
- `130_group_nested.pipe` — centre at 6,-0,1 (Z up)
- `131_group_inst.pipe` — crate_1 is under the scene
- `132_group_prefix.pipe` — leaf2_0 is under the scene
- `133_group_pivot_inherit.pipe` — centre at 3,1,0.5 (Z up)
- `134_group_no_part.pipe` — exit 0: {"ok":true,"elapsed_ms":1,"parts":{"a":{"faces":6,"watertight":true,"volume":1,"bbox_min":[-0.5,-0.5,-0.5],"bbox_max":[0.5,0.5,0.5]}}}
- `162_nurbs.pipe` — crash: line 6 col 10: nurbs: takes 2 positional arguments, got 3; name the others
- `164_inset_faces.pipe` — crash: line 6 col 30: inset: takes 2 positional arguments, got 3; name the others
- `179_cuts_corner_of_two_faces.pipe` — wt b: watertight=False nm=1 b=0
- `180_cuts_leave_tiny_triangle.pipe` — wt p: watertight=False nm=0 b=14
- `181_cuts_short_edge_of_four_faces.pipe` — wt p: watertight=False nm=0 b=4; wt q: watertight=False nm=0 b=8
- `21_segs_out_of_range.pipe` — crash: exit -6: 
- `23_sphere_torus_rings.pipe` — wt d: watertight=False nm=8 b=0
- `24_tube_mitre.pipe` — crash: line 4 col 5: tube: unknown keyword 'closed' (valid: pts r rot z0 at segs)
- `31_inspect_bad_obj.pipe` — exit 2: Fatal error: exception Invalid_argument("index out of bounds")
- `44_render_unknown_view.pipe` — exit 0: {"ok":true,"elapsed_ms":1,"parts":{"a":{"faces":6,"watertight":true,"volume":1,"bbox_min":[-0.5,-0.5,-0.5],"bbox_max":[0.5,0.5,0.5]}}}
- `45_render_unknown_tonemap.pipe` — exit 0: {"ok":true,"elapsed_ms":1,"parts":{"a":{"faces":6,"watertight":true,"volume":1,"bbox_min":[-0.5,-0.5,-0.5],"bbox_max":[0.5,0.5,0.5]}}}
- `46_render_huge_spp.pipe` — exit 0: hatch/workspace/ocbl-submit/bench/bob133_corpus/upstream/bench/cases/46_render_huge_spp.pipe.png"],"render":"render 8x8 spp=1 bounces=6 tris=12 lights=3 threads=1 bvh=0.0ms trace=0.3ms denoise=0.1ms"}
- `47_render_alpha_passthrough.pipe` — luma 0..180 want 240..255
- `48_render_alpha_zero_emit.pipe` — luma 255..255 want 0..0
- `49_render_alpha_light_mis.pipe` — luma 249..255 want 150..180
- `54_expr_deep_parens.pipe` — exit 0: {"ok":true,"elapsed_ms":1,"parts":{}}
- `55_expr_deep_chain.pipe` — exit 0: {"ok":true,"elapsed_ms":1,"parts":{}}
- `70_sculta_sweep.pipe` — crash: line 5 col 5: sweep: unknown keyword 'scale_end' (valid: profile path rot z0 at closed scale twist segs)
- `71_sculta_loft.pipe` — crash: line 5 col 5: loft: unknown keyword 't' (valid: rings rot z0 at closed segs)
- `72_sculta_sheet.pipe` — crash: line 3 col 5: sheet: takes 0 positional arguments, got 1; name the others
- `76_positional_segs.pipe` — crash: line 3 col 5: sphere: bad arguments (see `bob spec`)
- `78_extrude_crossing.pipe` — exit 0: {"ok":true,"elapsed_ms":1,"parts":{"a":{"faces":6,"watertight":true,"volume":0,"bbox_min":[0,0,0],"bbox_max":[1,1,1]}}}
- `79_revolve_closed_ring.pipe` — crash: line 3 col 5: revolve: bad arguments (see `bob spec`)
- `81_unknown_name.pipe` — exit 0: {"ok":true,"elapsed_ms":1,"parts":{"body":{"faces":6,"watertight":true,"volume":1,"bbox_min":[-0.5,-0.5,-0.5],"bbox_max":[0.5,0.5,0.5]}}}
- `89_inst_bad_scale.pipe` — exit 0: ,1,1.5]},"p_1":{"faces":6,"watertight":true,"volume":6,"bbox_min":[1.5,-1,-1.5],"bbox_max":[2.5,1,1.5]},"p_2":{"faces":6,"watertight":true,"volume":6,"bbox_min":[3.5,-1,-1.5],"bbox_max":[4.5,1,1.5]}}}
- `90_deform.pipe` — crash: line 6 col 20: deform: takes 1 positional arguments, got 2; name the others
- `95_revolve_closed.pipe` — crash: line 3 col 5: revolve: bad arguments (see `bob spec`)
- `97_sheet_closed.pipe` — crash: line 4 col 5: sheet: takes 0 positional arguments, got 1; name the others

## SKIP cases (3)

- `37_bevel_concave_fill.pipe` — expectation is agreement with Sculta engine; no Sculta here
- `47_bevel_short_neighbour.pipe` — expectation is agreement with Sculta engine; no Sculta here
- `48_bevel_no_loose_sliver.pipe` — expectation is agreement with Sculta engine; no Sculta here

## DIFF tests (42)

- `test_3mf.py` — exit 1 1.9s: Ran 17 tests in 1.804s |  | FAILED (failures=4)
- `test_anim.py` — exit 1 38.8s: Ran 39 tests in 38.626s |  | FAILED (failures=5, errors=1)
- `test_assert.py` — exit 1 5.1s: FAIL seed 38: 0.00909533796900262, not 0.000000 | FAIL seed 39: 0.013179591400664731, not 0.000000 | 56 failed
- `test_batch.py` — timeout 240s
- `test_blend.py` — exit 1 4.6s:     p, w = j["parts"]["a"], want(*signs, r) |            ~^^^^^^^^^ | KeyError: 'parts'
- `test_buildings.py` — exit 1 5.2s (rerun with examples/buildings.pipe imported): Ran 9 tests, FAILED (failures=1, errors=1)
- `test_chains.py` — exit 1 22.0s: Ran 8 tests in 21.913s |  | FAILED (failures=1)
- `test_closed_sweep.py` — exit 1 1.8s: Ran 5 tests in 1.632s |  | FAILED (failures=23)
- `test_convex_bevel.py` — exit 1 2.1s: Ran 7 tests in 1.999s |  | FAILED (failures=4)
- `test_decimate.py` — exit 1 20.7s: Ran 12 tests in 20.549s |  | FAILED (failures=11, errors=1, skipped=1)
- `test_default_look.py` — exit 1 3.5s: Ran 7 tests in 3.344s |  | FAILED (failures=3)
- `test_deform_more.py` — exit 1 11.7s: FAIL decal_anchor("label", size=(1,1)): {'ok': False, 'error': "line 1 col 18: unknown function 'decal_anchor' (see `bob spec`)"} | FAIL intent("open"): {'ok': False, 'error': "line 1 col 18: unknown function 'intent'; did you mean 'inset'?"} | 64 failed
- `test_draw.py` — exit 1 0.5s: Ran 4 tests in 0.328s |  | FAILED (failures=1)
- `test_empty_render.py` — exit 1 6.6s: Ran 6 tests in 6.491s |  | FAILED (failures=1)
- `test_even_faces.py` — exit 1 2.1s: Ran 7 tests in 1.987s |  | FAILED (failures=5, errors=2)
- `test_fast.py` — exit 1 2.8s: Ran 5 tests in 2.648s |  | FAILED (failures=2)
- `test_fbx.py` — exit 1 2.5s: Ran 24 tests in 2.407s |  | FAILED (failures=5)
- `test_film.py` — exit 1 5.3s: Ran 2 tests in 5.187s |  | FAILED (failures=1)
- `test_first_guesses.py` — exit 1 1.9s: Ran 5 tests in 1.787s |  | FAILED (failures=2)
- `test_first_try.py` — exit 1 3.7s: Ran 21 tests in 3.580s |  | FAILED (failures=12)
- `test_formats.py` — exit 1 0.6s: Ran 11 tests in 0.483s |  | FAILED (failures=11)
- `test_fur.py` — exit 1 19.9s: Ran 12 tests in 19.849s |  | FAILED (failures=1)
- `test_inset.py` — exit 1 2.7s: Ran 7 tests in 2.610s |  | FAILED (failures=2, errors=1)
- `test_inspect_json.py` — exit 1 0.8s: Ran 5 tests in 0.735s |  | FAILED (failures=5)
- `test_material_colors.py` — exit 1 0.7s: Ran 4 tests in 0.642s |  | FAILED (failures=3)
- `test_merge.py` — exit 1 1.2s: FAILED (failures=6) | /tmp/tmp06efj5fk/b.glb: 6 parts in one mesh, atlas 64x64 | left on their own: p (boxed picture, unwrap() it), q (boxed picture, unwrap() it), r (boxed picture, unwrap() it), s (boxed picture, unwrap() it)
- `test_non_ascii.py` — exit 1 2.1s: Ran 9 tests in 2.017s |  | FAILED (failures=1)
- `test_obj_uv.py` — exit 1 22.6s: Ran 24 tests in 22.509s |  | FAILED (failures=7, errors=1)
- `test_output_format.py` — exit 1 1.1s: Ran 8 tests in 0.996s |  | FAILED (failures=8)
- `test_photo.py` — exit 1 12.6s: Ran 7 tests in 12.511s |  | FAILED (failures=1)
- `test_photo_maps.py` — exit 1 3.8s: Ran 14 tests in 3.701s |  | FAILED (failures=2)
- `test_pivot.py` — exit 1 0.7s: Ran 10 tests in 0.654s |  | FAILED (failures=10)
- `test_read.py` — exit 1 2.3s: Ran 15 tests in 2.211s |  | FAILED (failures=7, errors=1)
- `test_remesh.py` — exit 1 2.0s: Ran 8 tests in 1.936s |  | FAILED (failures=2, skipped=1)
- `test_rig.py` — exit 1 10.3s: Ran 21 tests in 10.217s |  | FAILED (failures=17, errors=4)
- `test_section.py` — exit 1 1.0s: Ran 9 tests in 0.886s |  | FAILED (failures=3)
- `test_sharp_rims.py` — exit 1 0.4s: Ran 5 tests in 0.297s |  | FAILED (failures=2, skipped=1)
- `test_sketch.py` — exit 1 18.0s: FAIL (([(4, 0), (1.8704694055762008, 2.3454944474040893), (-0.89008373582525735, 3.8997116487272945), (-0.90096886790241903, 0.43388373911755823), (-1.8019377358048383, -0.86776747823511602), (-0.44504186791262917, -1.9498558243636472), (2.4939592074349335, -3.1273259298721197)]) | cut2d([(4, 0), (1
- `test_step.py` — exit 1 1.5s: Ran 6 tests in 1.406s |  | FAILED (failures=1)
- `test_unwrap.py` — exit 1 8.5s: Ran 28 tests in 8.440s |  | FAILED (failures=1)
- `test_version_help.py` — exit 1 0.6s: Ran 7 tests in 0.526s |  | FAILED (failures=7, errors=1)
- `test_weather.py` — exit 1 10.3s: Ran 11 tests in 10.154s |  | FAILED (failures=3)

## SKIP tests (4)

- `test_cad_inspect.py` — env: needs OCP (OpenCascade) + tools/bob_cad.py, neither present
- `test_fuzz_retry.py` — env: imports upstream bench/fuzz.py harness, not imported
- `test_live.py` — feature: tools/live live-preview not copied yet
- `test_walk.py` — feature: tools/metal not copied yet

## SAME tests (13)

test_check_glb.py, test_contact.py, test_dense_cuts.py, test_empty_glb.py, test_flush_cut.py, test_gear_bore.py, test_glb_instances.py, test_glb_material_dedupe.py, test_shaders.py, test_shell_points.py, test_stick.py, test_vertex_colors.py, test_visibility.py

## SAME cases (141)

00_identical_boxes.pipe, 01_identical_cyl_chain.pipe, 02_touch_face.pipe, 03_touch_edge.pipe, 04_touch_vertex.pipe, 05_inside.pipe, 06_inside_tangent.pipe, 07_coplanar_tops.pipe, 08_sliver_1e-6.pipe, 09_cone_apex_on_face.pipe, 100_deform_curve.pipe, 101_load_missing.pipe, 103_gear_three_teeth.pipe, 104_gear_fraction_teeth.pipe, 105_gear_bore_too_big.pipe, 106_gear_pressure_angle.pipe, 108_thread_bad_radii.pipe, 109_thread_short.pipe, 10_coaxial_cyl_segs.pipe, 110_thread_fraction_segs.pipe, 112_shell_slanted_open.pipe, 115_mat_faces_warns.pipe, 116_bevel_batch_turned.pipe, 117_inst_then_mat.pipe, 118_realism_options.pipe, 119_bevel_horizontal.pipe, 11_cyl_half_seg_rot.pipe, 11_sliver_union_1e-3.pipe, 120_bevel_bad_selector.pipe, 121_bevel_bad_edges_type.pipe, 122_loft_repeated_point.pipe, 123_tube_u_turn.pipe, 124_bevel_plate_holes.pipe, 125_bevel_sharp_cylinder.pipe, 129_bevel_revolve.pipe, 12_tiny_scale.pipe, 135_join.pipe, 136_join_bad.pipe, 13_large_scale.pipe, 140_add_shell_crash.pipe, 141_bevel_cut_rot_crash.pipe, 142_bevel_mirror_crash.pipe, 143_cut_shell_crash.pipe, 144_add_shell_watertight.pipe, 145_mirror_radial_shell_watertight.pipe, 146_coaxial_cut_watertight.pipe, 147_bisect.pipe, 148_bisect_zero_normal.pipe, 149_bisect_tangent.pipe, 14_bevel_cyl12_rot.pipe, 150_sharp_wavy_prism.pipe, 151_many_craters.pipe, 152_small_prism_hole.pipe, 153_thin_prism_rim.pipe, 155_short_fill.pipe, 156_remesh.pipe, 157_remesh_negative.pipe, 158_remesh_empty.pipe, 159_bevel_scale.pipe, 15_bevel_array_rim.pipe, 160_sharp_prism_rims.pipe, 161_bevel_tilted_scale.pipe, 162_text3d_turkish.pipe, 163_nurbs_weight_count.pipe, 164_nurbs_zero_weight.pipe, 165_inset_collapse.pipe, 165_nurbs_one_point.pipe, 166_inset_depth.pipe, 167_inset_selector.pipe, 16_sphere_rings2.pipe, 170_sharp_any_direction.pipe, 171_sharp_plate_holes.pipe, 172_cut_hole_grid.pipe, 173_bisect_thin_slices.pipe, 173_sliver_union_1e-3_translated.pipe, 175_holes_in_line.pipe, 176_shell_radial_closed.pipe, 177_shell_self_crossing.pipe, 178_cut_flush_ring.pipe, 179_loft_overlap.pipe, 17_mirror_diamond_edge.pipe, 18_cone_array_vertex.pipe, 19_shell_then_cut.pipe, 20_nested_comprehension.pipe, 22_counts_out_of_range.pipe, 25_mm_scale_weld.pipe, 26_bevel_slanted_vertical.pipe, 27_bevel_concave_untouched.pipe, 28_radial_axis_x.pipe, 29_extrude2d_reversed_z.pipe, 30_bevel_width_clamp.pipe, 32_hdri_huge_header.pipe, 33_far_from_origin.pipe, 34_render_huge_size.pipe, 35_shader_far_scale.pipe, 36_tjunction_spike.pipe, 38_missing_texture.pipe, 39_anim_zero_frames.pipe, 40_anim_negative_frames.pipe, 41_anim_huge_frames.pipe, 42_anim_y4m_length.pipe, 43_revolve_smooth_normals.pipe, 49_quarter_turn_exact.pipe, 50_near_miss_warns.pipe, 51_near_miss_quiet.pipe, 52_bevel_intersect_rot.pipe, 53_intersect_bevel_sphere.pipe, 56_shell_thin_face_union.pipe, 57_bevel_fill_slit_translate.pipe, 60_sweep_loft_booleans.pipe, 61_mirrored_bent_tube.pipe, 62_complex_office_chair.pipe, 63_complex_acoustic_guitar.pipe, 64_complex_teapot.pipe, 65_complex_gear_train.pipe, 66_complex_bicycle.pipe, 67_complex_table_lamp.pipe, 68_complex_sneaker.pipe, 69_complex_v8_engine.pipe, 73_bevel_star_prism.pipe, 74_bevel_star_all.pipe, 75_unknown_kwarg.pipe, 77_revolve_bowtie.pipe, 80_bad_axis.pipe, 82_discarded_part.pipe, 83_default_uses_param.pipe, 84_json_control_chars.pipe, 85_bare_words_loft_segs.pipe, 86_issue34_bevel_vertical_box.pipe, 87_issue34_cut_cyl.pipe, 88_inst.pipe, 91_deform_bad_mode.pipe, 92_text3d.pipe, 93_text3d_bad_char.pipe, 94_bevel_all_prism.pipe, 96_revolve_crossing.pipe, 98_bevel_holes.pipe, 99_bevel_rim_wide.pipe, edge_cells.pipe, grid_order.pipe, spaced_tools.pipe
