(* Clay sculpt demo: shoe toe sculpted with SDF brushes,
   scored against a reference contour (analytic toe profile)
   with Calibrate metrics.  Build:
   ocamlopt -o /tmp/sculpt_demo src/calibrate.ml src/sculpt.ml \
     bench/sculpt_demo.ml *)

let () =
  let open Sculpt in
  (* reference toe: ellipsoid cap + sole box, analytic SDF *)
  let reference_sdf p =
    smin 0.12
      (sdf_sphere (0.55, 0., 0.42) 0.62 p)
      (sdf_box (0., 0., 0.16) (1.15, 0.52, 0.16) p) in
  let mk_field sdf =
    let f = make ~nx:72 ~ny:48 ~nz:48
        ~origin:(-1.45, -0.95, -0.25) ~cell:0.04 in
    init_sdf f sdf; f in
  let w = 180 and h = 120 in
  let ref_mask =
    Calibrate.project_ortho ~view:Calibrate.Side ~w ~h ~margin:8
      (extract_mesh (mk_field reference_sdf)) in
  let score f =
    let tris = extract_mesh f in
    let cand = Calibrate.project_ortho ~view:Calibrate.Side
        ~w ~h ~margin:8 tris in
    (tris, Calibrate.contour_metrics ~reference:ref_mask
             ~candidate:cand) in
  (* start from a plain clay block *)
  let f = mk_field (fun p ->
    sdf_box (0., 0., 0.35) (1.05, 0.5, 0.35) p) in
  let (tris0, m0) = score f in
  Printf.printf
    "clay block: tris=%d vol=%.3f iou=%.4f chamfer=%.2fpx\n%!"
    (Array.length tris0 / 9) (mesh_volume tris0)
    m0.Calibrate.iou m0.Calibrate.chamfer_px;
  (* sculpt: add toe cap, subtract top scoop, pinch crease,
     smooth overall -- a few brush strokes, as in clay mode *)
  for _ = 1 to 3 do
    apply_brush f (Add 0.15) ~centre:(0.55, 0., 0.42)
      ~radius:0.72 ~strength:0.9
  done;
  apply_brush f (Subtract 0.1) ~centre:(-0.75, 0., 0.95)
    ~radius:0.85 ~strength:0.9;
  apply_brush f (Subtract 0.08) ~centre:(1.25, 0., 0.95)
    ~radius:0.6 ~strength:0.8;
  apply_brush f (Pinch 0.5) ~centre:(0.15, 0., 0.62)
    ~radius:0.45 ~strength:0.5;
  for _ = 1 to 2 do
    apply_brush f (Smooth 0.6) ~centre:(0.2, 0., 0.45)
      ~radius:1.3 ~strength:0.6
  done;
  let (tris1, m1) = score f in
  Printf.printf
    "sculpted toe: tris=%d vol=%.3f iou=%.4f chamfer=%.2fpx hausdorff=%.1fpx\n%!"
    (Array.length tris1 / 9) (mesh_volume tris1)
    m1.Calibrate.iou m1.Calibrate.chamfer_px
    m1.Calibrate.hausdorff_px;
  if not (m1.Calibrate.iou > m0.Calibrate.iou +. 0.05
          && m1.Calibrate.chamfer_px < m0.Calibrate.chamfer_px)
  then begin Printf.printf "FAIL sculpt did not improve contour\n%!";
    exit 1 end;
  (* brush semantics: subtract carves, add grows *)
  let g = mk_field (fun p -> sdf_sphere (0., 0., 0.4) 0.6 p) in
  let v0 = mesh_volume (extract_mesh g) in
  apply_brush g (Subtract 0.05) ~centre:(0., 0., 0.4)
    ~radius:0.45 ~strength:1.0;
  let v1 = mesh_volume (extract_mesh g) in
  apply_brush g (Add 0.1) ~centre:(0.8, 0., 0.4)
    ~radius:0.5 ~strength:1.0;
  let v2 = mesh_volume (extract_mesh g) in
  Printf.printf "brush volumes: %.3f -> subtract %.3f -> add %.3f\n%!"
    v0 v1 v2;
  if not (v1 < v0 && v2 > v1) then begin
    Printf.printf "FAIL brush volume semantics\n%!"; exit 1
  end;
  Printf.printf "ALL PASS\n%!"
