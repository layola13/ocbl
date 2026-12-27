(* Clay head contour calibration.
   Reference: user-supplied photo, right woman front face
   (workspace/user/files/1000042176_13_s7u5.png), proportions
   read manually into a front half-width profile; side profile
   is standard head proportions (no side photo supplied).
   The sculpt recipe below mirrors examples/clay_head.pipe
   (one side + mirror=x there; both sides applied here) with
   brush parameters p fitted by Calibrate.fit_parameters
   (Nelder-Mead) against front+side silhouette IoU/chamfer.
   p = [| cranium_rx; cranium_rz; jaw_sub_x; cheek_x;
          chin_z; neck_r; ear_x |]
   Build: ocamlopt -o /tmp/clay_head_calibrate \
     src/calibrate.ml src/sculpt.ml bench/clay_head_calibrate.ml *)

open Sculpt

(* ---- reference profiles (manual, from the photo) ----
   Front: (z, half-width).  Oval face, hair pulled back:
   forehead narrower than cheekbones, jaw tapers to a
   rounded chin, slender neck. *)
let front_profile =
  [ (0.62, 0.02); (0.58, 0.24); (0.48, 0.37); (0.34, 0.415);
    (0.18, 0.44); (0.02, 0.46); (-0.14, 0.455); (-0.30, 0.425);
    (-0.44, 0.365); (-0.56, 0.285); (-0.65, 0.175);
    (-0.70, 0.10); (-0.74, 0.185); (-1.02, 0.205) ]

(* Side: (z, front_y, back_y), face toward -y. *)
let side_profile =
  [ (0.62, -0.10, 0.18); (0.52, -0.36, 0.40); (0.36, -0.44, 0.47);
    (0.16, -0.47, 0.48); (0.02, -0.50, 0.47); (-0.16, -0.63, 0.45);
    (-0.26, -0.52, 0.43); (-0.40, -0.56, 0.40); (-0.52, -0.50, 0.36);
    (-0.66, -0.46, 0.30); (-0.76, -0.24, 0.26); (-1.02, -0.22, 0.27) ]

let interp prof z =
  let rec go = function
    | [] -> 0.
    | [ (_, v) ] -> v
    | (z1, v1) :: ((z2, v2) :: _ as rest) ->
      if z <= z1 && z >= z2 then
        if z1 = z2 then v1
        else v1 +. (v2 -. v1) *. (z1 -. z) /. (z1 -. z2)
      else go rest in
  match prof with
  | (z0, _) :: _ when z > z0 -> 0.
  | _ -> go prof

let interp_side z =
  let front = List.map (fun (z, f, _) -> (z, f)) side_profile in
  let back = List.map (fun (z, _, b) -> (z, b)) side_profile in
  (interp front z, interp back z)

let w = 130 and h = 180
let front_bounds = (-0.65, -1.10, 0.65, 0.70)
let side_bounds = (-0.75, -1.10, 0.65, 0.70)

let mask_of_profile bounds inside =
  let (u0, v0, u1, v1) = bounds in
  let m = Calibrate.mask_make w h in
  for y = 0 to h - 1 do
    for x = 0 to w - 1 do
      (* invert project_ortho_bounds mapping approx: margin 6 *)
      let scale = min ((float_of_int w -. 12.) /. (u1 -. u0))
                      ((float_of_int h -. 12.) /. (v1 -. v0)) in
      let ou = (float_of_int w -. (u1 -. u0) *. scale) /. 2. in
      let ov = (float_of_int h -. (v1 -. v0) *. scale) /. 2. in
      let u = u0 +. (float_of_int x +. 0.5 -. ou) /. scale in
      let v = v0 +. (float_of_int h -. (float_of_int y +. 0.5)
                     -. ov) /. scale in
      m.Calibrate.px.(y * w + x) <- inside u v
    done
  done;
  m

let ref_front = mask_of_profile front_bounds
  (fun x z -> z <= 0.62 && z >= -1.02
              && abs_float x <= interp front_profile z)
let ref_side = mask_of_profile side_bounds
  (fun y z -> z <= 0.62 && z >= -1.02 &&
              (let (f, b) = interp_side z in y >= f && y <= b))

(* ---- parametric sculpt (mirror: both sides) ---- *)
let sculpt_with p =
  let rx = p.(0) and rz = p.(1) and jaw = p.(2)
  and cheek = p.(3) and chin_z = p.(4) and neck = p.(5)
  and ear = p.(6) in
  let f = make ~nx:27 ~ny:31 ~nz:37
      ~origin:(-0.65, -0.78, -1.12) ~cell:0.05 in
  init_sdf f (sdf_ellipsoid (0., 0., -0.10) (rx, 0.51, rz));
  let both brush ~x ~y ~z ~radius ~strength =
    apply_brush f brush ~centre:(x, y, z) ~radius ~strength;
    apply_brush f brush ~centre:(-.x, y, z) ~radius ~strength in
  let both_stroke brush ~a:(ax, ay, az) ~b:(bx, by, bz)
      ~radius ~strength =
    apply_stroke f brush ~a:(ax, ay, az) ~b:(bx, by, bz)
      ~radius ~strength;
    apply_stroke f brush ~a:(-.ax, ay, az) ~b:(-.bx, by, bz)
      ~radius ~strength in
  both (Subtract 0.12) ~x:0.40 ~y:0. ~z:(-0.80) ~radius:0.38 ~strength:1.0;
  apply_brush f (Subtract 0.10) ~centre:(0., -0.40, -0.74)
    ~radius:0.30 ~strength:1.0;
  apply_brush f (Subtract 0.10) ~centre:(0., 0.44, -0.80)
    ~radius:0.36 ~strength:1.0;
  both (Subtract 0.10) ~x:jaw ~y:(-0.02) ~z:(-0.40)
    ~radius:0.34 ~strength:1.0;
  both (Subtract 0.12) ~x:0.48 ~y:(-0.06) ~z:0.20
    ~radius:0.30 ~strength:0.7;
  apply_brush f (Add 0.10) ~centre:(0., -0.42, 0.30)
    ~radius:0.30 ~strength:0.6;
  both (Add 0.08) ~x:cheek ~y:(-0.36) ~z:(-0.10)
    ~radius:0.17 ~strength:0.95;
  both (Subtract 0.07) ~x:0.29 ~y:(-0.40) ~z:(-0.31)
    ~radius:0.15 ~strength:0.6;
  both_stroke (Pinch 0.75) ~a:(0.34, -0.18, -0.34)
    ~b:(0.16, -0.38, -0.58) ~radius:0.15 ~strength:0.75;
  both (Subtract 0.07) ~x:0.36 ~y:(-0.12) ~z:(-0.62)
    ~radius:0.26 ~strength:1.0;
  both_stroke (Add 0.07) ~a:(0.30, -0.30, -0.45)
    ~b:(0.12, -0.42, chin_z) ~radius:0.13 ~strength:0.9;
  apply_stroke f (Add 0.10) ~a:(0., 0.02, -0.55)
    ~b:(0., 0.02, -0.98) ~radius:neck ~strength:1.0;
  (* nose + lips: side silhouette *)
  apply_stroke f (Add 0.05) ~a:(0., -0.50, 0.08)
    ~b:(0., -0.57, -0.10) ~radius:0.10 ~strength:1.0;
  apply_brush f (Add 0.05) ~centre:(0., -0.60, -0.15)
    ~radius:0.14 ~strength:1.0;
  apply_stroke f (Add 0.04) ~a:(-0.13, -0.52, -0.37)
    ~b:(0.13, -0.52, -0.37) ~radius:0.10 ~strength:1.0;
  apply_brush f (Add 0.07) ~centre:(0., -0.48, chin_z)
    ~radius:0.14 ~strength:1.0;
  both (Add 0.06) ~x:ear ~y:0.03 ~z:(-0.04)
    ~radius:0.12 ~strength:1.0;
  carve_facet f ~point:(0., 0., -1.02) ~normal:(0., 0., -1.) ();
  f

let metrics p =
  let tris = extract_mesh (sculpt_with p) in
  let cf = Calibrate.project_ortho_bounds ~view:Calibrate.Front
      ~w ~h ~margin:6 ~bounds:front_bounds tris in
  let cs = Calibrate.project_ortho_bounds ~view:Calibrate.Side
      ~w ~h ~margin:6 ~bounds:side_bounds tris in
  (Calibrate.contour_metrics ~reference:ref_front ~candidate:cf,
   Calibrate.contour_metrics ~reference:ref_side ~candidate:cs,
   Array.length tris / 9)

let objective p =
  let (mf, ms, _) = metrics p in
  Calibrate.score_of_metrics ~w ~h mf
  +. Calibrate.score_of_metrics ~w ~h ms

let () =
  let p0 = [| 0.475; 0.675; 0.44; 0.33; -0.60; 0.28; 0.42 |] in
  let (mf0, ms0, _) = metrics p0 in
  Printf.printf
    "before: front iou=%.4f chamfer=%.2fpx  side iou=%.4f chamfer=%.2fpx score=%.4f\n%!"
    mf0.Calibrate.iou mf0.Calibrate.chamfer_px
    ms0.Calibrate.iou ms0.Calibrate.chamfer_px (objective p0);
  let fit = Calibrate.fit_parameters ~objective ~params:p0
      ~step:[| 0.03; 0.04; 0.04; 0.04; 0.04; 0.03; 0.03 |]
      ~lo:[| 0.42; 0.58; 0.36; 0.26; -0.68; 0.20; 0.38 |]
      ~hi:[| 0.52; 0.70; 0.50; 0.40; -0.54; 0.30; 0.50 |]
      ~max_evals:160 () in
  let p = fit.Calibrate.params in
  let (mf, ms, ntris) = metrics p in
  Printf.printf
    "after:  front iou=%.4f chamfer=%.2fpx haus=%.1f  side iou=%.4f chamfer=%.2fpx haus=%.1f score=%.4f evals=%d tris=%d\n%!"
    mf.Calibrate.iou mf.Calibrate.chamfer_px
    mf.Calibrate.hausdorff_px
    ms.Calibrate.iou ms.Calibrate.chamfer_px
    ms.Calibrate.hausdorff_px fit.Calibrate.score
    fit.Calibrate.evaluations ntris;
  Printf.printf
    "params: cranium_rx=%.3f cranium_rz=%.3f jaw_sub_x=%.3f cheek_x=%.3f chin_z=%.3f neck_r=%.3f ear_x=%.3f\n%!"
    p.(0) p.(1) p.(2) p.(3) p.(4) p.(5) p.(6);
  if mf.Calibrate.iou <= mf0.Calibrate.iou then begin
    Printf.printf "FAIL front IoU did not improve\n%!"; exit 1
  end;
  Printf.printf "ALL PASS\n%!"
