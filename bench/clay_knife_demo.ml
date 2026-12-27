(* Clay + knife demo: one shoe, both modelling modes.
   1. Clay: start from a block, sculpt with brush strokes
      (add / subtract / smooth / pinch-crease), and let the
      calibration loop (Calibrate.fit_parameters, Nelder-Mead
      over brush parameters) drive the contour error against
      front+top reference silhouettes down automatically.
   2. Knife: on the same sculpted object, subtractive
      carving -- knife V-groove, gouge U-channel, chisel
      flat cut, facet plane -- sharp edges, flat facets.
   Writes a shaded check image (reference | sculpted |
   carved) as PPM.  Build:
   ocamlopt -o /tmp/clay_knife_demo src/calibrate.ml \
     src/sculpt.ml bench/clay_knife_demo.ml
   Run from the plugin root (image lands in bench/shots/). *)

open Sculpt

let reference_sdf p =
  smin 0.10
    (smin 0.10
       (sdf_ellipsoid (0.55, 0., 0.38) (0.72, 0.50, 0.38) p)
       (sdf_ellipsoid (-0.75, 0., 0.55) (0.45, 0.48, 0.55) p))
    (sdf_box (0., 0., 0.16) (1.15, 0.52, 0.16) p)

let mk_field sdf =
  let f = make ~nx:60 ~ny:40 ~nz:34
      ~origin:(-1.44, -0.96, -0.24) ~cell:0.048 in
  init_sdf f sdf; f

(* sculpt recipe, parameterised for the calibration loop:
   p = [| toe_x; toe_r; scoop_z; heel_r |] *)
let sculpt_with p =
  let f = mk_field (fun q ->
    sdf_box (0., 0., 0.20) (1.08, 0.5, 0.20) q) in
  apply_stroke f (Add 0.15) ~a:(-0.2, 0., 0.45)
    ~b:(p.(0), 0., 0.42) ~radius:p.(1) ~strength:0.9;
  apply_brush f (Add 0.12) ~centre:(-0.8, 0., 0.55)
    ~radius:p.(3) ~strength:0.9;
  apply_brush f (Subtract 0.10) ~centre:(-0.1, 0., p.(2))
    ~radius:0.8 ~strength:0.9;
  apply_brush f (Subtract 0.08) ~centre:(1.30, 0., 0.90)
    ~radius:0.55 ~strength:0.85;
  apply_brush f (Subtract 0.08) ~centre:(-1.25, 0., 1.0)
    ~radius:0.5 ~strength:0.8;
  apply_brush f (Subtract 0.10) ~centre:(0.1, 0.92, 0.4)
    ~radius:0.6 ~strength:0.7;
  apply_brush f (Subtract 0.10) ~centre:(0.1, -0.92, 0.4)
    ~radius:0.6 ~strength:0.7;
  carve_crease f ~a:(0.15, -0.5, 0.62) ~b:(0.15, 0.5, 0.62)
    ~width:0.18 ~strength:0.5;
  apply_stroke f (Smooth 0.6) ~a:(-0.7, 0., 0.5)
    ~b:(0.7, 0., 0.45) ~radius:0.9 ~strength:0.5;
  f

let w = 160 and h = 112
let views =
  [ (Calibrate.Front, (-1.45, -0.25, 1.45, 1.25));
    (Calibrate.Top, (-1.45, -0.95, 1.45, 0.95)) ]
let ref_masks =
  let tris = extract_mesh (mk_field reference_sdf) in
  List.map (fun (view, bounds) ->
    Calibrate.project_ortho_bounds ~view ~w ~h ~margin:6
      ~bounds tris) views

let score_tris tris =
  List.fold_left2 (fun acc (view, bounds) reference ->
    let cand = Calibrate.project_ortho_bounds ~view ~w ~h
        ~margin:6 ~bounds tris in
    let mt = Calibrate.contour_metrics ~reference ~candidate:cand in
    acc +. Calibrate.score_of_metrics ~w ~h mt)
    0. views ref_masks

let metrics_front tris =
  let (view, bounds) = List.hd views in
  Calibrate.contour_metrics ~reference:(List.hd ref_masks)
    ~candidate:(Calibrate.project_ortho_bounds ~view ~w ~h
                  ~margin:6 ~bounds tris)

(* ---- shaded check image: painter raster, 3 panels ---- *)
let render_panels path panels =
  let pw = 320 and ph = 240 in
  let img = Bytes.make (pw * 3 * ph * 3) '\232' in
  let right = vnorm (1., -0.45, 0.) in
  let up = (0., 0., 1.) in
  let view_dir = vnorm (vcross right up) in
  List.iteri (fun panel (tris, (br, bg, bb)) ->
    let n = Array.length tris / 9 in
    let order = Array.init n (fun i -> i) in
    let depth i =
      let cx = (tris.(i*9) +. tris.(i*9+3) +. tris.(i*9+6)) /. 3.
      and cy = (tris.(i*9+1) +. tris.(i*9+4) +. tris.(i*9+7)) /. 3.
      and cz = (tris.(i*9+2) +. tris.(i*9+5) +. tris.(i*9+8)) /. 3. in
      vdot (cx, cy, cz) view_dir in
    Array.sort (fun a b -> compare (depth a) (depth b)) order;
    let scale = 105. in
    let proj (x, y, z) =
      (float_of_int (panel * pw + pw / 2)
       +. vdot (x, y, z) right *. scale,
       float_of_int (ph - 45) -. z *. scale) in
    Array.iter (fun i ->
      let a = (tris.(i*9), tris.(i*9+1), tris.(i*9+2)) in
      let b = (tris.(i*9+3), tris.(i*9+4), tris.(i*9+5)) in
      let c = (tris.(i*9+6), tris.(i*9+7), tris.(i*9+8)) in
      let nrm = vnorm (vcross (vsub b a) (vsub c a)) in
      let light = vnorm (-0.4, -0.6, 0.8) in
      let shade = 0.35 +. 0.65 *. max 0. (vdot nrm light) in
      let (x0, y0) = proj a and (x1, y1) = proj b
      and (x2, y2) = proj c in
      let area = (x1 -. x0) *. (y2 -. y0)
                 -. (x2 -. x0) *. (y1 -. y0) in
      if abs_float area > 1e-9 then begin
        let bx0 = max (panel * pw)
            (int_of_float (floor (min x0 (min x1 x2)))) in
        let bx1 = min ((panel + 1) * pw - 1)
            (int_of_float (ceil (max x0 (max x1 x2)))) in
        let by0 = max 0 (int_of_float (floor (min y0 (min y1 y2)))) in
        let by1 = min (ph - 1)
            (int_of_float (ceil (max y0 (max y1 y2)))) in
        for y = by0 to by1 do
          for x = bx0 to bx1 do
            let fx = float_of_int x +. 0.5
            and fy = float_of_int y +. 0.5 in
            let w0 = ((x1 -. fx) *. (y2 -. fy)
                      -. (x2 -. fx) *. (y1 -. fy)) /. area in
            let w1 = ((x2 -. fx) *. (y0 -. fy)
                      -. (x0 -. fx) *. (y2 -. fy)) /. area in
            let w2 = 1. -. w0 -. w1 in
            if w0 >= 0. && w1 >= 0. && w2 >= 0. then begin
              let o = (y * pw * 3 + x) * 3 in
              Bytes.set img o
                (Char.chr (int_of_float (br *. shade)));
              Bytes.set img (o + 1)
                (Char.chr (int_of_float (bg *. shade)));
              Bytes.set img (o + 2)
                (Char.chr (int_of_float (bb *. shade)))
            end
          done
        done
      end) order) panels;
  let oc = open_out_bin path in
  Printf.fprintf oc "P6\n%d %d\n255\n" (pw * 3) ph;
  output_bytes oc img;
  close_out oc

let () =
  let t0 = Sys.time () in
  let p0 = [| 0.20; 0.45; 1.25; 0.35 |] in
  let tris0 = extract_mesh (sculpt_with p0) in
  let m0 = metrics_front tris0 in
  Printf.printf
    "clay start:   front iou=%.4f chamfer=%.2fpx score=%.4f\n%!"
    m0.Calibrate.iou m0.Calibrate.chamfer_px (score_tris tris0);
  (* calibration loop: adjust brush parameters to the
     reference contours, no hand tuning *)
  let objective p = score_tris (extract_mesh (sculpt_with p)) in
  let fit = Calibrate.fit_parameters ~objective ~params:p0
      ~step:[| 0.15; 0.10; 0.15; 0.10 |]
      ~lo:[| -0.2; 0.30; 0.70; 0.25 |]
      ~hi:[| 0.95; 0.85; 1.45; 0.70 |]
      ~max_evals:90 () in
  let p = fit.Calibrate.params in
  Printf.printf
    "calibrated:   toe_x=%.3f toe_r=%.3f scoop_z=%.3f heel_r=%.3f evals=%d score=%.4f\n%!"
    p.(0) p.(1) p.(2) p.(3) fit.Calibrate.evaluations
    fit.Calibrate.score;
  let f = sculpt_with p in
  let tris1 = extract_mesh f in
  let m1 = metrics_front tris1 in
  let vol1 = mesh_volume tris1 in
  Printf.printf
    "clay sculpt:  front iou=%.4f chamfer=%.2fpx hausdorff=%.1fpx tris=%d vol=%.3f\n%!"
    m1.Calibrate.iou m1.Calibrate.chamfer_px
    m1.Calibrate.hausdorff_px (Array.length tris1 / 9) vol1;
  if not (m1.Calibrate.iou > m0.Calibrate.iou +. 0.05
          && m1.Calibrate.chamfer_px < m0.Calibrate.chamfer_px)
  then begin
    Printf.printf "FAIL calibration did not improve contour\n%!";
    exit 1
  end;
  (* knife carving on the same object *)
  carve_knife f ~a:(-1.0, -0.52, 0.18) ~b:(1.05, -0.52, 0.18)
    ~normal:(0., -1., 0.) ~width:0.09 ~depth:0.09 ();
  carve_gouge f ~a:(-0.6, 0., 0.80) ~b:(0.5, 0., 0.74)
    ~normal:(0., 0., 1.) ~radius:0.18 ~depth:0.10 ();
  carve_chisel f ~point:(-1.12, 0., 0.55) ~normal:(-1., 0., 0.)
    ~dir:(0., 0., 1.) ~width:0.5 ~length:0.7 ~depth:0.12 ();
  carve_facet f ~point:(0.85, 0., 0.78)
    ~normal:(0.4, 0., 1.) ~radius:0.45 ();
  let tris2 = extract_mesh f in
  let vol2 = mesh_volume tris2 in
  let groove = sample f (0., -0.52, 0.18) in
  let chisel_floor = sample f (-1.0, 0., 0.55) in
  Printf.printf
    "knife carved: tris=%d vol=%.3f (%.1f%% removed) groove_sample=%.3f chisel_floor_sample=%.3f\n%!"
    (Array.length tris2 / 9) vol2
    ((vol1 -. vol2) /. vol1 *. 100.) groove chisel_floor;
  if not (vol2 < vol1 && groove > 0.01
          && abs_float chisel_floor < f.cell *. 1.5)
  then begin
    Printf.printf "FAIL carving semantics\n%!"; exit 1
  end;
  (* voxelise round-trip: mesh -> clay field -> mesh *)
  let f3 = field_of_tris tris2 ~cell:0.048 ~pad:0.12 () in
  let vol3 = mesh_volume (extract_mesh f3) in
  Printf.printf "voxelise round-trip: vol=%.3f (carved %.3f)\n%!"
    vol3 vol2;
  if abs_float (vol3 -. vol2) > 0.08 *. vol2 then begin
    Printf.printf "FAIL voxelise round-trip volume\n%!"; exit 1
  end;
  let ref_tris = extract_mesh (mk_field reference_sdf) in
  render_panels "bench/shots/clay_knife_check.ppm"
    [ (ref_tris, (150., 150., 160.));
      (tris1, (200., 140., 90.));
      (tris2, (90., 140., 200.)) ];
  Printf.printf
    "check image: bench/shots/clay_knife_check.ppm (reference|sculpted|carved) in %.1fs\nALL PASS\n%!"
    (Sys.time () -. t0)
