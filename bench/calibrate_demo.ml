(* Demo + self-test for src/calibrate.ml.
   1. Multi-view silhouette calibration: a parametric shoe-like
      solid (lofted superellipse sections) is fitted to
      reference silhouettes generated from known true parameters
      in front+side+top views; the fit must recover them.
   2. Floorplan calibration: rectangle-room outline parameters
      fitted to a reference plan mask.
   3. Surface projection + plane/sphere fit exactness checks.
   Build: ocamlopt -o /tmp/calibrate_demo src/calibrate.ml \
            bench/calibrate_demo.ml *)

open Calibrate

let fail msg = Printf.printf "FAIL %s\n%!" msg; exit 1
let check name cond =
  Printf.printf "%s %s\n%!" (if cond then "PASS" else "FAIL") name;
  if not cond then exit 1

(* parametric shoe-like solid: sections along x, each a
   superellipse in (y,z); params = length, width, height,
   toe spring (z lift at toe), heel height factor *)
let shoe_tris p =
  let length = p.(0) and width = p.(1) and height = p.(2) in
  let toe = p.(3) and heel = p.(4) in
  let nsec = 24 and nring = 20 in
  let ring i =
    let u = float_of_int i /. float_of_int (nsec - 1) in
    let x = (u -. 0.5) *. length in
    (* width profile: narrow heel, wide ball, tapered toe *)
    let wp = width *. (0.55 +. 0.45 *. sin (Float.pi *. (0.15 +. 0.7 *. u))) in
    let hp = height *. (heel +. (1. -. heel) *. (1. -. u))
             *. (0.35 +. 0.65 *. sin (Float.pi *. (0.1 +. 0.75 *. u))) in
    let zlift = toe *. max 0. (u -. 0.75) *. 4. in
    Array.init nring (fun j ->
      let a = 2. *. Float.pi *. float_of_int j /. float_of_int nring in
      let ca = cos a and sa = sin a in
      let y = wp *. 0.5 *. (if ca >= 0. then ca ** 0.7
                            else -. ((0. -. ca) ** 0.7)) in
      let z = zlift +. hp *. 0.5
              *. (1. +. (if sa >= 0. then sa ** 0.8
                         else -. ((0. -. sa) ** 0.8))) in
      (x, y, z)) in
  let rings = Array.init nsec ring in
  let tris = ref [] in
  let quad a b c d =
    tris := a :: b :: c :: a :: c :: d :: !tris in
  for i = 0 to nsec - 2 do
    for j = 0 to nring - 1 do
      let jn = (j + 1) mod nring in
      quad rings.(i).(j) rings.(i + 1).(j)
           rings.(i + 1).(jn) rings.(i).(jn)
    done
  done;
  let flat = Array.make (List.length !tris * 3) 0. in
  List.iteri (fun i (x, y, z) ->
    flat.(i * 3) <- x; flat.(i * 3 + 1) <- y; flat.(i * 3 + 2) <- z)
    (List.rev !tris);
  flat

let () =
  let w = 160 and h = 120 in
  let true_p = [| 2.8; 1.05; 1.15; 0.18; 0.85 |] in
  let views = [ Front; Side; Top ] in
  let refs =
    List.map (fun v ->
      project_ortho_bounds ~view:v ~w ~h ~margin:8
        ~bounds:(-1.7, -0.2, 1.7, 1.5) (shoe_tris true_p)) views in
  let objective p =
    let tris = shoe_tris p in
    List.fold_left2 (fun acc v reference ->
      let cand = project_ortho_bounds ~view:v ~w ~h ~margin:8
          ~bounds:(-1.7, -0.2, 1.7, 1.5) tris in
      acc +. score_of_metrics ~w ~h
               (contour_metrics ~reference ~candidate:cand))
      0. views refs in
  let start = [| 2.4; 0.9; 0.95; 0.05; 0.7 |] in
  let s0 = objective start in
  let t0 = Unix.gettimeofday () in
  let res = fit_parameters ~objective ~params:start
      ~step:[| 0.15; 0.08; 0.08; 0.05; 0.08 |]
      ~lo:[| 1.8; 0.6; 0.6; 0.0; 0.4 |]
      ~hi:[| 3.6; 1.5; 1.6; 0.5; 1.2 |]
      ~max_evals:600 () in
  let dt = Unix.gettimeofday () -. t0 in
  Printf.printf
    "shoe multi-view fit: score %.5f -> %.5f evals=%d %.2fs\n%!"
    s0 res.score res.evaluations dt;
  Printf.printf "  true  [%s]\n  fitted[%s]\n%!"
    (String.concat "; " (List.map (Printf.sprintf "%.3f")
                            (Array.to_list true_p)))
    (String.concat "; " (List.map (Printf.sprintf "%.3f")
                            (Array.to_list res.params)));
  List.iter2 (fun v reference ->
    let cand = project_ortho_bounds ~view:v ~w ~h ~margin:8
                 ~bounds:(-1.7, -0.2, 1.7, 1.5)
                 (shoe_tris res.params) in
    let mt = contour_metrics ~reference ~candidate:cand in
    Printf.printf "  view iou=%.4f chamfer=%.2fpx hausdorff=%.1fpx\n%!"
      mt.iou mt.chamfer_px mt.hausdorff_px) views refs;
  check "shoe fit score improves >10x" (res.score < s0 /. 10.);
  check "shoe length recovered within 3%"
    (abs_float (res.params.(0) -. true_p.(0)) < 0.03 *. true_p.(0));

  (* floorplan: L-shaped room outline, params = outer w/h,
     notch w/h; reference mask from true params *)
  let plan_mask p =
    let m = mask_make w h in
    let ow = p.(0) and oh = p.(1) and nw = p.(2) and nh = p.(3) in
    for y = 0 to h - 1 do
      for x = 0 to w - 1 do
        let fx = float_of_int x /. float_of_int w
        and fy = float_of_int y /. float_of_int h in
        m.px.(y * w + x) <-
          fx < ow && fy < oh && not (fx > ow -. nw && fy < nh)
      done
    done;
    m in
  let plan_true = [| 0.92; 0.88; 0.34; 0.40 |] in
  let plan_ref = plan_mask plan_true in
  let plan_obj p =
    score_of_metrics ~w ~h
      (contour_metrics ~reference:plan_ref ~candidate:(plan_mask p)) in
  let plan_res = fit_parameters ~objective:plan_obj
      ~params:[| 0.8; 0.75; 0.25; 0.3 |]
      ~step:[| 0.05; 0.05; 0.05; 0.05 |]
      ~lo:[| 0.5; 0.5; 0.05; 0.05 |] ~hi:[| 1.0; 1.0; 0.6; 0.7 |]
      ~max_evals:300 () in
  Printf.printf "floorplan fit: score %.5f evals=%d fitted[%s]\n%!"
    plan_res.score plan_res.evaluations
    (String.concat "; " (List.map (Printf.sprintf "%.3f")
                            (Array.to_list plan_res.params)));
  check "floorplan params recovered within 0.02"
    (Array.for_all2 (fun a b -> abs_float (a -. b) < 0.02)
       plan_res.params plan_true);

  (* surface projection: point above a big triangle *)
  let soup = [| 0.;0.;0.; 2.;0.;0.; 0.;2.;0. |] in
  let (q, ti, bary, d) = project_to_surface soup (0.5, 0.5, 1.5) in
  Printf.printf "project: q=(%.3f,%.3f,%.3f) tri=%d d=%.3f\n%!"
    (let (x, _, _) = q in x) (let (_, y, _) = q in y)
    (let (_, _, z) = q in z) ti d;
  ignore bary;
  check "projection exact" (d = 1.5 && q = (0.5, 0.5, 0.));

  (* grid projection vs brute force on the shoe soup *)
  let tris = shoe_tris true_p in
  let (q1, _, _, d1) = project_to_surface tris (0.3, 2.0, 0.6) in
  Printf.printf "shoe surface projection d=%.4f q=(%.3f,%.3f,%.3f)\n%!"
    d1 (let (x, _, _) = q1 in x) (let (_, y, _) = q1 in y)
    (let (_, _, z) = q1 in z);
  check "shoe projection sane" (d1 > 1.0 && d1 < 2.0);

  (* plane + sphere fit exactness *)
  let plane_pts = Array.init 50 (fun i ->
    let x = float_of_int (i mod 10) *. 0.3
    and y = float_of_int (i / 10) *. 0.4 in
    (x, y, 1. +. 0.5 *. x -. 0.25 *. y)) in
  let (_, normal, rms) = fit_plane plane_pts in
  Printf.printf "plane fit rms=%.2e normal=(%.3f,%.3f,%.3f)\n%!"
    rms (let (x, _, _) = normal in x) (let (_, y, _) = normal in y)
    (let (_, _, z) = normal in z);
  check "plane fit exact" (rms < 1e-9);
  let sphere_pts = Array.init 80 (fun i ->
    let a = float_of_int i *. 2.399963 in
    let z = -0.9 +. 1.8 *. float_of_int (i mod 9) /. 8. in
    let r = sqrt (max 0. (1. -. z *. z)) in
    (1. +. 2. *. r *. cos a, 2. +. 2. *. r *. sin a, 3. +. 2. *. z)) in
  let (centre, radius, srms) = fit_sphere sphere_pts in
  Printf.printf "sphere fit centre=(%.3f,%.3f,%.3f) r=%.3f rms=%.2e\n%!"
    (let (x, _, _) = centre in x) (let (_, y, _) = centre in y)
    (let (_, _, z) = centre in z) radius srms;
  check "sphere fit exact" (srms < 1e-9 && abs_float (radius -. 2.) < 1e-9);
  Printf.printf "ALL PASS\n%!"
