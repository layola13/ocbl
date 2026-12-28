open Math
open Implicit

(* Independent tree walk, deliberately without flattening or bounds. *)
let rec reference q = function
  | Prim p -> prim_sdf p q
  | Union ts -> List.fold_left (fun d t -> min d (reference q t)) 1e30 ts
  | Inter ts -> List.fold_left (fun d t -> max d (reference q t)) (-1e30) ts
  | Sub (a,b) -> max (reference q a) (-. reference q b)
  | Smin (_,[]) -> 1e30
  | Smin (k,t::ts) ->
      List.fold_left (fun d u -> Sculpt.smin k d (reference q u)) (reference q t) ts
  | Smax (k,a,b) -> Sculpt.smax k (reference q a) (-. reference q b)

let check t qs =
  let c = compile t in
  List.iter (fun q ->
    let got = eval_c c q and want = reference q t in
    if not (abs_float (got -. want) < 1e-12) then
      failwith (Printf.sprintf "SDF at (%g,%g,%g): %.17g vs %.17g"
                  q.x q.y q.z got want)) qs

let () =
  let ball x r = Prim (Sphere (v3 x 0. 0., r)) in
  let a = ball 0. 0.1 and b = ball 0. 0.03 and c = ball 1. 0.1 in
  let rest = List.init 27 (fun i -> ball (0.007 *. float (i mod 7)) (0.002 *. float (i+1))) in
  let mixed = Prim (Ellipsoid (zero, v3 0.3 0.02 0.01)) ::
              Prim (Box (zero, v3 0.03 0.04 0.07)) ::
              Prim (Capsule (zero, v3 0.12 0.12 0.12, 0.03)) :: rest in
  let qs = zero :: v3 0.055 0. 0. :: v3 0.6 0.02 0. ::
    List.init 401 (fun i -> let t = float i in
      v3 (0.12 *. sin t) (0.05 *. cos (t *. 2.)) (0.02 *. sin (t *. 3.))) in
  List.iter (fun t -> check t qs)
    [ Union [a;b]; Union [b;a]; Union [c; Union [Sub (a,b)]];
      Union [c; Union [b; Inter [a;b]; Smax (0.01,a,b)]];
      Smin (0.04,[Union [a;b]; c]); Smin (0.04,[c; Union [Sub (a,b)]]);
      Union rest; Smin (0.05,rest); Union mixed; Smin (0.06,mixed);
      Union (List.rev mixed); Smin (0.02, List.rev mixed) ];
  print_endline "PASS nested booleans, signed BVH bounds and ordered smooth minima"

let expect_invalid f =
  match f () with
  | exception Invalid_argument _ -> ()
  | _ -> failwith "expected invalid argument"

let camera yaw holdout mask =
  { yaw; pitch=0.; scale=1.; tx=0.; ty=0.; w=40; h=40;
    mask; holdout; bright=None; light=None }

let circle = Array.init 1600 (fun i ->
  let x = (i mod 40)*2 - 39 and y = (i/40)*2 - 39 in
  x*x + y*y <= 24*24)
let empty_mask = Array.make 1600 false
let views = { center=zero; ortho_h=0.4; albedo=1.;
  list=List.init 6 (fun i -> camera (float (30*i)) false circle) }

let () =
  let cell = 0.01 in
  let with_bad holdout = {views with list = views.list @ [camera 0. holdout empty_mask]} in
  let vh = visual_hull views ~cell in
  assert (vh = visual_hull (with_bad true) ~cell);
  assert (vh = visual_hull ~misses:1 (with_bad false) ~cell);
  expect_invalid (fun () -> visual_hull (with_bad false) ~cell);
  expect_invalid (fun () -> visual_hull ~misses:6 (with_bad true) ~cell);
  expect_invalid (fun () -> visual_hull views ~cell:0.);
  let f = hull_field views vh ~smooth:2 in
  let tree, occ, _ = fit_hull views vh ~max_spheres:18 ~min_radius:0.012 in
  let hybrid = hull_field ~base:occ ~residual:1. views vh ~smooth:2 in
  assert (hybrid.d = f.d);
  let c = compile tree in
  let xyz i = (float i +. 0.5) *. cell -. 0.2 in
  Array.iteri (fun i yes ->
    let p = v3 (xyz (i mod 40)) (xyz (i/40 mod 40)) (xyz (i/1600)) in
    let v = eval_c c p in
    if abs_float v > 1e-10 then assert ((v < 0.) = yes)) occ;
  ignore (finish_hull f);
  assert (Sculpt.sample f (0.,0.,0.) < -0.09);
  assert (Sculpt.sample f (0.19,0.,0.) > 0.04);
  let tris = Sculpt.extract_mesh f in
  let tr,_ = score_tris views tris () in
  assert (tr > 0.94);
  let g = Sculpt.make ~nx:8 ~ny:8 ~nz:8 ~cell ~origin:(0.,0.,0.) in
  g.d.(Sculpt.index g 3 3 3) <- -1.;
  g.d.(Sculpt.index g 4 4 3) <- -0.1;
  assert (resolve_diagonals g = 1);
  assert (resolve_diagonals g = 0);
  Printf.printf "PASS training-only hull, hybrid endpoints, CSG replay, distance and topology (IoU %.4f)\n" tr

let () =
  let cell = 0.01 in
  let target capsule =
    let mask = Array.init 1600 (fun i ->
      let x = float (i mod 40) -. 19.5 and z = abs_float (float (i/40) -. 19.5) in
      if capsule then x*.x +. (max 0. (z-.9.)) ** 2. <= 36.
      else (x/.6.) ** 2. +. (z/.15.) ** 2. <= 1.) in
    { views with list = List.init 8 (fun i -> camera (float i *. 22.5) false mask) } in
  List.iter (fun capsule ->
    let v = target capsule in
    let vh = visual_hull v ~cell in
    let tree,occ,report = fit_hull ~mixed:true v vh ~max_spheres:1 ~min_radius:0.01 in
    print_endline report;
    let rec first = function
      | Sub (t,_) -> first t
      | Union (h::_) -> first h
      | Prim p -> p
      | _ -> failwith "missing fitted solid" in
    (match first tree, capsule with
     | Capsule _, true | Ellipsoid _, false -> ()
     | _ -> failwith "unexpected seed primitive");
    let c = compile tree in
    let xyz i = (float i +. 0.5) *. cell -. 0.2 in
    Array.iteri (fun i yes ->
      let d = eval_c c (v3 (xyz (i mod 40)) (xyz (i/40 mod 40)) (xyz (i/1600))) in
      if abs_float d > 1e-10 then assert ((d < 0.) = yes)) occ
  ) [false;true];
  let f = Sculpt.make ~nx:8 ~ny:8 ~nz:8 ~cell ~origin:(0.,0.,0.) in
  List.iter (fun i -> f.d.(Sculpt.index f i 3 3) <- -1.) [1;2;3;6];
  assert (keep_largest f = 1);
  assert (Sculpt.get f 6 3 3 > 0. && Sculpt.get f 2 3 3 < 0.);
  print_endline "PASS mixed primitive selection, occupancy replay and optional fragment removal"

let () =
  let f = Sculpt.make ~nx:9 ~ny:9 ~nz:9 ~cell:0.01 ~origin:(0.,0.,0.) in
  for z = 2 to 6 do for y = 2 to 6 do for x = 2 to 6 do
    f.d.(Sculpt.index f x y z) <- -1.
  done done done;
  f.d.(Sculpt.index f 4 4 4) <- 1.;
  ignore (keep_largest f);
  assert (Sculpt.get f 4 4 4 < 0. && Sculpt.get f 0 0 0 > 0.);
  print_endline "PASS enclosed pocket removal and exterior preservation"

let () =
  let cell = 0.01 in
  let v = {views with center=v3 0.1 0.05 (-0.1);
            list=List.mapi (fun j cam ->
             {cam with pitch= (if j mod 2 = 0 then 12. else -10.);
                       tx=0.005; ty=(-0.004); holdout=(j=5)}) views.list} in
  let q = v3 0. 0.107 0. in
  let obs = List.mapi (fun j cam ->
    let x,y,_ = project ~yaw:cam.yaw ~pitch:cam.pitch q in
    let u,w = pixel_of v cam (x,y) in
    (j,"R05", (if j=2 then u+.14. else u),w)) v.list in
  let targets,_ = marker_targets v obs ~cell in
  assert (len (sub (List.assoc "R05" targets) (add v.center q)) < 1e-8);
  assert (marker_targets v (List.rev (List.tl (List.rev obs))) ~cell =
          marker_targets v obs ~cell);
  let degenerate = {v with list = List.map (fun _ -> List.hd v.list) v.list} in
  assert (fst (marker_targets degenerate obs ~cell) = []);
  let f = hull_field v (visual_hull v ~cell) ~smooth:2 in
  ignore (finish_hull f);
  let p = add v.center q in
  let dist () = abs_float (Sculpt.sample f (p.x,p.y,p.z)) in
  let before = dist () in
  print_endline (fit_surface_markers v obs f ~largest:true);
  assert (dist () < before);
  print_endline "PASS robust marker triangulation, held-out observations, parallel cameras and field correction"
