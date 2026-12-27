(* Silicone-mask stage demo (after clay head):
   1. Procedural grayscale unwrap heightmap (skin pores,
      forehead wrinkles, nasolabial folds) written as PGM.
   2. Heightmap displacement into the clay SDF: spherical
      UV sampling around the head centre, field offset near
      the surface.
   3. Hollow mask shell via SDF offset subtract inner
      ellipsoid, eye/mouth openings carved through.
   Renders plain | displaced | mask panels as PPM.
   Build: ocamlopt -o /tmp/clay_mask_heightmap \
     src/calibrate.ml src/sculpt.ml bench/clay_mask_heightmap.ml *)

open Sculpt

(* ---- procedural heightmap ---- *)
let hash x y =
  let s = sin (float_of_int x *. 127.1
               +. float_of_int y *. 311.7) *. 43758.5453 in
  s -. floor s

let height_at u v =
  (* u,v in [0,1]; face front near u=0.75 (theta for -y) *)
  let pores =
    0.5 +. 0.28 *. sin (u *. 620. +. 3. *. sin (v *. 540.))
           *. sin (v *. 580.)
    +. 0.22 *. (hash (int_of_float (u *. 220.))
                      (int_of_float (v *. 220.)) -. 0.5) in
  let gauss x y sx sy =
    exp (-. ((u -. x) ** 2. /. (2. *. sx *. sx)
             +. (v -. y) ** 2. /. (2. *. sy *. sy))) in
  let wrinkles =
    -. 0.35 *. gauss 0.75 0.30 0.10 0.012
    -. 0.30 *. gauss 0.75 0.34 0.10 0.012
    -. 0.40 *. gauss 0.68 0.62 0.02 0.09
    -. 0.40 *. gauss 0.82 0.62 0.02 0.09 in
  max 0. (min 1. (pores +. wrinkles))

let write_pgm path =
  let w = 512 and h = 256 in
  let oc = open_out_bin path in
  Printf.fprintf oc "P5\n%d %d\n255\n" w h;
  for y = 0 to h - 1 do
    for x = 0 to w - 1 do
      let v = height_at (float_of_int x /. float_of_int w)
                (float_of_int y /. float_of_int h) in
      output_byte oc (int_of_float (v *. 255.))
    done
  done;
  close_out oc

(* ---- head-ish clay field ---- *)
let mk_head () =
  let f = make ~nx:34 ~ny:34 ~nz:44
      ~origin:(-0.66, -0.66, -1.12) ~cell:0.04 in
  init_sdf f (fun p ->
    smin 0.08
      (sdf_ellipsoid (0., 0., -0.10) (0.48, 0.50, 0.68) p)
      (sdf_capsule (0., 0.02, -0.55) (0., 0.02, -1.0) 0.27 p));
  apply_brush f (Add 0.05) ~centre:(0., -0.55, -0.17)
    ~radius:0.13 ~strength:1.0;
  apply_stroke f (Add 0.04) ~a:(-0.16, -0.49, -0.42)
    ~b:(0.16, -0.49, -0.42) ~radius:0.09 ~strength:1.0;
  f

let displace f amp =
  let (ox, oy, oz) = f.origin in
  ignore (ox, oy, oz);
  for z = 0 to f.nz - 1 do
    for y = 0 to f.ny - 1 do
      for x = 0 to f.nx - 1 do
        let i = index f x y z in
        let d = f.d.(i) in
        if abs_float d < 0.12 then begin
          let (wx, wy, wz) = world f x y z in
          let dx = wx and dy = wy and dz = wz +. 0.10 in
          let r = sqrt (dx *. dx +. dy *. dy +. dz *. dz) in
          if r > 1e-6 then begin
            let theta = atan2 dy dx in
            let u = (theta +. Float.pi) /. (2. *. Float.pi) in
            let v = acos (max (-1.) (min 1. (dz /. r)))
                    /. Float.pi in
            let hgt = height_at u v in
            f.d.(i) <- d -. amp *. (hgt -. 0.5)
          end
        end
      done
    done
  done

let shell f thickness =
  (* hollow: subtract inner offset solid; eye/mouth holes *)
  for z = 0 to f.nz - 1 do
    for y = 0 to f.ny - 1 do
      for x = 0 to f.nx - 1 do
        let i = index f x y z in
        let p = world f x y z in
        let inner = sdf_ellipsoid (0., 0.03, -0.10)
            (0.48 -. thickness, 0.50 -. thickness,
             0.68 -. thickness) p in
        let neck_in = sdf_capsule (0., 0.05, -0.55)
            (0., 0.05, -1.05) (0.27 -. thickness) p in
        let cavity = min inner neck_in in
        f.d.(i) <- smax 0.01 f.d.(i) (-. cavity)
      done
    done
  done;
  let hole centre radius =
    apply_brush f (Subtract 0.0) ~centre ~radius ~strength:1.0 in
  hole (0.175, -0.46, -0.01) 0.085;
  hole (-0.175, -0.46, -0.01) 0.085;
  apply_stroke f (Subtract 0.0) ~a:(-0.13, -0.50, -0.425)
    ~b:(0.13, -0.50, -0.425) ~radius:0.045 ~strength:1.0

(* ---- panel renderer (painter, from clay_knife_demo) ---- *)
let render_panels path panels =
  let pw = 320 and ph = 320 in
  let img = Bytes.make (pw * 3 * ph * 3) '\230' in
  let right = vnorm (1., -0.35, 0.) in
  let view_dir = vnorm (vcross right (0., 0., 1.)) in
  List.iteri (fun panel (tris, (br, bg, bb)) ->
    let n = Array.length tris / 9 in
    let order = Array.init n (fun i -> i) in
    let depth i =
      let cx = (tris.(i*9) +. tris.(i*9+3) +. tris.(i*9+6)) /. 3.
      and cy = (tris.(i*9+1) +. tris.(i*9+4) +. tris.(i*9+7)) /. 3.
      and cz = (tris.(i*9+2) +. tris.(i*9+5) +. tris.(i*9+8)) /. 3. in
      vdot (cx, cy, cz) view_dir in
    Array.sort (fun a b -> compare (depth a) (depth b)) order;
    let scale = 150. in
    let proj (x, y, z) =
      (float_of_int (panel * pw + pw / 2)
       +. vdot (x, y, z) right *. scale,
       float_of_int (ph / 2) -. (z +. 0.25) *. scale) in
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
  write_pgm "bench/shots/mask_heightmap.pgm";
  let f0 = mk_head () in
  let tris0 = extract_mesh f0 in
  let f1 = mk_head () in
  displace f1 0.035;
  let tris1 = extract_mesh f1 in
  let f2 = mk_head () in
  displace f2 0.035;
  let vol_before = mesh_volume tris1 in
  shell f2 0.045;
  let tris2 = extract_mesh f2 in
  let vol_shell = mesh_volume tris2 in
  let eye_sample = sample f2 (0.175, -0.46, -0.01) in
  let mouth_sample = sample f2 (0., -0.50, -0.425) in
  let cheek_sample = sample f2 (0.30, -0.38, -0.20) in
  Printf.printf
    "plain tris=%d vol=%.3f | displaced tris=%d vol=%.3f | mask shell tris=%d vol=%.3f (%.0f%% of solid)\n%!"
    (Array.length tris0 / 9) (mesh_volume tris0)
    (Array.length tris1 / 9) vol_before
    (Array.length tris2 / 9) vol_shell
    (vol_shell /. vol_before *. 100.);
  Printf.printf
    "openings: eye_sample=%.3f mouth_sample=%.3f (positive=open) cheek_shell_sample=%.3f\n%!"
    eye_sample mouth_sample cheek_sample;
  render_panels "bench/shots/clay_mask_heightmap.ppm"
    [ (tris0, (185., 145., 125.));
      (tris1, (205., 155., 130.));
      (tris2, (215., 165., 140.)) ];
  if not (vol_shell < 0.6 *. vol_before
          && eye_sample > 0. && mouth_sample > 0.) then begin
    Printf.printf "FAIL shell/openings\n%!"; exit 1
  end;
  Printf.printf "ALL PASS\n%!"
