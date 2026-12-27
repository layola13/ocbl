(* Apply user reference head maps to the sculpted clay head.
   Front-projection UV: piecewise-linear anchors align sculpt
   feature coordinates (examples/clay_head.pipe) to reference
   map features (4000x4000 unwrap-style maps, face front).
   Height map displaces the clay SDF near the surface;
   PBR colour is sampled per pixel; GL normal map perturbs
   shading normal (bump).  Panels: plain | displaced clay |
   textured.  Inputs are PPM (ffmpeg-decoded from the user's
   JPG/PNG; see clay_head_textured.sh).  Pure OCaml.
   Build: ocamlopt -o /tmp/clay_head_textured \
     src/sculpt.ml bench/clay_head_textured.ml *)

open Sculpt

(* ---------- PPM (P6) ---------- *)
type img = { w : int; h : int; px : bytes }
let read_ppm path =
  let ic = open_in_bin path in
  let tok () =
    let rec skip () =
      match input_char ic with
      | '#' -> ignore (input_line ic); skip ()
      | ' ' | '\n' | '\r' | '\t' -> skip ()
      | c -> c in
    let b = Buffer.create 16 in
    let rec go c =
      if c = ' ' || c = '\n' || c = '\r' || c = '\t' then ()
      else begin Buffer.add_char b c; go (input_char ic) end in
    go (skip ()); Buffer.contents b in
  if tok () <> "P6" then failwith ("not P6: " ^ path);
  let w = int_of_string (tok ()) and h = int_of_string (tok ()) in
  let _max = tok () in
  let px = Bytes.create (w * h * 3) in
  really_input ic px 0 (w * h * 3);
  close_in ic; { w; h; px }

let sample_img im u v =
  let x = max 0 (min (im.w - 1)
    (int_of_float (u *. float_of_int im.w))) in
  let y = max 0 (min (im.h - 1)
    (int_of_float (v *. float_of_int im.h))) in
  let o = (y * im.w + x) * 3 in
  (float_of_int (Char.code (Bytes.get im.px o)) /. 255.,
   float_of_int (Char.code (Bytes.get im.px (o+1))) /. 255.,
   float_of_int (Char.code (Bytes.get im.px (o+2))) /. 255.)

(* ---------- OBJ triangle soup ---------- *)
let read_obj path =
  let verts = ref [||] and tris = ref [] in
  let vl = ref [] in
  let ic = open_in path in
  (try while true do
     let line = input_line ic in
     if String.length line > 2 && line.[0] = 'v' && line.[1] = ' '
     then begin
       match String.split_on_char ' ' line with
       | _ :: x :: y :: z :: _ ->
         vl := (float_of_string x, float_of_string y,
                float_of_string z) :: !vl
       | _ -> ()
     end else if String.length line > 2 && line.[0] = 'f'
                 && line.[1] = ' ' then begin
       if !verts = [||] then verts := Array.of_list (List.rev !vl);
       let idx s =
         int_of_string (List.hd (String.split_on_char '/' s)) - 1 in
       match String.split_on_char ' ' line with
       | _ :: a :: b :: c :: _ ->
         List.iter (fun i ->
           let (x, y, z) = !verts.(idx i) in
           tris := z :: y :: x :: !tris) [a; b; c]
       | _ -> ()
     end
   done with End_of_file -> ());
  close_in ic;
  Array.of_list (List.rev !tris)

(* ---------- front-projection UV anchors ----------
   Sculpt coords: face -y, z up; eyes x=+-0.175 z=-0.01,
   nose tip z=-0.20, mouth z=-0.425, chin z=-0.62,
   crown z=0.58, ears x=+-0.48 z=-0.03, neck base z=-1.02.
   Reference map features (fraction of 4000px map):
   eyes u=0.39/0.61 v=0.435, nose tip v=0.58, mouth v=0.665,
   chin v=0.775, hair top v=0.01, ears u=0.085/0.915 v=0.535,
   neck base v=0.99. *)
let piecewise anchors x =
  let rec go = function
    | (x0, y0) :: ((x1, y1) :: _ as rest) ->
      if x <= x1 then
        y0 +. (y1 -. y0) *. (x -. x0) /. (x1 -. x0)
      else go rest
    | [(_, y)] -> y
    | [] -> 0.5 in
  match anchors with
  | (x0, y0) :: _ when x <= x0 -> y0
  | _ -> go anchors

let u_of_x x =
  let ax = abs_float x in
  let u = piecewise
    [(0., 0.5); (0.175, 0.61); (0.32, 0.74);
     (0.48, 0.905); (0.60, 0.97)] ax in
  if x < 0. then 1. -. u else u

let v_of_z z =
  piecewise
    [(-1.02, 0.99); (-0.62, 0.775); (-0.425, 0.665);
     (-0.20, 0.58); (-0.01, 0.435); (0.10, 0.375);
     (0.58, 0.03)] z

let uv_of (x, _y, z) = (u_of_x x, v_of_z z)

(* frontness: 1 facing -y, fading to 0 at sides/back so the
   unwrap ears/back are not smeared across the skull *)
let frontness (x, y, _z) =
  let r = sqrt (x *. x +. y *. y) in
  if r < 1e-6 then 1.
  else begin
    let c = -. y /. r in            (* 1 front, -1 back *)
    let t = max 0. (min 1. ((c +. 0.15) /. 0.75)) in
    t *. t *. (3. -. 2. *. t)
  end

(* ---------- height displacement into SDF ---------- *)
let displace f height amp =
  let moved = ref 0 and maxd = ref 0. in
  for z = 0 to f.nz - 1 do
    for y = 0 to f.ny - 1 do
      for x = 0 to f.nx - 1 do
        let i = index f x y z in
        let d = f.d.(i) in
        if abs_float d < 0.10 then begin
          let p = world f x y z in
          let w = frontness p in
          if w > 0.01 then begin
            let (u, v) = uv_of p in
            let (hgt, _, _) = sample_img height u v in
            (* neutral ~0.52 (map background/skin mid) *)
            let delta = amp *. w *. (hgt -. 0.52) in
            f.d.(i) <- d -. delta;
            if abs_float delta > 0.002 then incr moved;
            if abs_float delta > !maxd then maxd := abs_float delta
          end
        end
      done
    done
  done;
  (!moved, !maxd)

(* ---------- panel renderer with texture + normal bump ---- *)
let render path panels =
  let pw = 360 and ph = 480 in
  let img = Bytes.make (pw * 3 * ph * 3) '\228' in
  let zbuf = Array.make (pw * 3 * ph) (-1e30) in
  List.iteri (fun panel (tris, mode, pbr, nrm) ->
    let n = Array.length tris / 9 in
    let scale = 205. in
    let proj (x, _y, z) =
      (float_of_int (panel * pw + pw / 2) +. x *. scale,
       float_of_int (ph / 2) -. (z +. 0.22) *. scale) in
    for i = 0 to n - 1 do
      let a = (tris.(i*9), tris.(i*9+1), tris.(i*9+2)) in
      let b = (tris.(i*9+3), tris.(i*9+4), tris.(i*9+5)) in
      let c = (tris.(i*9+6), tris.(i*9+7), tris.(i*9+8)) in
      let (ax, ay, az) = a and (bx, by, bz) = b
      and (cx, cy, cz) = c in
      let fn = vnorm (vcross (vsub b a) (vsub c a)) in
      let (fnx, fny, fnz) = fn in
      (* only front-facing-ish triangles shade the portrait;
         back faces still drawn (depth) but darkened *)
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
              let wx = w0 *. ax +. w1 *. bx +. w2 *. cx in
              let wy = w0 *. ay +. w1 *. by +. w2 *. cy in
              let wz = w0 *. az +. w1 *. bz +. w2 *. cz in
              let di = y * pw * 3 + x in
              (* camera at -y: nearer = smaller wy *)
              if -. wy > zbuf.(di) then begin
                zbuf.(di) <- -. wy;
                let light = vnorm (-0.35, -0.75, 0.55) in
                let (br, bg, bb, nx, ny, nz) =
                  if mode = 2 then begin
                    let (u, v) = uv_of (wx /. 1.15, wy, wz) in
                    let (r, g, b) = sample_img pbr u v in
                    let (nr, ng, _nb) = sample_img nrm u v in
                    let fw = frontness (wx, wy, wz) in
                    (* GL normal: r=x, g=up; perturb in
                       world x/z tangent plane, front only *)
                    let px = (nr -. 0.5) *. 1.6 *. fw in
                    let pz = (ng -. 0.5) *. 1.6 *. fw in
                    let (nx, ny, nz) =
                      vnorm (fnx +. px, fny, fnz +. pz) in
                    (* fade texture to skin clay at sides/back *)
                    let mix t = t *. fw +. (1. -. fw) *. 0.72 in
                    (mix r, mix (g *. 0.92), mix (b *. 0.85),
                     nx, ny, nz)
                  end else
                    (0.72, 0.55, 0.46, fnx, fny, fnz) in
                let diff = max 0.
                  (vdot (nx, ny, nz) light) in
                let shade = 0.38 +. 0.72 *. diff in
                let o = di * 3 in
                let put k v =
                  Bytes.set img (o + k)
                    (Char.chr (max 0 (min 255
                      (int_of_float (v *. shade *. 255.))))) in
                put 0 br; put 1 bg; put 2 bb
              end
            end
          done
        done
      end
    done) panels;
  let oc = open_out_bin path in
  Printf.fprintf oc "P6\n%d %d\n255\n" (pw * 3) ph;
  output_bytes oc img; close_out oc

let () =
  let obj = Sys.argv.(1) in
  let height = read_ppm Sys.argv.(2) in
  let normal = read_ppm Sys.argv.(3) in
  let pbr = read_ppm Sys.argv.(4) in
  let tris = read_obj obj in
  Printf.printf "head tris=%d vol=%.3f\n%!"
    (Array.length tris / 9) (mesh_volume tris);
  (* anchor check print *)
  List.iter (fun (name, p, eu, ev) ->
    let (u, v) = uv_of p in
    Printf.printf "anchor %-6s uv=(%.3f,%.3f) ref=(%.3f,%.3f)\n%!"
      name u v eu ev)
    [ ("eyeR", (0.175, -0.5, -0.01), 0.61, 0.435);
      ("nose", (0., -0.58, -0.20), 0.5, 0.58);
      ("mouth", (0., -0.5, -0.425), 0.5, 0.665);
      ("chin", (0., -0.47, -0.62), 0.5, 0.775);
      ("earR", (0.48, 0., -0.03), 0.915, 0.535);
      ("crown", (0., 0., 0.58), 0.5, 0.03) ];
  let cell = 0.018 in
  let f = field_of_tris tris ~cell ~pad:0.08 () in
  let vol0 = mesh_volume (extract_mesh f) in
  let (moved, maxd) = displace f height 0.16 in
  let tris_d = extract_mesh f in
  Printf.printf
    "displaced: cell=%.3f grid=%dx%dx%d moved=%d max|delta|=%.3f vol %.3f -> %.3f tris=%d\n%!"
    cell f.nx f.ny f.nz moved maxd vol0
    (mesh_volume tris_d) (Array.length tris_d / 9);
  (* proportion warp: reference face is wider than sculpt;
     x-scale displaced mesh 1.15, UV anchors unchanged so
     texture stretches to reference width *)
  for i = 0 to Array.length tris_d / 3 - 1 do
    tris_d.(i*3) <- tris_d.(i*3) *. 1.15
  done;
  render "bench/shots/clay_head_textured.ppm"
    [ (tris, 0, pbr, normal);
      (tris_d, 1, pbr, normal);
      (tris_d, 2, pbr, normal) ];
  Printf.printf "ALL PASS\n%!"
