(* gate.ml -- gated modelling pipeline from a reference photo.
   Shape first, render last.  Stages, each must pass before
   the next is attempted (a failed stage blocks detail and
   render work, which is where the time was being wasted):

     1 camera    estimate fov/az/el/dist/principal point by
                 fitting projected part boxes to the reference
     2 layout    per-part 3D bbox spatial layout + real size
                 from an anchor part of known size
     3 sketch    composition compare: part-box IoU + edge
                 support + keypoints, gate >= 95
     4 coarse    coarse-model wireframe/silhouette compare:
                 projected mesh silhouette vs reference
                 outline polygon, gate >= 95
     5 detail    finer silhouette + interior edge support
                 (advisory score, same 95 line)
     6 material  material/UV/layer/light analysis scaffold:
                 per-part image statistics -> suggested kind,
                 roughness, clearcoat, UV mode, layer bands;
                 light direction from highlight/shadow stats.
                 Semi-automatic: photo segmentation and true
                 material identification are NOT claimed; the
                 reference spec is hand-annotated part boxes
                 (+ optional outline polygon), the statistics
                 only propose parameters for a human to accept.

   Pure OCaml, no deps.  Inputs are plain data (part name,
   3D bbox, triangles) so blender_common feeds it from the
   scene and bench/test_gate.ml feeds it synthetic data. *)

type box2 = { x0 : float; y0 : float; x1 : float; y1 : float }
type box3 = { lo : float * float * float;
              hi : float * float * float }
type cam = { mutable fov : float; mutable az : float;
             mutable el : float; mutable dist : float;
             mutable cx : float; mutable cy : float }
type part_in = { name : string; bbox : box3;
                 tris : ((float*float*float) *
                         (float*float*float) *
                         (float*float*float)) list }
type spec = { cam0 : cam;
              parts : (string * box2) list;
              missing : (string * box2) list;
              poly : (float * float) list;
              anchor : (string * float * string) option;
              mat_hint : (string * (string * string) list) list }

let gate_threshold = 95.

(* ---------- spec parsing (extends bench/sketch_gate) ---- *)
let words s =
  String.split_on_char ' ' s
  |> List.filter (fun w -> w <> "" && w <> "\t")
let kvs_of toks =
  List.filter_map (fun kv ->
    match String.split_on_char '=' kv with
    | [k; v] -> Some (k, v) | _ -> None) toks

let parse_spec_text text =
  let cam = { fov = 40.; az = 0.; el = 15.; dist = 1.5;
              cx = 0.5; cy = 0.5 } in
  let parts = ref [] and missing = ref [] and poly = ref []
  and anchor = ref None and hints = ref [] in
  let box_of a b c d =
    { x0 = float_of_string a; y0 = float_of_string b;
      x1 = float_of_string c; y1 = float_of_string d } in
  List.iter (fun ln ->
    let ln = String.trim ln in
    if ln <> "" && ln.[0] <> '#' then
      match words ln with
      | "camera" :: toks ->
          List.iter (fun (k, v) ->
            let f = float_of_string v in
            match k with
            | "fov" -> cam.fov <- f | "az" -> cam.az <- f
            | "el" -> cam.el <- f | "dist" -> cam.dist <- f
            | "cx" -> cam.cx <- f | "cy" -> cam.cy <- f
            | _ -> failwith ("gate spec: bad camera key " ^ k))
            (kvs_of toks)
      | ["part"; name; a; b; c; d] ->
          parts := (name, box_of a b c d) :: !parts
      | ["missing"; name; a; b; c; d] ->
          missing := (name, box_of a b c d) :: !missing
      | "poly" :: pts ->
          poly := List.map (fun p ->
            match String.split_on_char ',' p with
            | [x; y] -> (float_of_string x, float_of_string y)
            | _ -> failwith ("gate spec: bad poly point " ^ p))
            pts
      | "anchor" :: toks ->
          let kv = kvs_of toks in
          (match List.assoc_opt "part" kv,
                 List.assoc_opt "size" kv with
           | Some p, Some s ->
               anchor := Some (p, float_of_string s,
                 Option.value (List.assoc_opt "unit" kv)
                   ~default:"m")
           | _ -> failwith "gate spec: anchor needs part= size=")
      | "material" :: name :: toks ->
          hints := (name, kvs_of toks) :: !hints
      | _ -> failwith ("gate spec: cannot parse: " ^ ln))
    (String.split_on_char '\n' text);
  if !parts = [] then failwith "gate spec: no part boxes";
  { cam0 = cam; parts = List.rev !parts;
    missing = List.rev !missing; poly = !poly;
    anchor = !anchor; mat_hint = List.rev !hints }

(* ---------- camera / projection ------------------------- *)
let pi = Float.pi
let rad d = d *. pi /. 180.
let sub (a,b,c) (d,e,f) = (a-.d, b-.e, c-.f)
let dot (a,b,c) (d,e,f) = a*.d +. b*.e +. c*.f
let cross (a,b,c) (d,e,f) =
  (b*.f -. c*.e, c*.d -. a*.f, a*.e -. b*.d)
let norm v =
  let l = sqrt (dot v v) in
  if l < 1e-12 then (0.,0.,1.)
  else let (a,b,c) = v in (a/.l, b/.l, c/.l)

type frame = { eye : float*float*float;
               right : float*float*float;
               up : float*float*float;
               fwd : float*float*float; focal : float }
let frame_of cam centre =
  let (cx3, cy3, cz3) = centre in
  let az = rad cam.az and el = rad cam.el in
  let eye = (cx3 +. cam.dist *. cos el *. sin az,
             cy3 -. cam.dist *. cos el *. cos az,
             cz3 +. cam.dist *. sin el) in
  let fwd = norm (sub centre eye) in
  let right = norm (cross fwd (0.,0.,1.)) in
  { eye; right; up = cross right fwd; fwd;
    focal = 0.5 /. tan (rad cam.fov /. 2.) }
let project cam fr aspect p =
  let d = sub p fr.eye in
  let z = dot d fr.fwd in
  if z <= 1e-6 then None
  else Some (cam.cx +. fr.focal *. dot d fr.right /. z /. aspect,
             cam.cy -. fr.focal *. dot d fr.up /. z)
let project_box cam centre aspect (b : box3) =
  let fr = frame_of cam centre in
  let (lx,ly,lz) = b.lo and (hx,hy,hz) = b.hi in
  let mx = (lx+.hx)/.2. and my = (ly+.hy)/.2.
  and mz = (lz+.hz)/.2. in
  let pts =
    [ (lx,ly,lz);(hx,ly,lz);(lx,hy,lz);(hx,hy,lz);
      (lx,ly,hz);(hx,ly,hz);(lx,hy,hz);(hx,hy,hz);
      (mx,ly,mz);(mx,hy,mz);(lx,my,mz);(hx,my,mz);
      (mx,my,lz);(mx,my,hz) ] in
  match List.filter_map (project cam fr aspect) pts with
  | [] -> None
  | (x,y) :: rest ->
      let (x0,y0,x1,y1) =
        List.fold_left (fun (a,b,c,d) (x,y) ->
          (min a x, min b y, max c x, max d y)) (x,y,x,y) rest in
      Some { x0; y0; x1; y1 }

let iou2 a b =
  let ix = max 0. (min a.x1 b.x1 -. max a.x0 b.x0) in
  let iy = max 0. (min a.y1 b.y1 -. max a.y0 b.y0) in
  let inter = ix *. iy in
  let area r = max 0. (r.x1-.r.x0) *. max 0. (r.y1-.r.y0) in
  let uni = area a +. area b -. inter in
  if uni <= 0. then 0. else inter /. uni
let keypoint_score a b =
  let pts r =
    [ (r.x0,r.y0); (r.x1,r.y0); (r.x0,r.y1); (r.x1,r.y1);
      ((r.x0+.r.x1)/.2., (r.y0+.r.y1)/.2.) ] in
  let ds = List.map2 (fun (ax,ay) (bx,by) ->
    sqrt ((ax-.bx)**2. +. (ay-.by)**2.)) (pts a) (pts b) in
  let mean = List.fold_left (+.) 0. ds
             /. float_of_int (List.length ds) in
  max 0. (1. -. mean /. 0.25)

(* model part for a spec name: exact, else name_* children
   unioned (knob = knob + knob_stem + knob_hole) *)
let union_box a b =
  let (a1,a2,a3) = a.lo and (b1,b2,b3) = b.lo
  and (a4,a5,a6) = a.hi and (b4,b5,b6) = b.hi in
  { lo = (min a1 b1, min a2 b2, min a3 b3);
    hi = (max a4 b4, max a5 b5, max a6 b6) }
let part_for model name =
  let kids = List.filter (fun p ->
    p.name = name ||
    (String.length p.name > String.length name + 1 &&
     String.sub p.name 0 (String.length name + 1)
       = name ^ "_")) model in
  match kids with
  | [] -> None
  | p :: rest ->
      Some { name; bbox =
               List.fold_left (fun acc q -> union_box acc q.bbox)
                 p.bbox rest;
             tris = List.concat_map (fun q -> q.tris) kids }

type matched = { mname : string; refb : box2; modelb : box3;
                 tris : part_in list }
let match_parts spec model =
  List.filter_map (fun (name, rb) ->
    match part_for model name with
    | None -> None
    | Some p -> Some { mname = name; refb = rb;
                       modelb = p.bbox; tris = [p] })
    spec.parts
let centre_of matched =
  let (lo, hi) =
    List.fold_left (fun (lo, hi) m ->
      let u = union_box { lo; hi } m.modelb in (u.lo, u.hi))
      ((1e30,1e30,1e30), (-1e30,-1e30,-1e30)) matched in
  let (lx,ly,lz) = lo and (hx,hy,hz) = hi in
  (((lx+.hx)/.2., (ly+.hy)/.2., (lz+.hz)/.2.),
   (hx-.lx, hy-.ly, hz-.lz))

(* stage 1: camera estimate by coordinate descent on mean
   projected-box IoU (bench/sketch_gate method, promoted) *)
let fit_camera spec matched aspect =
  let cam = { spec.cam0 with fov = spec.cam0.fov } in
  let (centre, _) = centre_of matched in
  let mean_iou () =
    (* prior penalty: camera must not wander to compensate a
       wrong model (single-part scale/shift ambiguity) *)
    let dev a b s = ((a -. b) /. s) ** 2. in
    let prior = 0.02 *. (dev cam.fov spec.cam0.fov 15.
      +. dev cam.az spec.cam0.az 20. +. dev cam.el spec.cam0.el 15.
      +. dev cam.dist spec.cam0.dist 0.6
      +. dev cam.cx spec.cam0.cx 0.15
      +. dev cam.cy spec.cam0.cy 0.15) in
    List.fold_left (fun acc m ->
      match project_box cam centre aspect m.modelb with
      | Some pb -> acc +. iou2 m.refb pb | None -> acc)
      0. matched /. float_of_int (List.length matched) -. prior in
  let fields =
    [ ((fun () -> cam.fov), (fun v -> cam.fov <- v), 4.);
      ((fun () -> cam.az),  (fun v -> cam.az <- v), 4.);
      ((fun () -> cam.el),  (fun v -> cam.el <- v), 3.);
      ((fun () -> cam.dist),(fun v -> cam.dist <- v), 0.15);
      ((fun () -> cam.cx),  (fun v -> cam.cx <- v), 0.03);
      ((fun () -> cam.cy),  (fun v -> cam.cy <- v), 0.03) ] in
  let best = ref (mean_iou ()) in
  for round = 1 to 60 do
    List.iter (fun (get, set, step0) ->
      let step = step0 /. (1. +. float_of_int round /. 8.) in
      List.iter (fun dir ->
        let old = get () in
        set (old +. dir *. step);
        if cam.dist <= 0.05 || cam.fov < 10. || cam.fov > 90.
        then set old
        else begin
          let v = mean_iou () in
          if v > !best +. 1e-9 then best := v else set old
        end) [1.; -1.]) fields
  done;
  (cam, centre, !best)

(* ---------- reference image (PPM P6) -------------------- *)
type image = { w : int; h : int; px : bytes }
let read_ppm_text data =
  let pos = ref 0 in
  let token () =
    while !pos < String.length data &&
          (let c = data.[!pos] in
           c = ' ' || c = '\n' || c = '\r' || c = '\t'
           || c = '#') do
      if data.[!pos] = '#' then
        while !pos < String.length data && data.[!pos] <> '\n'
        do incr pos done
      else incr pos
    done;
    let s = !pos in
    while !pos < String.length data &&
          (let c = data.[!pos] in
           c <> ' ' && c <> '\n' && c <> '\r' && c <> '\t')
    do incr pos done;
    String.sub data s (!pos - s) in
  if token () <> "P6" then failwith "gate: reference must be PPM P6";
  let w = int_of_string (token ()) in
  let h = int_of_string (token ()) in
  let _maxv = token () in
  incr pos;
  { w; h; px = Bytes.of_string (String.sub data !pos (w*h*3)) }
let grey img x y =
  let o = (y * img.w + x) * 3 in
  0.299 *. float_of_int (Bytes.get_uint8 img.px o)
  +. 0.587 *. float_of_int (Bytes.get_uint8 img.px (o+1))
  +. 0.114 *. float_of_int (Bytes.get_uint8 img.px (o+2))
let edge_map img =
  let e = Array.make (img.w * img.h) false in
  for y = 1 to img.h - 2 do
    for x = 1 to img.w - 2 do
      let gx = grey img (x+1) (y-1) +. 2.*.grey img (x+1) y
               +. grey img (x+1) (y+1)
               -. grey img (x-1) (y-1) -. 2.*.grey img (x-1) y
               -. grey img (x-1) (y+1) in
      let gy = grey img (x-1) (y+1) +. 2.*.grey img x (y+1)
               +. grey img (x+1) (y+1)
               -. grey img (x-1) (y-1) -. 2.*.grey img x (y-1)
               -. grey img (x+1) (y-1) in
      if sqrt (gx*.gx +. gy*.gy) > 90. then e.(y*img.w+x) <- true
    done
  done; e
let edge_near edges img x y r =
  let found = ref false in
  for dy = -r to r do for dx = -r to r do
    let xx = x+dx and yy = y+dy in
    if xx >= 0 && xx < img.w && yy >= 0 && yy < img.h
       && edges.(yy*img.w+xx) then found := true
  done done; !found
let box_edge_support edges img (b : box2) =
  let x0 = int_of_float (b.x0 *. float_of_int img.w)
  and x1 = int_of_float (b.x1 *. float_of_int img.w)
  and y0 = int_of_float (b.y0 *. float_of_int img.h)
  and y1 = int_of_float (b.y1 *. float_of_int img.h) in
  let hit = ref 0 and tot = ref 0 in
  let sample x y = incr tot;
    if edge_near edges img x y 3 then incr hit in
  let x = ref x0 in
  while !x <= x1 do sample !x y0; sample !x y1; x := !x + 4 done;
  let y = ref y0 in
  while !y <= y1 do sample x0 !y; sample x1 !y; y := !y + 4 done;
  if !tot = 0 then 0. else float_of_int !hit /. float_of_int !tot

(* ---------- stage 3: sketch composition ----------------- *)
type part_score = { pname : string; score : float;
                    iou : float; edge : float; key : float;
                    refb : box2; projb : box2; redo : string }
let sketch_scores cam centre aspect img_opt matched =
  let edges = Option.map edge_map img_opt in
  List.map (fun m ->
    let pb = match project_box cam centre aspect m.modelb with
      | Some b -> b | None -> { x0=0.;y0=0.;x1=0.;y1=0. } in
    let i = iou2 m.refb pb and k = keypoint_score m.refb pb in
    let e = match edges, img_opt with
      | Some ed, Some img -> box_edge_support ed img pb
      | _ -> i (* no reference pixels: edge term = IoU *) in
    let score = 100. *. (0.55*.i +. 0.25*.e +. 0.20*.k) in
    let redo =
      if score >= gate_threshold then ""
      else
        let dx = ((m.refb.x0+.m.refb.x1) -. (pb.x0+.pb.x1))
                 /. 2. *. 100. in
        let dy = ((m.refb.y0+.m.refb.y1) -. (pb.y0+.pb.y1))
                 /. 2. *. 100. in
        let dw = ((m.refb.x1-.m.refb.x0) -. (pb.x1-.pb.x0))
                 *. 100. in
        let dh = ((m.refb.y1-.m.refb.y0) -. (pb.y1-.pb.y0))
                 *. 100. in
        Printf.sprintf
          "REDO %s: centre move %+.1f%% x, %+.1f%% y; \
           width %+.1f%%, height %+.1f%% (of image)"
          m.mname dx dy dw dh in
    { pname = m.mname; score; iou = i; edge = e; key = k;
      refb = m.refb; projb = pb; redo }) matched
let mean xs =
  List.fold_left (+.) 0. xs /. float_of_int (List.length xs)

(* ---------- stage 4/5: silhouette compare --------------- *)
let raster_tri w h (ax,ay) (bx,by) (cx,cy) mask =
  let x0 = max 0 (int_of_float (min ax (min bx cx) *. float_of_int w))
  and x1 = min (w-1)
    (int_of_float (max ax (max bx cx) *. float_of_int w))
  and y0 = max 0 (int_of_float (min ay (min by cy) *. float_of_int h))
  and y1 = min (h-1)
    (int_of_float (max ay (max by cy) *. float_of_int h)) in
  let den = (by-.cy)*.(ax-.cx) +. (cx-.bx)*.(ay-.cy) in
  if abs_float den > 1e-12 then
    for y = y0 to y1 do for x = x0 to x1 do
      let px = (float_of_int x +. 0.5) /. float_of_int w
      and py = (float_of_int y +. 0.5) /. float_of_int h in
      let a = ((by-.cy)*.(px-.cx) +. (cx-.bx)*.(py-.cy)) /. den in
      let b = ((cy-.ay)*.(px-.cx) +. (ax-.cx)*.(py-.cy)) /. den in
      if a >= 0. && b >= 0. && a +. b <= 1.
      then mask.(y*w+x) <- true
    done done
let model_mask cam centre aspect w h (matched : matched list) =
  let fr = frame_of cam centre in
  let mask = Array.make (w*h) false in
  List.iter (fun m ->
    List.iter (fun (p : part_in) ->
      List.iter (fun (a,b,c) ->
        match project cam fr aspect a, project cam fr aspect b,
              project cam fr aspect c with
        | Some a2, Some b2, Some c2 ->
            raster_tri w h a2 b2 c2 mask
        | _ -> ()) p.tris) m.tris) matched;
  mask
let ref_mask spec w h =
  let mask = Array.make (w*h) false in
  if spec.poly <> [] then begin
    (* scanline even-odd fill of the outline polygon *)
    let pts = Array.of_list spec.poly in
    let n = Array.length pts in
    for y = 0 to h - 1 do
      let py = (float_of_int y +. 0.5) /. float_of_int h in
      let xs = ref [] in
      for i = 0 to n - 1 do
        let (ax,ay) = pts.(i) and (bx,by) = pts.((i+1) mod n) in
        if (ay <= py && by > py) || (by <= py && ay > py) then
          xs := (ax +. (py -. ay) /. (by -. ay) *. (bx -. ax))
                :: !xs
      done;
      let xs = List.sort compare !xs in
      let rec fill = function
        | a :: b :: rest ->
            let x0 = max 0 (int_of_float (a *. float_of_int w))
            and x1 = min (w-1)
              (int_of_float (b *. float_of_int w)) in
            for x = x0 to x1 do mask.(y*w+x) <- true done;
            fill rest
        | _ -> () in
      fill xs
    done;
    (mask, "outline polygon")
  end else begin
    List.iter (fun (_, b) ->
      let x0 = max 0 (int_of_float (b.x0 *. float_of_int w))
      and x1 = min (w-1) (int_of_float (b.x1 *. float_of_int w))
      and y0 = max 0 (int_of_float (b.y0 *. float_of_int h))
      and y1 = min (h-1) (int_of_float (b.y1 *. float_of_int h)) in
      for y = y0 to y1 do for x = x0 to x1 do
        mask.(y*w+x) <- true
      done done) spec.parts;
    (mask, "union of part boxes (weak: add poly for a true outline)")
  end
let mask_iou a b =
  let inter = ref 0 and uni = ref 0 in
  Array.iteri (fun i v ->
    if v && b.(i) then incr inter;
    if v || b.(i) then incr uni) a;
  if !uni = 0 then 0. else float_of_int !inter /. float_of_int !uni
(* symmetric chamfer of mask boundaries, in normalised units *)
let boundary mask w h =
  let pts = ref [] in
  for y = 0 to h-1 do for x = 0 to w-1 do
    if mask.(y*w+x) &&
       (x = 0 || not mask.(y*w+x-1) || x = w-1
        || not mask.(y*w+x+1) || y = 0 || not mask.((y-1)*w+x)
        || y = h-1 || not mask.((y+1)*w+x))
    then pts := (float_of_int x /. float_of_int w,
                 float_of_int y /. float_of_int h) :: !pts
  done done; !pts
let chamfer_score a b w h =
  let pa = boundary a w h and pb = boundary b w h in
  if pa = [] || pb = [] then 0.
  else begin
    let step pts =
      let n = List.length pts in
      if n <= 800 then pts
      else List.filteri (fun i _ -> i mod (n/800+1) = 0) pts in
    let pa = step pa and pb = step pb in
    let nearest p pts =
      List.fold_left (fun acc q ->
        let dx = fst p -. fst q and dy = snd p -. snd q in
        min acc (sqrt (dx*.dx +. dy*.dy))) 1e9 pts in
    let d = (mean (List.map (fun p -> nearest p pb) pa)
             +. mean (List.map (fun p -> nearest p pa) pb)) /. 2. in
    max 0. (1. -. d /. 0.05)
  end
let silhouette_score cam centre aspect spec matched w h =
  let mm = model_mask cam centre aspect w h matched in
  let (rm, src) = ref_mask spec w h in
  let i = mask_iou mm rm and c = chamfer_score mm rm w h in
  (100. *. (0.7 *. i +. 0.3 *. c), i, c, src)

(* ---------- stage 6: material / UV / light scaffold ----- *)
type mat_suggest = { part : string; kind : string;
                     roughness : float; clearcoat : float;
                     uv : string; layers : string;
                     mean_rgb : float*float*float;
                     highlight : float; edge_density : float }
let uv_mode_of name (b : box3) =
  let (lx,ly,lz) = b.lo and (hx,hy,hz) = b.hi in
  let dx = hx-.lx and dy = hy-.ly and dz = hz-.lz in
  if abs_float (dx -. dy) < 0.25 *. max dx dy && dz > 0.3 *. dx
  then "cylindrical (lathe axis z)"
  else if dz < 0.2 *. max dx dy then "planar top"
  else if List.exists (fun s -> s = name)
            ["spout"; "handle"; "tube"; "arm"; "leg"]
  then "tube arc-length"
  else "triplanar / box"
let analyse_material spec matched img_opt =
  List.map (fun m ->
    let hint = Option.value
      (List.assoc_opt m.mname spec.mat_hint) ~default:[] in
    let (mr, mg, mb, hl, ed) = match img_opt with
      | None -> (0.8, 0.8, 0.8, 0., 0.)
      | Some img ->
          let x0 = max 0 (int_of_float
                    (m.refb.x0 *. float_of_int img.w))
          and x1 = min (img.w-1) (int_of_float
                    (m.refb.x1 *. float_of_int img.w))
          and y0 = max 0 (int_of_float
                    (m.refb.y0 *. float_of_int img.h))
          and y1 = min (img.h-1) (int_of_float
                    (m.refb.y1 *. float_of_int img.h)) in
          let sr = ref 0. and sg = ref 0. and sb = ref 0.
          and hi = ref 0 and n = ref 0 in
          let edges = edge_map img in
          let ec = ref 0 in
          for y = y0 to y1 do for x = x0 to x1 do
            let o = (y*img.w+x)*3 in
            let r = float_of_int (Bytes.get_uint8 img.px o) /. 255.
            and g = float_of_int (Bytes.get_uint8 img.px (o+1)) /. 255.
            and b = float_of_int (Bytes.get_uint8 img.px (o+2)) /. 255. in
            sr := !sr +. r; sg := !sg +. g; sb := !sb +. b;
            if r > 0.92 && g > 0.92 && b > 0.92 then incr hi;
            if edges.(y*img.w+x) then incr ec;
            incr n
          done done;
          let nf = max 1. (float_of_int !n) in
          (!sr/.nf, !sg/.nf, !sb/.nf,
           float_of_int !hi /. nf, float_of_int !ec /. nf) in
    let sat = max mr (max mg mb) -. min mr (min mg mb) in
    let kind = match List.assoc_opt "kind" hint with
      | Some k -> k ^ " (spec hint)"
      | None ->
          if hl > 0.01 && sat < 0.25 then "glazed ceramic / enamel?"
          else if hl > 0.02 then "glossy painted / plastic?"
          else if ed > 0.08 then "textured fabric / carved?"
          else if sat > 0.3 then "wood / coloured matte?"
          else "matte solid?" in
    { part = m.mname; kind;
      roughness = (if hl > 0.01 then 0.08
                   else if ed > 0.08 then 0.85 else 0.5);
      clearcoat = (if hl > 0.01 then 0.9 else 0.);
      uv = (match List.assoc_opt "uv" hint with
            | Some u -> u | None -> uv_mode_of m.mname m.modelb);
      layers = (match List.assoc_opt "layers" hint with
                | Some l -> l
                | None -> "base + pattern band(s) as separate shells");
      mean_rgb = (mr, mg, mb); highlight = hl;
      edge_density = ed }) matched
let analyse_light img_opt =
  match img_opt with
  | None -> "no reference pixels: light unknown"
  | Some img ->
      let sx = ref 0. and sy = ref 0. and sw = ref 0.
      and dark = ref 0 and n = ref 0 in
      for y = 0 to img.h - 1 do for x = 0 to img.w - 1 do
        let g = grey img x y /. 255. in
        if g > 0.9 then begin
          sx := !sx +. float_of_int x /. float_of_int img.w;
          sy := !sy +. float_of_int y /. float_of_int img.h;
          sw := !sw +. 1.
        end;
        if g < 0.15 then incr dark;
        incr n
      done done;
      if !sw = 0. then "no near-white highlights: soft/diffuse light?"
      else
        let hx = !sx /. !sw and hy = !sy /. !sw in
        Printf.sprintf
          "highlight centroid (%.2f,%.2f) -> key light %s %s; \
           dark fraction %.2f (shadow depth)"
          hx hy
          (if hx < 0.4 then "from left" else if hx > 0.6
           then "from right" else "frontal")
          (if hy < 0.4 then "above" else "low")
          (float_of_int !dark /. float_of_int !n)

(* ---------- pipeline ------------------------------------ *)
type stage = Sketch | Coarse | Detail | Material | All
let stage_of_string = function
  | "sketch" -> Some Sketch | "coarse" -> Some Coarse
  | "detail" -> Some Detail | "material" -> Some Material
  | "all" -> Some All | _ -> None
type result = { report : string; passed : bool;
                sketch : float; coarse : float;
                overlay : image option }
let draw_box img (b : box2) (r,g,bl) thick =
  let put x y =
    for dy = 0 to thick-1 do for dx = 0 to thick-1 do
      let xx = x+dx and yy = y+dy in
      if xx >= 0 && xx < img.w && yy >= 0 && yy < img.h then begin
        let o = (yy*img.w+xx)*3 in
        Bytes.set_uint8 img.px o r;
        Bytes.set_uint8 img.px (o+1) g;
        Bytes.set_uint8 img.px (o+2) bl
      end
    done done in
  let x0 = int_of_float (b.x0 *. float_of_int img.w)
  and x1 = int_of_float (b.x1 *. float_of_int img.w)
  and y0 = int_of_float (b.y0 *. float_of_int img.h)
  and y1 = int_of_float (b.y1 *. float_of_int img.h) in
  for x = x0 to x1 do put x y0; put x (y1-thick) done;
  for y = y0 to y1 do put x0 y; put (x1-thick) y done

let run ~stage ~spec ~model ~img =
  let buf = Buffer.create 2048 in
  let pr fmt = Printf.bprintf buf fmt in
  let matched = match_parts spec model in
  let absent = List.filter (fun (n, _) ->
    not (List.exists (fun m -> m.mname = n) matched)) spec.parts in
  List.iter (fun (n, _) ->
    pr "MISSING in model: %s\n" n) absent;
  List.iter (fun (n, _) ->
    pr "MISSING part in reference, not in model: %s\n" n)
    spec.missing;
  if matched = [] then failwith "gate: no named part in model";
  let aspect = match img with
    | Some i -> float_of_int i.w /. float_of_int i.h
    | None -> 4. /. 3. in
  (* 1 camera + 2 layout *)
  let (cam, centre, cam_iou) = fit_camera spec matched aspect in
  let (_, ext) = centre_of matched in
  pr "stage1 camera: fov=%.1f az=%.1f el=%.1f dist=%.2f \
      cx=%.3f cy=%.3f (fit IoU %.3f)\n"
    cam.fov cam.az cam.el cam.dist cam.cx cam.cy cam_iou;
  let (ex, ey, ez) = ext in
  pr "stage2 layout: centre=(%.3f,%.3f,%.3f) extent=%.3fx%.3fx%.3f\n"
    (let (a,_,_) = centre in a) (let (_,b,_) = centre in b)
    (let (_,_,c) = centre in c) ex ey ez;
  (match spec.anchor with
   | Some (pname, size, unit) ->
       (match List.find_opt (fun m -> m.mname = pname) matched with
        | Some m ->
            let (lx,_,_) = m.modelb.lo and (hx,_,_) = m.modelb.hi in
            let scale = size /. max 1e-9 (hx -. lx) in
            pr "stage2 scale: anchor %s width=%.3f%s -> \
                1 model unit = %.4f%s; object %.3fx%.3fx%.3f%s\n"
              pname size unit scale unit
              (ex*.scale) (ey*.scale) (ez*.scale) unit
        | None -> pr "stage2 scale: anchor %s not matched\n" pname)
   | None ->
       pr "stage2 scale: no anchor in spec (add anchor part=.. \
           size=.. unit=.. for real dimensions)\n");
  List.iter (fun m ->
    let (lx,ly,lz) = m.modelb.lo and (hx,hy,hz) = m.modelb.hi in
    pr "  box %-8s %.3fx%.3fx%.3f at (%.3f,%.3f,%.3f)\n"
      m.mname (hx-.lx) (hy-.ly) (hz-.lz)
      ((lx+.hx)/.2.) ((ly+.hy)/.2.) ((lz+.hz)/.2.)) matched;
  (* 3 sketch *)
  let scores = sketch_scores cam centre aspect img matched in
  List.iter (fun s ->
    pr "  %-8s score=%5.1f IoU=%.3f edge=%.3f key=%.3f \
        ref=[%.3f,%.3f,%.3f,%.3f] model=[%.3f,%.3f,%.3f,%.3f]\n"
      s.pname s.score s.iou s.edge s.key
      s.refb.x0 s.refb.y0 s.refb.x1 s.refb.y1
      s.projb.x0 s.projb.y0 s.projb.x1 s.projb.y1;
    if s.redo <> "" then pr "  %s\n" s.redo) scores;
  let sketch = mean (List.map (fun s -> s.score) scores) in
  let sketch_pass = sketch >= gate_threshold && absent = [] in
  pr "stage3 sketch: %.1f / %.0f gate: %s\n" sketch
    gate_threshold
    (if sketch_pass then "PASS -- proceed to coarse"
     else "FAIL -- redo composition, do not detail/render");
  let overlay = Option.map (fun i ->
    let o = { i with px = Bytes.copy i.px } in
    List.iter (fun s ->
      draw_box o s.refb (30,220,60) 3;
      draw_box o s.projb (255,40,40) 3) scores;
    List.iter (fun (_, b) -> draw_box o b (255,200,0) 3)
      spec.missing;
    o) img in
  let want s = stage = All || stage = s in
  let coarse = ref (-1.) and passed = ref sketch_pass in
  if want Coarse || want Detail then begin
    if not sketch_pass && stage = All then
      pr "stage4 coarse: BLOCKED by sketch gate\n"
    else begin
      let (cs, ci, cc, src) =
        silhouette_score cam centre aspect spec matched 320 240 in
      coarse := cs;
      pr "stage4 coarse: %.1f / %.0f gate: %s \
          (silhouette IoU=%.3f chamfer=%.3f, ref=%s)\n"
        cs gate_threshold
        (if cs >= gate_threshold then "PASS -- proceed to detail"
         else "FAIL -- redo coarse shape, do not detail/render")
        ci cc src;
      if stage = Coarse || stage = All then
        passed := sketch_pass && cs >= gate_threshold
    end
  end;
  if want Detail && (sketch_pass || stage = Detail) then begin
    let (ds, di, dc, _) =
      silhouette_score cam centre aspect spec matched 640 480 in
    pr "stage5 detail: %.1f (advisory, 95 line; IoU=%.3f \
        chamfer=%.3f)\n" ds di dc
  end;
  if want Material then begin
    pr "stage6 material/UV/light scaffold (semi-automatic, \
        accept/reject by eye):\n";
    List.iter (fun (s : mat_suggest) ->
      let (r,g,b) = s.mean_rgb in
      pr "  %-8s %s rough=%.2f clearcoat=%.2f uv=%s layers=%s \
          mean=(%.2f,%.2f,%.2f) highlight=%.3f edge=%.3f\n"
        s.part s.kind s.roughness s.clearcoat s.uv s.layers
        r g b s.highlight s.edge_density)
      (analyse_material spec matched img);
    pr "  light: %s\n" (analyse_light img);
    pr "  AO rule: contact/proximity only, never global\n"
  end;
  if stage = Sketch then passed := sketch_pass;
  { report = Buffer.contents buf; passed = !passed;
    sketch; coarse = !coarse; overlay }
