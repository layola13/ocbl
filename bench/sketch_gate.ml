(* sketch_gate.ml -- sketch composition compare gate.
   Step 1 of modelling from a reference photo: spatial
   positioning + per-part bounding boxes ONLY.  No material,
   no lighting, no render -- if composition is wrong, detail
   work is wasted, so this gate runs first and fast.

   Inputs:
     argv1  reference spec (examples/teapot_sketch_ref.txt):
            hand-annotated normalised part boxes + initial
            camera estimate.  Semi-automatic by design:
            photo segmentation is NOT claimed.
     argv2  model part 3D bboxes, as printed by
            ./bob eval --scene model.pipe
     argv3  reference image as PPM P6 (ffmpeg-decoded)
     argv4  overlay PPM out (ref boxes green, model red)

   Method: search camera (fov, azimuth, elevation, distance,
   principal point) by coordinate descent maximising mean
   projected-bbox IoU against the reference boxes.  Then
   score: 0.55*bbox IoU + 0.25*edge support (model box
   perimeter pixels landing on reference Sobel edges)
   + 0.20*keypoint (box corner/centre agreement).
   Gate: >= 95 pass, else FAIL with per-part redo guidance
   (move/scale direction in % of image).  Exit 0 pass, 2 fail.

   Pure OCaml.  Build:
     ocamlopt -o /tmp/sketch_gate bench/sketch_gate.ml *)

type box2 = { x0 : float; y0 : float; x1 : float; y1 : float }
type box3 = { lo : float * float * float;
              hi : float * float * float }
type cam = { mutable fov : float; mutable az : float;
             mutable el : float; mutable dist : float;
             mutable cx : float; mutable cy : float }

let read_all path =
  let ic = open_in_bin path in
  let n = in_channel_length ic in
  let s = really_input_string ic n in
  close_in ic; s

let lines s = String.split_on_char '\n' s
let words s =
  String.split_on_char ' ' s
  |> List.filter (fun w -> w <> "" && w <> "\t")

let parse_spec path =
  let cam = { fov = 40.; az = 0.; el = 15.; dist = 1.5;
              cx = 0.5; cy = 0.5 } in
  let parts = ref [] and missing = ref [] and clipped = ref [] in
  List.iter (fun ln ->
    let ln = String.trim ln in
    if ln <> "" && ln.[0] <> '#' then
      match words ln with
      | "camera" :: kvs ->
          List.iter (fun kv ->
            match String.split_on_char '=' kv with
            | [k; v] ->
                let f = float_of_string v in
                (match k with
                 | "fov" -> cam.fov <- f | "az" -> cam.az <- f
                 | "el" -> cam.el <- f | "dist" -> cam.dist <- f
                 | "cx" -> cam.cx <- f | "cy" -> cam.cy <- f
                 | _ -> failwith ("sketch spec: bad camera key " ^ k))
            | _ -> failwith ("sketch spec: bad camera token " ^ kv)) kvs
      | ["part"; name; a; b; c; d] ->
          parts := (name, { x0 = float_of_string a;
                            y0 = float_of_string b;
                            x1 = float_of_string c;
                            y1 = float_of_string d }) :: !parts
      | ["missing"; name; a; b; c; d] ->
          missing := (name, { x0 = float_of_string a;
                              y0 = float_of_string b;
                              x1 = float_of_string c;
                              y1 = float_of_string d }) :: !missing
      (* clipped by the frame: drawn for verification, but
         excluded from camera search and scoring -- a
         frame-clipped box (e.g. a tray exiting the image)
         is not the part's true extent and would drag the
         camera fit *)
      | ["clipped"; name; a; b; c; d] ->
          clipped := (name, { x0 = float_of_string a;
                              y0 = float_of_string b;
                              x1 = float_of_string c;
                              y1 = float_of_string d }) :: !clipped
      | _ -> failwith ("sketch spec: cannot parse: " ^ ln))
    (lines (read_all path));
  (cam, List.rev !parts, List.rev !missing, List.rev !clipped)

(* "- body: F=.. bbox=[x,y,z]..[x,y,z]" *)
let parse_model path =
  let tbl = Hashtbl.create 32 in
  List.iter (fun ln ->
    match String.split_on_char ':' ln with
    | name :: _ when String.length name > 2 && name.[0] = '-' ->
        let name = String.trim (String.sub name 1
                                  (String.length name - 1)) in
        (try
           let i = String.index ln '[' in
           let nums =
             String.sub ln i (String.length ln - i)
             |> String.map (fun c ->
                  if c = '[' || c = ']' || c = ',' then ' '
                  else c)
             |> words
             |> List.filter_map (fun w ->
                  (* drop the ".." separator token *)
                  if w = ".." then None
                  else float_of_string_opt w) in
           (match nums with
            | [a;b;c;d;e;f] ->
                Hashtbl.replace tbl name
                  { lo = (a,b,c); hi = (d,e,f) }
            | _ -> ())
         with Not_found -> ())
    | _ -> ()) (lines (read_all path));
  tbl

let pi = Float.pi
let rad d = d *. pi /. 180.

(* Project a 3D box: sample corners + face centres (corners
   alone over-widen round parts), return normalised 2D box.
   Camera looks at the model bbox centre from az/el/dist. *)
let project_box cam centre aspect (b : box3) =
  let (cx3, cy3, cz3) = centre in
  let az = rad cam.az and el = rad cam.el in
  let eye = (cx3 +. cam.dist *. cos el *. sin az,
             cy3 -. cam.dist *. cos el *. cos az,
             cz3 +. cam.dist *. sin el) in
  let sub (a,b,c) (d,e,f) = (a-.d, b-.e, c-.f) in
  let dot (a,b,c) (d,e,f) = a*.d +. b*.e +. c*.f in
  let cross (a,b,c) (d,e,f) =
    (b*.f -. c*.e, c*.d -. a*.f, a*.e -. b*.d) in
  let norm v = let l = sqrt (dot v v) in
    if l < 1e-12 then (0.,0.,0.)
    else let (a,b,c) = v in (a/.l, b/.l, c/.l) in
  let fwd = norm (sub centre eye) in
  let right = norm (cross fwd (0.,0.,1.)) in
  let up = cross right fwd in
  let focal = 0.5 /. tan (rad cam.fov /. 2.) in
  let (lx,ly,lz) = b.lo and (hx,hy,hz) = b.hi in
  let mx = (lx+.hx)/.2. and my = (ly+.hy)/.2.
  and mz = (lz+.hz)/.2. in
  (* Visible silhouette box, not AABB corners: round parts
     (revolve/sweep) have no corner material; corners
     overstate height/width vs hand-annotated visible boxes.
     Sample the ellipsoid inscribed in the AABB. *)
  let rx = (hx-.lx)/.2. and ry = (hy-.ly)/.2.
  and rz = (hz-.lz)/.2. in
  let pts = ref [] in
  for i = 0 to 24 do
    let th = pi *. float_of_int i /. 24. in
    for j = 0 to 47 do
      let ph = 2. *. pi *. float_of_int j /. 48. in
      (* superellipsoid exponent: cylinder-like silhouette,
         not ellipsoid (too narrow) nor box (corner material) *)
      let f u = (if u < 0. then -1. else 1.) *. (abs_float u ** 0.55) in
      pts := (mx +. rx *. f (sin th *. cos ph),
              my +. ry *. f (sin th *. sin ph),
              mz +. rz *. f (cos th)) :: !pts
    done
  done;
  let pts = !pts in
  let proj = List.filter_map (fun p ->
    let d = sub p eye in
    let z = dot d fwd in
    if z <= 1e-6 then None
    else Some (cam.cx +. focal *. dot d right /. z /. aspect,
               cam.cy -. focal *. dot d up /. z)) pts in
  match proj with
  | [] -> None
  | (x,y) :: rest ->
      let (x0,y0,x1,y1) =
        List.fold_left (fun (a,b,c,d) (x,y) ->
          (min a x, min b y, max c x, max d y)) (x,y,x,y) rest in
      Some { x0; y0; x1; y1 }

let iou a b =
  let ix = max 0. (min a.x1 b.x1 -. max a.x0 b.x0) in
  let iy = max 0. (min a.y1 b.y1 -. max a.y0 b.y0) in
  let inter = ix *. iy in
  let area r = max 0. (r.x1-.r.x0) *. max 0. (r.y1-.r.y0) in
  let uni = area a +. area b -. inter in
  if uni <= 0. then 0. else inter /. uni

(* ---- reference PPM + Sobel edges ---- *)
let read_ppm path =
  let data = read_all path in
  let pos = ref 0 in
  let token () =
    while !pos < String.length data
          && (data.[!pos] = ' ' || data.[!pos] = '\n'
              || data.[!pos] = '\r' || data.[!pos] = '\t'
              || data.[!pos] = '#') do
      if data.[!pos] = '#' then
        while !pos < String.length data && data.[!pos] <> '\n'
        do incr pos done
      else incr pos
    done;
    let s = !pos in
    while !pos < String.length data
          && data.[!pos] <> ' ' && data.[!pos] <> '\n'
          && data.[!pos] <> '\r' && data.[!pos] <> '\t'
    do incr pos done;
    String.sub data s (!pos - s) in
  if token () <> "P6" then failwith "reference must be PPM P6";
  let w = int_of_string (token ()) in
  let h = int_of_string (token ()) in
  let _maxv = token () in
  incr pos; (* single whitespace after maxval *)
  (w, h, Bytes.of_string (String.sub data !pos (w*h*3)))

let edge_map w h img =
  let grey x y =
    let o = (y*w+x)*3 in
    0.299 *. float_of_int (Bytes.get_uint8 img o)
    +. 0.587 *. float_of_int (Bytes.get_uint8 img (o+1))
    +. 0.114 *. float_of_int (Bytes.get_uint8 img (o+2)) in
  let e = Array.make (w*h) false in
  for y = 1 to h-2 do
    for x = 1 to w-2 do
      let gx = grey (x+1) (y-1) +. 2.*.grey (x+1) y
               +. grey (x+1) (y+1)
               -. grey (x-1) (y-1) -. 2.*.grey (x-1) y
               -. grey (x-1) (y+1) in
      let gy = grey (x-1) (y+1) +. 2.*.grey x (y+1)
               +. grey (x+1) (y+1)
               -. grey (x-1) (y-1) -. 2.*.grey x (y-1)
               -. grey (x+1) (y-1) in
      if sqrt (gx*.gx +. gy*.gy) > 90. then e.(y*w+x) <- true
    done
  done;
  e

(* fraction of model-box perimeter samples with a reference
   edge within 3 px *)
let edge_support edges w h (b : box2) =
  let near x y =
    let found = ref false in
    for dy = -3 to 3 do
      for dx = -3 to 3 do
        let xx = x+dx and yy = y+dy in
        if xx >= 0 && xx < w && yy >= 0 && yy < h
           && edges.(yy*w+xx) then found := true
      done
    done; !found in
  let x0 = int_of_float (b.x0 *. float_of_int w)
  and x1 = int_of_float (b.x1 *. float_of_int w)
  and y0 = int_of_float (b.y0 *. float_of_int h)
  and y1 = int_of_float (b.y1 *. float_of_int h) in
  let hit = ref 0 and tot = ref 0 in
  let sample x y = incr tot; if near x y then incr hit in
  let step = 4 in
  let x = ref x0 in
  while !x <= x1 do sample !x y0; sample !x y1; x := !x + step done;
  let y = ref y0 in
  while !y <= y1 do sample x0 !y; sample x1 !y; y := !y + step done;
  if !tot = 0 then 0. else float_of_int !hit /. float_of_int !tot

let keypoint_score a b =
  let pts r =
    [ (r.x0,r.y0); (r.x1,r.y0); (r.x0,r.y1); (r.x1,r.y1);
      ((r.x0+.r.x1)/.2., (r.y0+.r.y1)/.2.) ] in
  let ds = List.map2 (fun (ax,ay) (bx,by) ->
    sqrt ((ax-.bx)**2. +. (ay-.by)**2.)) (pts a) (pts b) in
  let mean = List.fold_left (+.) 0. ds
             /. float_of_int (List.length ds) in
  max 0. (1. -. mean /. 0.25)

let draw_box img w h (b : box2) (r,g,bl) thick =
  let put x y =
    for dy = 0 to thick-1 do
      for dx = 0 to thick-1 do
        let xx = x+dx and yy = y+dy in
        if xx >= 0 && xx < w && yy >= 0 && yy < h then begin
          let o = (yy*w+xx)*3 in
          Bytes.set_uint8 img o r;
          Bytes.set_uint8 img (o+1) g;
          Bytes.set_uint8 img (o+2) bl
        end
      done
    done in
  let x0 = int_of_float (b.x0 *. float_of_int w)
  and x1 = int_of_float (b.x1 *. float_of_int w)
  and y0 = int_of_float (b.y0 *. float_of_int h)
  and y1 = int_of_float (b.y1 *. float_of_int h) in
  for x = x0 to x1 do put x y0; put x (y1-thick) done;
  for y = y0 to y1 do put x0 y; put (x1-thick) y done

let () =
  if Array.length Sys.argv <> 5 then begin
    Printf.eprintf
      "usage: sketch_gate REF_SPEC MODEL_BBOXES REF.ppm OVERLAY.ppm\n";
    exit 64
  end;
  let (cam, ref_parts, missing, clipped) = parse_spec Sys.argv.(1) in
  let model = parse_model Sys.argv.(2) in
  let (w, h, img) = read_ppm Sys.argv.(3) in
  let aspect = float_of_int w /. float_of_int h in
  (* model centre from the named parts only *)
  let named = List.filter_map (fun (n, rb) ->
    match Hashtbl.find_opt model n with
    | Some mb -> Some (n, rb, mb)
    | None -> Printf.printf "MISSING in model: %s\n%!" n; None)
    ref_parts in
  if named = [] then failwith "no named part found in model";
  let (lo, hi) =
    List.fold_left (fun ((lx,ly,lz),(hx,hy,hz)) (_,_,b) ->
      let (a,b2,c) = b.lo and (d,e,f) = b.hi in
      ((min lx a, min ly b2, min lz c),
       (max hx d, max hy e, max hz f)))
      ((1e30,1e30,1e30), (-1e30,-1e30,-1e30)) named in
  let (lx,ly,lz) = lo and (hx,hy,hz) = hi in
  (* camera targets the body when present: tray/table-sized
     parts would drag the centre off the subject *)
  let centre =
    match List.find_opt (fun (n,_,_) -> n = "body") named with
    | Some (_,_,b) ->
        let (a,b2,c) = b.lo and (d,e,f) = b.hi in
        ((a+.d)/.2., (b2+.e)/.2., (c+.f)/.2.)
    | None -> ((lx+.hx)/.2., (ly+.hy)/.2., (lz+.hz)/.2.) in
  let mean_iou () =
    let s = List.fold_left (fun acc (_, rb, mb) ->
      match project_box cam centre aspect mb with
      | Some pb -> acc +. iou rb pb | None -> acc) 0. named in
    s /. float_of_int (List.length named) in
  (* camera search: coordinate descent, shrinking steps *)
  let fields =
    [ ((fun () -> cam.fov), (fun v -> cam.fov <- v), 4.);
      ((fun () -> cam.az),  (fun v -> cam.az <- v), 4.);
      ((fun () -> cam.el),  (fun v -> cam.el <- v), 3.);
      ((fun () -> cam.dist),(fun v -> cam.dist <- v), 0.15);
      ((fun () -> cam.cx),  (fun v -> cam.cx <- v), 0.03);
      ((fun () -> cam.cy),  (fun v -> cam.cy <- v), 0.03) ] in
  let best = ref (mean_iou ()) in
  for _round = 1 to 60 do
    List.iter (fun (get, set, step0) ->
      let step = step0 /. (1. +. float_of_int _round /. 8.) in
      List.iter (fun dir ->
        let old = get () in
        set (old +. dir *. step);
        if cam.dist <= 0.05 || cam.fov < 28. || cam.fov > 45.
           || cam.el < 3. || cam.el > 16.
           || cam.az < -8. || cam.az > 8.
        then set old
        else begin
          let v = mean_iou () in
          if v > !best +. 1e-9 then best := v else set old
        end) [1.; -1.]) fields
  done;
  Printf.printf
    "camera estimate: fov=%.1f az=%.1f el=%.1f dist=%.2f cx=%.3f cy=%.3f\n"
    cam.fov cam.az cam.el cam.dist cam.cx cam.cy;
  Printf.printf "model centre=(%.3f,%.3f,%.3f) extent=(%.3f,%.3f,%.3f)\n"
    (let (a,_,_) = centre in a) (let (_,b,_) = centre in b)
    (let (_,_,c) = centre in c) (hx-.lx) (hy-.ly) (hz-.lz);
  let edges = edge_map w h img in
  let overlay = Bytes.copy img in
  let total = ref 0. in
  List.iter (fun (name, rb, mb) ->
    let pb = match project_box cam centre aspect mb with
      | Some b -> b | None -> { x0=0.;y0=0.;x1=0.;y1=0. } in
    let i = iou rb pb in
    let e = edge_support edges w h pb in
    let k = keypoint_score rb pb in
    (* box perimeter is not silhouette: a perfect box only
       lands part of its perimeter on photo edges (diagonal /
       curved parts far less).  Normalise by the reference
       box's own edge support: perfect box = 1. *)
    let e_ref = edge_support edges w h rb in
    let e = if e_ref <= 0.01 then e else min 1. (e /. e_ref) in
    let score = 100. *. (0.55*.i +. 0.25*.e +. 0.20*.k) in
    total := !total +. score;
    let (mlx,mly,mlz) = mb.lo and (mhx,mhy,mhz) = mb.hi in
    Printf.printf
      "%-8s score=%5.1f IoU=%.3f edge=%.3f key=%.3f 3Dbox=%.3fx%.3fx%.3f ref=[%.3f,%.3f,%.3f,%.3f] model=[%.3f,%.3f,%.3f,%.3f]\n"
      name score i e k (mhx-.mlx) (mhy-.mly) (mhz-.mlz)
      rb.x0 rb.y0 rb.x1 rb.y1 pb.x0 pb.y0 pb.x1 pb.y1;
    if score < 95. then begin
      let dx = ((rb.x0+.rb.x1) -. (pb.x0+.pb.x1)) /. 2. *. 100. in
      let dy = ((rb.y0+.rb.y1) -. (pb.y0+.pb.y1)) /. 2. *. 100. in
      let dw = ((rb.x1-.rb.x0) -. (pb.x1-.pb.x0)) *. 100. in
      let dh = ((rb.y1-.rb.y0) -. (pb.y1-.pb.y0)) *. 100. in
      Printf.printf
        "  REDO %s: centre move %+.1f%% x, %+.1f%% y; width %+.1f%%, height %+.1f%% (of image)\n"
        name dx dy dw dh
    end;
    draw_box overlay w h rb (30, 220, 60) 3;
    draw_box overlay w h pb (255, 40, 40) 3) named;
  List.iter (fun (name, rb) ->
    Printf.printf "MISSING part in reference, not in model: %s\n" name;
    draw_box overlay w h rb (255, 200, 0) 3) missing;
  List.iter (fun (name, rb) ->
    Printf.printf
      "CLIPPED part excluded from camera/score: %s ref=[%.3f,%.3f,%.3f,%.3f]\n"
      name rb.x0 rb.y0 rb.x1 rb.y1;
    draw_box overlay w h rb (255, 200, 0) 3) clipped;
  let overall = !total /. float_of_int (List.length named) in
  Printf.printf "OVERALL %.1f / 95 gate: %s\n" overall
    (if overall >= 95. then "PASS -- proceed to next step"
     else "FAIL -- redo composition, do not detail/render");
  let oc = open_out_bin Sys.argv.(4) in
  Printf.fprintf oc "P6\n%d %d\n255\n" w h;
  output_bytes oc overlay;
  close_out oc;
  exit (if overall >= 95. then 0 else 2)
