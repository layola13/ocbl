(* Calibrated multi-view measurements. PNG samples are data, not sRGB.
   The decoder is supplied by the host, keeping image IO in one place. *)
open Math
module C = Calibrate
module J = Json

let fail fmt = Printf.ksprintf failwith fmt
let number x =
  if Float.is_finite x then J.Number (Printf.sprintf "%.12g" x) else J.Null
let count n = J.Number (string_of_int n)
let metrics (m : C.metrics) =
  ["iou", number m.iou; "chamfer_px", number m.chamfer_px;
   "hausdorff_px", number m.hausdorff_px; "area_ratio", number m.area_ratio]

type raster = { w:int; h:int; pixels:bytes }
type plane = Mask | Depth | Normal

let read_binary path =
  let chan = open_in_bin path in
  Fun.protect ~finally:(fun () -> close_in_noerr chan)
    (fun () -> really_input_string chan (in_channel_length chan))

let read_png decode kind path =
  let data = Bytes.of_string (read_binary path) in
  if Bytes.length data < 33 || Bytes.sub_string data 0 8 <> "\x89PNG\r\n\x1a\n"
     || Bytes.sub_string data 12 4 <> "IHDR" || Bytes.get_uint8 data 28 <> 0
  then fail "%s: expected a non-interlaced PNG" path;
  let w = Int32.to_int (Bytes.get_int32_be data 16)
  and h = Int32.to_int (Bytes.get_int32_be data 20) in
  if w < 1 || h < 1 || w > 16384 || h > 16384 || w*h > 16777216 then
    fail "%s: invalid PNG size or over 16 MP" path;
  let bits = Bytes.get_uint8 data 24 and colour = Bytes.get_uint8 data 25 in
  (match kind with
   | Mask when bits = 8 && List.mem colour [0;2;4;6] -> ()
   | Normal when bits = 8 && List.mem colour [2;6] -> ()
   | Depth when bits = 16 && colour = 0 -> ()
   | Depth -> fail "%s: metric depth needs grayscale PNG16" path
   | Normal -> fail "%s: normals need RGB8 PNG" path
   | Mask -> fail "%s: use grayscale or RGB PNG8, no palette" path);
  match decode ?height16:(Some (kind = Depth)) data with
  | Some (iw,ih,pixels) when iw=w && ih=h -> {w;h;pixels}
  | _ -> fail "%s: unreadable PNG" path

let check_size a b =
  if a.w <> b.w || a.h <> b.h then
    fail "size mismatch: %dx%d vs %dx%d" a.w a.h b.w b.h

let region width height = function
  | None -> (0,0,width,height)
  | Some (x,y,w,h) when x >= 0 && y >= 0 && w > 0 && h > 0
                     && x <= width-w && y <= height-h -> (x,y,w,h)
  | _ -> fail "ROI must be x,y,width,height inside %dx%d" width height

let threshold image (x,y,w,h) t =
  if t < 0 || t > 255 then fail "threshold must be in 0..255";
  let m = C.mask_make w h in
  for row = 0 to h-1 do
    let start = (y+row)*image.w + x in
    for col = 0 to w-1 do
      m.px.(row*w+col) <- Bytes.get_uint8 image.pixels (3*(start+col)+1) > t
    done
  done;
  m

(* Reproduce a sheet comparison without resizing, registering, filling
   holes or touching the threshold values. Row-major, zero-based ROI. *)
let compare_sheets ~decode ~grid:(cols,rows) ~roi ~mask_min ~depth_min a b =
  let mask = read_png decode Mask a and depth = read_png decode Mask b in
  check_size mask depth;
  if cols < 1 || rows < 1 || cols > mask.w || rows > mask.h ||
     cols*rows > 4096 || mask.w mod cols <> 0 || mask.h mod rows <> 0 then
    fail "grid must divide both image dimensions (at most 4096 tiles)";
  let tw = mask.w/cols and th = mask.h/rows in
  let x,y,w,h = region tw th roi in
  let sum = ref 0. in
  let tiles = List.init (cols*rows) (fun i ->
    let r = (x+i mod cols*tw, y+i/cols*th, w,h) in
    let reference = threshold mask r mask_min and candidate = threshold depth r depth_min in
    let n = C.mask_count reference and m = C.mask_count candidate in
    if n = 0 && m = 0 then fail "tile %d: empty union" (i+1);
    let s = C.contour_metrics ~reference ~candidate in
    sum := !sum +. s.iou;
    J.Object (["tile",count (i+1); "mask_pixels",count n; "depth_pixels",count m]
              @ metrics s)) in
  J.Object ["tile_size", J.Array [count tw;count th];
            "roi",J.Array (List.map count [x;y;w;h]);
            "mask_threshold",count mask_min; "depth_threshold",count depth_min;
            "mean_iou",number (!sum /. float (cols*rows)); "tiles",J.Array tiles]

type view = {
  name : string;
  holdout : bool;
  cam : Gaussian.camera;
  width : int; height : int;
  x0 : int; y0 : int;
  mask : C.mask;
  edge : C.contour;
  depth : (bytes * float) option;
  normal : bytes option;
  landmarks : (int * float * float) list;
}

(* Each view uses a fixed pixel frame. ROI restricts the measurements,
   never the camera projection. Optional tiles share a decoded sheet. *)
let load_views ~decode ~nv path =
  let dir = Filename.dirname path in
  let cache = Hashtbl.create 8 and pixels = ref 0 in
  let image kind file =
    let p = if Filename.is_relative file then Filename.concat dir file else file in
    match Hashtbl.find_opt cache (kind,p) with
    | Some a -> a
    | None ->
        let a = read_png decode kind p in
        pixels := !pixels + a.w*a.h;
        if !pixels > 64_000_000 then fail "over 64 MP of reference images";
        Hashtbl.add cache (kind,p) a; a in
  let get f key v = match f v with
    | Some x -> x | None -> fail "invalid %s" key in
  let num key v =
    let x = get J.as_float key v in
    if not (Float.is_finite x) then fail "non-finite %s" key;
    x in
  let int = get J.as_int in
  let text = get J.as_string in
  let list = get J.as_array in
  let point k v = match list k v with
    | [a;b;c] -> v3 (num k a) (num k b) (num k c)
    | _ -> fail "expected %s [x,y,z]" k in
  let view idx j =
    let opt k f = Option.map (f k) (J.find k j) in
    let req k f = match opt k f with
      | Some v -> v | None -> fail "missing %s" k in
    let default k f v = Option.value (opt k f) ~default:v in
    let name = default "name" text (string_of_int (idx+1)) in
    let holdout = default "holdout" (get J.as_bool) false in
    let img = image Mask (req "mask" text) in
    let cols,rows,index = match opt "tile" list with
      | None -> 1,1,1
      | Some [a;b;c] -> int "columns" a, int "rows" b, int "tile index" c
      | _ -> fail "expected tile [columns,rows,index]" in
    if cols<1 || rows<1 || cols>img.w || rows>img.h || index<1 || index>cols*rows
       || img.w mod cols <> 0 || img.h mod rows <> 0 then fail "bad tile";
    let width = img.w/cols and height = img.h/rows in
    let tx = (index-1) mod cols * width and ty = (index-1)/cols * height in
    let roi = match opt "roi" list with
      | None -> None
      | Some [a;b;c;d] ->
          let i = int "roi" in Some (i a, i b, i c, i d)
      | _ -> fail "expected roi [x,y,w,h]" in
    let x0,y0,w,h = region width height roi in
    let mask = threshold img (tx+x0,ty+y0,w,h) (default "threshold" int 128) in
    if C.mask_count mask = 0 then fail "empty reference mask";
    let pos = req "pos" point and look = req "look" point in
    if len (sub pos look) < 1e-8 then fail "pos equals look";
    let fov_deg, ortho_h = match opt "fov" num,opt "ortho_h" num with
      | Some f,None when f>0. && f<180. -> f,0.
      | None,Some h when h>0. -> 60.,h
      | _ -> fail "give either fov (0..180 exclusive) or positive ortho_h" in
    let cam = Gaussian.camera_of ~pos ~look ~fov_deg ~ortho_h ~h:height in
    let plane kind stride file =
      let src = image kind file in
      check_size img src;
      let data = Bytes.create (w*h*stride) in
      for y=0 to h-1 do
        Bytes.blit src.pixels (((ty+y0+y)*img.w+tx+x0)*stride)
          data (y*w*stride) (w*stride)
      done; data in
    let depth = match opt "depth" text,opt "depth_scale" num with
      | None,None -> None
      | Some file,Some s when s>0. -> Some (plane Depth 2 file,s)
      | _ -> fail "depth requires a positive depth_scale in model units/sample" in
    let normal = Option.map (plane Normal 3) (opt "normal" text) in
    let landmarks = List.map (function
      | J.Array [id;u;v] ->
          let i = int "vertex" id in
          let u = num "u" u and v = num "v" v in
          if i<0 || i>=nv || u<0. || u>=float width || v<0. || v>=float height
          then fail "landmark outside mesh or image";
          i,u,v
      | _ -> fail "expected landmark [vertex,u,v]") (default "landmarks" list []) in
    {name;holdout;cam;width;height;x0;y0;mask;edge=C.contour mask;
     depth;normal;landmarks} in
  let json = J.parse_exn (read_binary path) in
  match J.find "views" json with
  | Some (J.Array (_::_ as views)) when List.length views <= 128 ->
      List.mapi (fun i j ->
        try view i j with Failure msg | Sys_error msg ->
          fail "view %d: %s" (i+1) msg) views
  | _ -> fail "expected 1..128 views in manifest"

let units_per_px v z =
  if v.cam.ortho_h > 0. then v.cam.ortho_h /. float v.height
  else z /. v.cam.focal_px

let project v p =
  let q = sub p v.cam.pos in
  let z = dot v.cam.fwd q in
  let s = units_per_px v z in
  float v.width *. 0.5 +. dot q v.cam.right /. s,
  float v.height *. 0.5 -. dot q v.cam.up /. s, z

let screen_delta v z dx dy =
  mul (sub (mul v.cam.right dx) (mul v.cam.up dy)) (units_per_px v z)

let unproject v u y z =
  let local = screen_delta v z (u -. float v.width *. 0.5)
      (y -. float v.height *. 0.5) in
  add v.cam.pos (add local (mul v.cam.fwd z))

let face_vector vs (a,b,c) = cross (sub vs.(b) vs.(a)) (sub vs.(c) vs.(a))

let camera_normal v n =
  v3 (dot n v.cam.right) (dot n v.cam.up) (-.dot n v.cam.fwd)

type measurement = {
  contour : C.metrics;
  depth_n : int; depth_rmse : float;
  normal_n : int; normal_deg : float;
  landmark_n : int; landmark_rmse : float;
}

let measurement_json v m =
  let observed n x = if n=0 then J.Null else number x in
  J.Object (["view",J.String v.name; "holdout",J.Bool v.holdout] @
    metrics m.contour @
    ["depth_n",count m.depth_n; "depth_rmse",observed m.depth_n m.depth_rmse;
     "normal_n",count m.normal_n; "normal_deg",observed m.normal_n m.normal_deg;
     "landmark_n",count m.landmark_n;
     "landmark_rmse_px",observed m.landmark_n m.landmark_rmse])

(* Only the closest triangle receives a pixel residual. Convert pixel
   centres to points using camera-forward Z, not Euclidean ray length. *)
let measure ?surface ?anchor vs tris packed faces v =
  let w = v.mask.w and h = v.mask.h in
  let ids,z = Gaussian.raster_buffers packed faces [||] v.cam
      ~w:v.width ~h:v.height ~bg:zero in
  let pixel x y = (y+v.y0)*v.width + x+v.x0 in
  let id p = Int32.to_int (Bytes.get_int32_ne ids (4*p)) - 1 in
  let cand = C.mask_make w h in
  let nd = ref 0 and dz2 = ref 0. and nn = ref 0 and angles = ref 0. in
  let centre x y = float (x+v.x0) +. 0.5, float (y+v.y0) +. 0.5 in
  for y=0 to h-1 do for x=0 to w-1 do
    let i = y*w+x and p = pixel x y in
    let t = id p in
    cand.px.(i) <- t>=0;
    if t>=0 && v.mask.px.(i) then begin
      (match v.depth with
       | None -> ()
       | Some (data,s) ->
           let raw = Bytes.get_uint16_be data (2*i) in
           if raw <> 0 then begin
             let target = float raw *. s in
             incr nd; dz2 := !dz2 +. (target -. z.(p)) ** 2.;
             match surface with
             | None -> ()
             | Some f ->
                 let u,row = centre x y in
                 let hit = unproject v u row z.(p) in
                 f tris.(t) hit (sub (unproject v u row target) hit) 1.
           end);
      (match v.normal with
       | None -> ()
       | Some data ->
           let channel k = float (Bytes.get_uint8 data (i*3+k)) /. 127.5 -. 1. in
           let target = v3 (channel 0) (channel 1) (channel 2) in
           if len2 target > 0.01 then begin
             let actual = camera_normal v (norm (face_vector vs tris.(t))) in
             let cosine = dot actual (norm target) in
             angles := !angles +. acos (max (-1.) (min 1. cosine)); incr nn
           end)
    end
  done done;
  let on_pair = Option.map (fun f x y u row ->
    let p = pixel x y in
    let cx,cy = centre x y in
    f tris.(id p) (unproject v cx cy z.(p))
      (screen_delta v z.(p) (float (u-x)) (float (row-y))) 4.) surface in
  let contour = C.match_contours ?on_pair ~reference:v.mask ~candidate:cand
      v.edge (C.contour cand) in
  let lm2 = List.fold_left (fun acc (i,u,y) ->
    let a,b,z = project v vs.(i) in
    let dx = u-.a and dy = y-.b in
    Option.iter (fun f -> f i (screen_delta v z dx dy)) anchor;
    acc +. dx*.dx +. dy*.dy) 0. v.landmarks in
  let landmark_n = List.length v.landmarks in
  let mean x n = x /. float (max 1 n) in
  {contour;depth_n= !nd;depth_rmse=sqrt (mean !dz2 !nd);
   normal_n= !nn;normal_deg=mean !angles !nn *. 180. /. pi;
   landmark_n;landmark_rmse=sqrt (mean lm2 landmark_n)}
