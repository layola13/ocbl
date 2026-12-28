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
