(* Multiview sketch compare: reference photo -> porcelain mask
   (wood/tray is R>>B, porcelain white/blue is not) inside a
   hand-set ROI, largest component, small-hole fill; our mask
   from wire render.  Raw + scale/translate-aligned silhouette
   IoU, CSG diff sheet (ref sketch | wire | diff).
   Usage: multiview_compare ref.ppm wire.ppm out.ppm x0 y0 x1 y1
   ROI normalised.  Pure OCaml, PPM in/out. *)

let read_ppm path =
  let ic = open_in_bin path in
  let tok () =
    let rec skip () =
      let c = input_char ic in
      if c = '#' then (ignore (input_line ic); skip ())
      else if c = ' ' || c = '\n' || c = '\r' || c = '\t' then skip ()
      else c in
    let b = Buffer.create 16 in
    Buffer.add_char b (skip ());
    let rec go () =
      let c = input_char ic in
      if c = ' ' || c = '\n' || c = '\r' || c = '\t' then ()
      else (Buffer.add_char b c; go ()) in
    go (); Buffer.contents b in
  if tok () <> "P6" then failwith ("not P6: " ^ path);
  let w = int_of_string (tok ()) and h = int_of_string (tok ()) in
  ignore (tok ());
  let data = Bytes.create (w * h * 3) in
  really_input ic data 0 (w * h * 3);
  close_in ic; (w, h, data)

let write_ppm path w h data =
  let oc = open_out_bin path in
  Printf.fprintf oc "P6\n%d %d\n255\n" w h;
  output_bytes oc data; close_out oc

let clamp255 v = max 0 (min 255 v)

let () =
  let ref_path = Sys.argv.(1) and wire_path = Sys.argv.(2)
  and out_path = Sys.argv.(3) in
  let view = Sys.argv.(4) in
  let (w, h, refd) = read_ppm ref_path in
  let (w2, h2, wired) = read_ppm wire_path in
  if w <> w2 || h <> h2 then failwith "size mismatch";
  let n = w * h in
  let px d i c = Char.code (Bytes.get d (i * 3 + c)) in
  (* edge sketch (Sobel on gray + blue-red opponent) *)
  let gray = Array.init n (fun i ->
    (px refd i 0 * 299 + px refd i 1 * 587 + px refd i 2 * 114) / 1000) in
  let blur src =
    let tmp = Array.make n 0 and dst = Array.make n 0 in
    for y = 0 to h - 1 do for x = 0 to w - 1 do
      let s = ref 0 in
      for k = -2 to 2 do
        s := !s + src.(y * w + max 0 (min (w - 1) (x + k))) done;
      tmp.(y * w + x) <- !s / 5
    done done;
    for y = 0 to h - 1 do for x = 0 to w - 1 do
      let s = ref 0 in
      for k = -2 to 2 do
        s := !s + tmp.(max 0 (min (h - 1) (y + k)) * w + x) done;
      dst.(y * w + x) <- !s / 5
    done done; dst in
  let bgray = blur (blur gray) in
  let bopp = blur (Array.init n (fun i -> px refd i 2 - px refd i 0 + 128)) in
  let sketch = Array.make n 255 in
  for y = 1 to h - 2 do for x = 1 to w - 2 do
    let i = y * w + x in
    let sob a =
      (abs (-a.(i-w-1) + a.(i-w+1) - 2*a.(i-1) + 2*a.(i+1)
            - a.(i+w-1) + a.(i+w+1))
       + abs (-a.(i-w-1) - 2*a.(i-w) - a.(i-w+1)
              + a.(i+w-1) + 2*a.(i+w) + a.(i+w+1))) / 4 in
    let e = max (sob bgray) (sob bopp) in
    sketch.(i) <- clamp255 (255 - max 0 (e - 10) * 4)
  done done;
  (* mask helpers *)
  let close_mask m r =
    let dil = Array.make n false and ero = Array.make n false in
    for y = 0 to h - 1 do for x = 0 to w - 1 do
      if m.(y*w+x) then
        for dy = -r to r do for dx = -r to r do
          let xx = x + dx and yy = y + dy in
          if xx >= 0 && xx < w && yy >= 0 && yy < h then
            dil.(yy*w+xx) <- true
        done done
    done done;
    for y = 0 to h - 1 do for x = 0 to w - 1 do
      let ok = ref true in
      for dy = -r to r do for dx = -r to r do
        let xx = x + dx and yy = y + dy in
        if xx < 0 || xx >= w || yy < 0 || yy >= h
           || not dil.(yy*w+xx) then ok := false
      done done;
      ero.(y*w+x) <- !ok
    done done; ero in
  let components m want =
    (* label components of pixels = want; return (lab, sizes, touch) *)
    let lab = Array.make n 0 in
    let sizes = ref [|0|] and touch = ref [|false|] in
    let stack = Array.make n 0 and cur = ref 0 in
    for start = 0 to n - 1 do
      if m.(start) = want && lab.(start) = 0 then begin
        incr cur;
        if !cur >= Array.length !sizes then begin
          sizes := Array.append !sizes (Array.make (Array.length !sizes) 0);
          touch := Array.append !touch (Array.make (Array.length !touch) false)
        end;
        let sp = ref 0 in
        stack.(0) <- start; lab.(start) <- !cur;
        while !sp >= 0 do
          let i = stack.(!sp) in decr sp;
          (!sizes).(!cur) <- (!sizes).(!cur) + 1;
          let x = i mod w and y = i / w in
          if x = 0 || y = 0 || x = w-1 || y = h-1 then
            (!touch).(!cur) <- true;
          let try_ j = if m.(j) = want && lab.(j) = 0 then
            (lab.(j) <- !cur; incr sp; stack.(!sp) <- j) in
          if x > 0 then try_ (i-1);
          if x < w-1 then try_ (i+1);
          if y > 0 then try_ (i-w);
          if y < h-1 then try_ (i+w)
        done
      end
    done; (lab, !sizes, !touch, !cur) in
  let largest m =
    let (lab, sizes, _, cur) = components m true in
    let best = ref 1 in
    for i = 2 to cur do
      if sizes.(i) > sizes.(!best) then best := i done;
    Array.init n (fun i -> lab.(i) = !best) in
  let fill_holes m max_hole =
    let (lab, sizes, touch, _) = components m false in
    Array.init n (fun i -> m.(i) ||
      (lab.(i) > 0 && not touch.(lab.(i)) && sizes.(lab.(i)) <= max_hole)) in
  (* reference silhouette: hand-traced polygon per view
     (semi-automatic, same calibre as sketch_compare;
     colour segmentation leaks wall/cloth/shadow) *)
  let (outer, hole) = match view with
    | "side" -> ([|
        (0.500,0.218); (0.525,0.232); (0.535,0.260); (0.525,0.288);
        (0.565,0.305); (0.615,0.330); (0.642,0.385); (0.630,0.410);
        (0.660,0.440); (0.740,0.375); (0.800,0.400); (0.814,0.470);
        (0.795,0.600); (0.735,0.690); (0.685,0.712);
        (0.655,0.805); (0.600,0.862); (0.405,0.862); (0.345,0.800);
        (0.315,0.720); (0.297,0.620); (0.250,0.590); (0.225,0.480);
        (0.205,0.410); (0.177,0.390); (0.195,0.375); (0.240,0.385);
        (0.265,0.460); (0.300,0.560); (0.300,0.500); (0.320,0.455);
        (0.365,0.430); (0.360,0.385); (0.395,0.335); (0.450,0.305);
        (0.475,0.295); (0.466,0.245); (0.485,0.222) |],
      [| (0.690,0.465); (0.750,0.430); (0.785,0.480); (0.775,0.590);
         (0.720,0.665); (0.685,0.640); (0.685,0.540) |])
    | "top" -> ([|
        (0.108,0.475); (0.135,0.455); (0.200,0.465); (0.255,0.500);
        (0.300,0.320); (0.380,0.235); (0.500,0.215); (0.620,0.240);
        (0.700,0.330); (0.710,0.470); (0.800,0.465); (0.875,0.490);
        (0.870,0.545); (0.800,0.565); (0.715,0.555); (0.700,0.680);
        (0.620,0.820); (0.500,0.865); (0.380,0.830); (0.300,0.700);
        (0.270,0.570); (0.200,0.545); (0.130,0.525) |],
      [| (0.725,0.500); (0.800,0.495); (0.845,0.515); (0.800,0.540);
         (0.725,0.535) |])
    | "front" -> ([|
        (0.485,0.225); (0.515,0.225); (0.530,0.260); (0.515,0.290);
        (0.600,0.315); (0.635,0.360); (0.630,0.405); (0.660,0.450);
        (0.700,0.580); (0.685,0.750); (0.620,0.845); (0.560,0.860);
        (0.440,0.860); (0.375,0.840); (0.315,0.740); (0.300,0.580);
        (0.335,0.455); (0.370,0.410); (0.365,0.360); (0.400,0.315);
        (0.485,0.290); (0.470,0.260) |], [||])
    | "bottom" -> ([|
        (0.115,0.500); (0.160,0.470); (0.200,0.480); (0.240,0.320);
        (0.340,0.205); (0.500,0.180); (0.660,0.210); (0.760,0.330);
        (0.780,0.470); (0.885,0.470); (0.890,0.530); (0.790,0.545);
        (0.750,0.700); (0.640,0.830); (0.500,0.860); (0.360,0.830);
        (0.250,0.690); (0.200,0.560); (0.150,0.545) |], [||])
    | v -> failwith ("unknown view " ^ v) in
  let in_poly poly fx fy =
    let inside = ref false in
    let m = Array.length poly in
    for i = 0 to m - 1 do
      let (x1, y1) = poly.(i) in
      let (x2, y2) = poly.((i + 1) mod m) in
      if (y1 > fy) <> (y2 > fy) then begin
        let xint = x1 +. (fy -. y1) /. (y2 -. y1) *. (x2 -. x1) in
        if fx < xint then inside := not !inside
      end
    done; !inside in
  let ref_mask = Array.make n false in
  for y = 0 to h - 1 do for x = 0 to w - 1 do
    let fx = float x /. float w and fy = float y /. float h in
    if in_poly outer fx fy && not (in_poly hole fx fy) then
      ref_mask.(y*w+x) <- true
  done done;
  let our0 = Array.init n (fun i ->
    let r = px wired i 0 and g = px wired i 1 and b = px wired i 2 in
    (r * 299 + g * 587 + b * 114) / 1000 < 232 || b - r > 12) in
  let our_mask = fill_holes (largest (close_mask our0 2)) 800 in
  let bbox m =
    let x0 = ref w and y0 = ref h and x1 = ref 0 and y1 = ref 0
    and cnt = ref 0 in
    for y = 0 to h - 1 do for x = 0 to w - 1 do
      if m.(y*w+x) then begin
        incr cnt;
        x0 := min !x0 x; x1 := max !x1 x;
        y0 := min !y0 y; y1 := max !y1 y
      end
    done done; (!x0, !y0, !x1, !y1, !cnt) in
  let (ax0, ay0, ax1, ay1, acnt) = bbox ref_mask in
  let (ox0, oy0, ox1, oy1, ocnt) = bbox our_mask in
  Printf.printf "ref bbox %.3f,%.3f-%.3f,%.3f area %d\n"
    (float ax0 /. float w) (float ay0 /. float h)
    (float ax1 /. float w) (float ay1 /. float h) acnt;
  Printf.printf "our bbox %.3f,%.3f-%.3f,%.3f area %d\n"
    (float ox0 /. float w) (float oy0 /. float h)
    (float ox1 /. float w) (float oy1 /. float h) ocnt;
  Printf.printf "bbox ratio ref w/h %.3f our w/h %.3f\n"
    (float (ax1-ax0) /. float (ay1-ay0))
    (float (ox1-ox0) /. float (oy1-oy0));
  let iou a b =
    let inter = ref 0 and union = ref 0 in
    for i = 0 to n - 1 do
      if a.(i) && b.(i) then incr inter;
      if a.(i) || b.(i) then incr union
    done;
    (float !inter /. float !union, !inter) in
  let (raw, inter) = iou ref_mask our_mask in
  Printf.printf "raw IoU %.4f CSG inter %d ref-only %d ours-only %d\n"
    raw inter (acnt - inter) (ocnt - inter);
  (* aligned: scale+translate our mask (stride-2 samples) *)
  let pts = ref [] in
  for y = 0 to h - 1 do for x = 0 to w - 1 do
    if our_mask.(y*w+x) && x mod 2 = 0 && y mod 2 = 0 then
      pts := (x, y) :: !pts
  done done;
  let pts = Array.of_list !pts in
  let ocx = float (ox0+ox1) /. 2. and ocy = float (oy0+oy1) /. 2. in
  let acx = float (ax0+ax1) /. 2. and acy = float (ay0+ay1) /. 2. in
  let score s dx dy =
    let hit = ref 0 in
    Array.iter (fun (x, y) ->
      let tx = int_of_float (acx +. dx +. (float x -. ocx) *. s) in
      let ty = int_of_float (acy +. dy +. (float y -. ocy) *. s) in
      if tx >= 0 && tx < w && ty >= 0 && ty < h && ref_mask.(ty*w+tx)
      then incr hit) pts;
    let inter_s = float !hit *. 4. *. s *. s in
    inter_s /. (float acnt +. float ocnt *. s *. s -. inter_s) in
  let s0 = float (ax1-ax0) /. float (ox1-ox0) in
  let best = ref (0., s0, 0., 0.) in
  let search slo shi sstep drange dstep cx cy =
    let s = ref slo in
    while !s <= shi do
      let dx = ref (cx -. drange) in
      while !dx <= cx +. drange do
        let dy = ref (cy -. drange) in
        while !dy <= cy +. drange do
          let sc = score !s !dx !dy in
          if sc > (let (b,_,_,_) = !best in b) then
            best := (sc, !s, !dx, !dy);
          dy := !dy +. dstep
        done; dx := !dx +. dstep
      done; s := !s +. sstep
    done in
  search (s0*.0.88) (s0*.1.12) 0.01 20. 4. 0. 0.;
  let (_, bs, bdx, bdy) = !best in
  search (bs-.0.012) (bs+.0.012) 0.002 4. 1. bdx bdy;
  let (aiou, bs, bdx, bdy) = !best in
  Printf.printf "aligned IoU %.4f scale %.3f dx %.0f dy %.0f\n"
    aiou bs bdx bdy;
  (* sheet: ref sketch | wire gray | CSG diff (raw) *)
  let sw = w * 3 in
  let sheet = Bytes.make (sw * h * 3) (Char.chr 255) in
  let put x y r g b =
    let i = (y * sw + x) * 3 in
    Bytes.set sheet i (Char.chr (clamp255 r));
    Bytes.set sheet (i+1) (Char.chr (clamp255 g));
    Bytes.set sheet (i+2) (Char.chr (clamp255 b)) in
  for y = 0 to h - 1 do for x = 0 to w - 1 do
    let i = y * w + x in
    let v = sketch.(i) in
    put x y v v v;
    let gr = (px wired i 0 * 299 + px wired i 1 * 587
              + px wired i 2 * 114) / 1000 in
    put (x + w) y gr gr gr;
    let faint = 255 - (255 - v) / 3 in
    let (r, g, b) = match (ref_mask.(i), our_mask.(i)) with
      | (true, true) -> (faint-30, faint-10, faint-30)
      | (true, false) -> (245, 120, 110)
      | (false, true) -> (110, 150, 245)
      | (false, false) -> (faint, faint, faint) in
    put (x + 2*w) y r g b
  done done;
  write_ppm out_path sw h sheet;
  Printf.printf "sheet %s\n" out_path
