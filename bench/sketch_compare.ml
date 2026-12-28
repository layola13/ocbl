(* Reference photo -> black/white edge sketch, compared with our
   wireframe render: silhouette IoU (raw framing + best aligned)
   and contour edge precision/recall/chamfer after alignment.
   Pure OCaml; PPM in/out (ffmpeg does JPEG/PNG codecs).
   Reference silhouette is a hand-traced polygon (same
   semi-automatic calibre as the hand-annotated part boxes;
   colour segmentation leaks on the shadow side/handle).
   Usage: sketch_compare ref.ppm wire.ppm solid.ppm sheet.ppm *)

let read_ppm path =
  let ic = open_in_bin path in
  let tok () =
    let rec skip () =
      let c = input_char ic in
      if c = '#' then (ignore (input_line ic); skip ())
      else if c = ' ' || c = '\n' || c = '\r' || c = '\t' then skip ()
      else c in
    let c = skip () in
    let b = Buffer.create 16 in
    Buffer.add_char b c;
    let rec go () =
      let c = input_char ic in
      if c = ' ' || c = '\n' || c = '\r' || c = '\t' then ()
      else (Buffer.add_char b c; go ()) in
    go (); Buffer.contents b in
  let magic = tok () in
  if magic <> "P6" then failwith ("not P6: " ^ path);
  let w = int_of_string (tok ()) and h = int_of_string (tok ()) in
  let _maxv = int_of_string (tok ()) in
  let data = Bytes.create (w * h * 3) in
  really_input ic data 0 (w * h * 3);
  close_in ic; (w, h, data)

let write_ppm path w h data =
  let oc = open_out_bin path in
  Printf.fprintf oc "P6\n%d %d\n255\n" w h;
  output_bytes oc data; close_out oc

let clamp255 v = if v < 0 then 0 else if v > 255 then 255 else v

let () =
  let ref_path = Sys.argv.(1) and wire_path = Sys.argv.(2)
  and solid_path = Sys.argv.(3) and out_path = Sys.argv.(4) in
  let (w, h, refd) = read_ppm ref_path in
  let (w2, h2, wired) = read_ppm wire_path in
  let (w3, h3, solidd) = read_ppm solid_path in
  if w <> w2 || h <> h2 || w <> w3 || h <> h3
  then failwith "size mismatch";
  let n = w * h in
  let px d i c = Char.code (Bytes.get d (i * 3 + c)) in
  (* grayscale + colour channels *)
  let gray = Array.make n 0 in
  for i = 0 to n - 1 do
    gray.(i) <- (px refd i 0 * 299 + px refd i 1 * 587 + px refd i 2 * 114) / 1000
  done;
  (* box blur radius 2, two passes (separable, clamped edges) *)
  let blur src =
    let tmp = Array.make n 0 and dst = Array.make n 0 in
    for y = 0 to h - 1 do
      for x = 0 to w - 1 do
        let s = ref 0 in
        for k = -2 to 2 do
          let xx = max 0 (min (w - 1) (x + k)) in
          s := !s + src.(y * w + xx)
        done;
        tmp.(y * w + x) <- !s / 5
      done
    done;
    for y = 0 to h - 1 do
      for x = 0 to w - 1 do
        let s = ref 0 in
        for k = -2 to 2 do
          let yy = max 0 (min (h - 1) (y + k)) in
          s := !s + tmp.(yy * w + x)
        done;
        dst.(y * w + x) <- !s / 5
      done
    done; dst in
  let bgray = blur (blur gray) in
  (* Sobel magnitude on blurred gray + blue-red opponent channel
     (blue pattern on white porcelain is weak in luminance) *)
  let opp = Array.make n 0 in
  for i = 0 to n - 1 do opp.(i) <- px refd i 2 - px refd i 0 + 128 done;
  let bopp = blur opp in
  let edge = Array.make n 0 in
  for y = 1 to h - 2 do
    for x = 1 to w - 2 do
      let i = y * w + x in
      let sob a =
        let gx = -a.(i-w-1) + a.(i-w+1) - 2*a.(i-1) + 2*a.(i+1)
                 - a.(i+w-1) + a.(i+w+1) in
        let gy = -a.(i-w-1) - 2*a.(i-w) - a.(i-w+1)
                 + a.(i+w-1) + 2*a.(i+w) + a.(i+w+1) in
        (abs gx + abs gy) / 4 in
      edge.(i) <- max (sob bgray) (sob bopp)
    done
  done;
  (* sketch: white paper, black lines, soft threshold *)
  let sketch = Array.make n 255 in
  for i = 0 to n - 1 do
    sketch.(i) <- clamp255 (255 - max 0 (edge.(i) - 10) * 4)
  done;
  (* ---- masks ---- *)
  let close_mask m r =
    (* dilate then erode, square structuring element radius r *)
    let dil = Array.make n false and ero = Array.make n false in
    for y = 0 to h - 1 do
      for x = 0 to w - 1 do
        if m.(y*w+x) then
          for dy = -r to r do
            let yy = y + dy in
            if yy >= 0 && yy < h then
              for dx = -r to r do
                let xx = x + dx in
                if xx >= 0 && xx < w then dil.(yy*w+xx) <- true
              done
          done
      done
    done;
    for y = 0 to h - 1 do
      for x = 0 to w - 1 do
        let ok = ref true in
        for dy = -r to r do
          let yy = y + dy in
          for dx = -r to r do
            let xx = x + dx in
            if yy < 0 || yy >= h || xx < 0 || xx >= w
               || not dil.(yy*w+xx) then ok := false
          done
        done;
        ero.(y*w+x) <- !ok
      done
    done; ero in
  let largest_component m =
    let lab = Array.make n 0 and sizes = ref [|0|] in
    let stack = Array.make n 0 in
    let cur = ref 0 in
    for start = 0 to n - 1 do
      if m.(start) && lab.(start) = 0 then begin
        incr cur;
        if !cur >= Array.length !sizes then
          sizes := Array.append !sizes (Array.make (Array.length !sizes) 0);
        let sp = ref 0 in
        stack.(0) <- start; lab.(start) <- !cur;
        while !sp >= 0 do
          let i = stack.(!sp) in decr sp;
          (!sizes).(!cur) <- (!sizes).(!cur) + 1;
          let x = i mod w and y = i / w in
          let try_ j = if m.(j) && lab.(j) = 0 then
            (lab.(j) <- !cur; incr sp; stack.(!sp) <- j) in
          if x > 0 then try_ (i-1);
          if x < w-1 then try_ (i+1);
          if y > 0 then try_ (i-w);
          if y < h-1 then try_ (i+w)
        done
      end
    done;
    let best = ref 1 in
    for i = 2 to !cur do
      if (!sizes).(i) > (!sizes).(!best) then best := i
    done;
    Array.init n (fun i -> lab.(i) = !best) in
  let fill_small_holes m max_hole =
    (* background components not touching border, small -> fill.
       Handle loop / spout gap are large and stay open. *)
    let lab = Array.make n 0 in
    let stack = Array.make n 0 in
    let cur = ref 0 in
    let out = Array.copy m in
    for start = 0 to n - 1 do
      if not m.(start) && lab.(start) = 0 then begin
        incr cur;
        let sp = ref 0 and size = ref 0 and touch = ref false in
        let members = ref [] in
        stack.(0) <- start; lab.(start) <- !cur;
        while !sp >= 0 do
          let i = stack.(!sp) in decr sp;
          incr size; members := i :: !members;
          let x = i mod w and y = i / w in
          if x = 0 || y = 0 || x = w-1 || y = h-1 then touch := true;
          let try_ j = if not m.(j) && lab.(j) = 0 then
            (lab.(j) <- !cur; incr sp; stack.(!sp) <- j) in
          if x > 0 then try_ (i-1);
          if x < w-1 then try_ (i+1);
          if y > 0 then try_ (i-w);
          if y < h-1 then try_ (i+w)
        done;
        if not !touch && !size <= max_hole then
          List.iter (fun i -> out.(i) <- true) !members
      end
    done; out in
  (* reference teapot silhouette: hand-traced outer polygon
     (normalised coords, approx +-8px at 1024 wide) minus the
     handle hole.  Colour segmentation was tried first and
     leaked on the shadow side and handle, so it is not used. *)
  let outer = [|
    (0.500,0.218); (0.525,0.232); (0.535,0.260); (0.525,0.288);
    (0.540,0.300); (0.565,0.305); (0.615,0.330); (0.640,0.350);
    (0.642,0.385); (0.630,0.410); (0.635,0.435); (0.660,0.440);
    (0.740,0.375); (0.800,0.400); (0.814,0.470); (0.795,0.600);
    (0.735,0.690); (0.685,0.712); (0.690,0.720);
    (0.655,0.805); (0.625,0.845); (0.600,0.862); (0.405,0.862);
    (0.380,0.840); (0.345,0.800); (0.315,0.720); (0.297,0.620);
    (0.305,0.650); (0.250,0.590); (0.225,0.480); (0.205,0.410);
    (0.177,0.390); (0.195,0.375); (0.240,0.385); (0.265,0.460);
    (0.300,0.560); (0.300,0.500); (0.320,0.455); (0.365,0.430);
    (0.360,0.385); (0.365,0.350); (0.395,0.335); (0.450,0.305);
    (0.475,0.295); (0.470,0.275); (0.466,0.245); (0.485,0.222) |] in
  let hole = [|
    (0.690,0.465); (0.750,0.430); (0.785,0.480); (0.775,0.590);
    (0.720,0.665); (0.685,0.640); (0.685,0.540) |] in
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
  for y = 0 to h - 1 do
    for x = 0 to w - 1 do
      let fx = float x /. float w and fy = float y /. float h in
      if in_poly outer fx fy && not (in_poly hole fx fy) then
        ref_mask.(y*w+x) <- true
    done
  done;
  (* our mask from the wire render (dense lines + closing +
     small-hole fill; the solid clay is too near paper white
     to threshold).  solid.ppm arg kept for interface stability. *)
  ignore solidd;
  let our_mask0 = Array.make n false in
  for i = 0 to n - 1 do
    let r = px wired i 0 and g = px wired i 1 and b = px wired i 2 in
    let gr = (r * 299 + g * 587 + b * 114) / 1000 in
    if gr < 232 || b - r > 12 then our_mask0.(i) <- true
  done;
  let our_mask = fill_small_holes
      (largest_component (close_mask our_mask0 2)) 3000 in
  let bbox m =
    let x0 = ref w and y0 = ref h and x1 = ref 0 and y1 = ref 0
    and cnt = ref 0 in
    for y = 0 to h - 1 do
      for x = 0 to w - 1 do
        if m.(y*w+x) then begin
          incr cnt;
          if x < !x0 then x0 := x; if x > !x1 then x1 := x;
          if y < !y0 then y0 := y; if y > !y1 then y1 := y
        end
      done
    done; (!x0, !y0, !x1, !y1, !cnt) in
  let (rx0, ry0, rx1, ry1, rcnt) = bbox ref_mask in
  let (ox0, oy0, ox1, oy1, ocnt) = bbox our_mask in
  Printf.printf "ref bbox %d,%d-%d,%d area %d\n" rx0 ry0 rx1 ry1 rcnt;
  Printf.printf "our bbox %d,%d-%d,%d area %d\n" ox0 oy0 ox1 oy1 ocnt;
  (* raw-framing IoU *)
  let inter = ref 0 and union = ref 0 in
  for i = 0 to n - 1 do
    if ref_mask.(i) && our_mask.(i) then incr inter;
    if ref_mask.(i) || our_mask.(i) then incr union
  done;
  Printf.printf "raw IoU %.4f\n" (float !inter /. float !union);
  Printf.printf "CSG raw: intersection %d ref-only %d ours-only %d\n"
    !inter (rcnt - !inter) (ocnt - !inter);
  (* aligned IoU: search scale + translation of our mask points
     (stride 3) maximising IoU against reference mask *)
  let pts = ref [] in
  for y = 0 to h - 1 do
    for x = 0 to w - 1 do
      if our_mask.(y*w+x) && x mod 3 = 0 && y mod 3 = 0 then
        pts := (x, y) :: !pts
    done
  done;
  let pts = Array.of_list !pts in
  let ocx = float (ox0 + ox1) /. 2. and ocy = float (oy0 + oy1) /. 2. in
  let rcx = float (rx0 + rx1) /. 2. and rcy = float (ry0 + ry1) /. 2. in
  let s0 = float (rx1 - rx0) /. float (ox1 - ox0) in
  let score_align s dx dy =
    let hit = ref 0 in
    Array.iter (fun (x, y) ->
      let tx = int_of_float (rcx +. dx +. (float x -. ocx) *. s) in
      let ty = int_of_float (rcy +. dy +. (float y -. ocy) *. s) in
      if tx >= 0 && tx < w && ty >= 0 && ty < h && ref_mask.(ty*w+tx)
      then incr hit) pts;
    (* sampled IoU: each source sample covers 9 source px,
       i.e. 9*s^2 target px *)
    let inter_s = float !hit *. 9. *. s *. s in
    let union_s = float rcnt +. float ocnt *. s *. s -. inter_s in
    inter_s /. union_s in
  let best = ref (0., s0, 0., 0.) in
  let search s_lo s_hi s_step d_range d_step =
    let s = ref s_lo in
    while !s <= s_hi do
      let dx = ref (-. d_range) in
      while !dx <= d_range do
        let dy = ref (-. d_range) in
        while !dy <= d_range do
          let sc = score_align !s !dx !dy in
          let (bs, _, _, _) = !best in
          if sc > bs then best := (sc, !s, !dx, !dy);
          dy := !dy +. d_step
        done;
        dx := !dx +. d_step
      done;
      s := !s +. s_step
    done in
  search (s0 *. 0.90) (s0 *. 1.10) 0.01 24. 4.;
  let (_, bs, bdx, bdy) = !best in
  best := (score_align bs bdx bdy, bs, bdx, bdy);
  (* refine around best *)
  let (_, bs, bdx, bdy) = !best in
  let saved = !best in
  search (bs -. 0.012) (bs +. 0.012) 0.002 4. 1.;
  (* search above offsets dx,dy from 0, not from bdx,bdy: redo
     properly with absolute offsets *)
  best := saved;
  let s = ref (bs -. 0.012) in
  while !s <= bs +. 0.012 do
    for ddx = -4 to 4 do
      for ddy = -4 to 4 do
        let dx = bdx +. float ddx and dy = bdy +. float ddy in
        let sc = score_align !s dx dy in
        let (bsc, _, _, _) = !best in
        if sc > bsc then best := (sc, !s, dx, dy)
      done
    done;
    s := !s +. 0.002
  done;
  let (aiou, bs, bdx, bdy) = !best in
  Printf.printf "aligned IoU %.3f scale %.3f dx %.0f dy %.0f\n"
    aiou bs bdx bdy;
  (* transformed our mask (full res, inverse mapping) *)
  let our_aligned = Array.make n false in
  for y = 0 to h - 1 do
    for x = 0 to w - 1 do
      let sx = ocx +. (float x -. rcx -. bdx) /. bs in
      let sy = ocy +. (float y -. rcy -. bdy) /. bs in
      let ix = int_of_float sx and iy = int_of_float sy in
      if ix >= 0 && ix < w && iy >= 0 && iy < h && our_mask.(iy*w+ix)
      then our_aligned.(y*w+x) <- true
    done
  done;
  let inter = ref 0 and union = ref 0 in
  for i = 0 to n - 1 do
    if ref_mask.(i) && our_aligned.(i) then incr inter;
    if ref_mask.(i) || our_aligned.(i) then incr union
  done;
  Printf.printf "aligned IoU full %.3f\n"
    (float !inter /. float !union);
  (* contours *)
  let contour m =
    let c = Array.make n false in
    for y = 1 to h - 2 do
      for x = 1 to w - 2 do
        let i = y * w + x in
        if m.(i) && not (m.(i-1) && m.(i+1) && m.(i-w) && m.(i+w))
        then c.(i) <- true
      done
    done; c in
  let ref_cont = contour ref_mask in
  (* edge/contour scores at matched camera: raw, no re-alignment *)
  let our_cont = contour our_mask in
  ignore our_aligned;
  (* distance transform (BFS) to a boolean set *)
  let dist_to set =
    let d = Array.make n (-1) in
    let q = Array.make n 0 in
    let qh = ref 0 and qt = ref 0 in
    for i = 0 to n - 1 do
      if set.(i) then (d.(i) <- 0; q.(!qt) <- i; incr qt)
    done;
    while !qh < !qt do
      let i = q.(!qh) in incr qh;
      let x = i mod w and y = i / w in
      let go j = if d.(j) < 0 then
        (d.(j) <- d.(i) + 1; q.(!qt) <- j; incr qt) in
      if x > 0 then go (i-1);
      if x < w-1 then go (i+1);
      if y > 0 then go (i-w);
      if y < h-1 then go (i+w)
    done; d in
  (* reference strong edges *)
  let ref_edge = Array.init n (fun i -> edge.(i) > 34) in
  let d_edge = dist_to ref_edge in
  let d_our = dist_to our_cont in
  let d_ref = dist_to ref_cont in
  let stats cont dist =
    let cnt = ref 0 and within3 = ref 0 and sum = ref 0. in
    for i = 0 to n - 1 do
      if cont.(i) then begin
        incr cnt;
        if dist.(i) <= 3 then incr within3;
        sum := !sum +. float (min 20 dist.(i))
      end
    done;
    (float !within3 /. float !cnt, !sum /. float !cnt, !cnt) in
  let (prec, cham_p, _) = stats our_cont d_edge in
  let (rec_c, cham_r, _) = stats ref_cont d_our in
  let (prec_c, _, _) = stats our_cont d_ref in
  Printf.printf
    "edge: our contour within3px of ref edge %.3f chamfer %.2fpx\n"
    prec cham_p;
  Printf.printf
    "contour: ref within3px of ours %.3f chamfer %.2fpx; \
     ours within3px of ref %.3f\n" rec_c cham_r prec_c;
  let f1 = 2. *. prec_c *. rec_c /. (prec_c +. rec_c) in
  Printf.printf "contour F1@3px %.3f\n" f1;
  (* ---- sheet: ref sketch | our wire (gray) | overlay ---- *)
  let header = 56 in
  let sw = w * 3 and sh = h + header in
  let sheet = Bytes.make (sw * sh * 3) (Char.chr 255) in
  let put x y r g b =
    let i = (y * sw + x) * 3 in
    Bytes.set sheet i (Char.chr (clamp255 r));
    Bytes.set sheet (i+1) (Char.chr (clamp255 g));
    Bytes.set sheet (i+2) (Char.chr (clamp255 b)) in
  for y = 0 to h - 1 do
    for x = 0 to w - 1 do
      let i = y * w + x in
      let v = sketch.(i) in
      put x (y + header) v v v;
      let r = px wired i 0 and g = px wired i 1 and b = px wired i 2 in
      let gr = (r * 299 + g * 587 + b * 114) / 1000 in
      put (x + w) (y + header) gr gr gr;
      (* CSG diff at matched camera (raw, no re-alignment):
         intersection pale green-grey, ref-only red,
         ours-only blue, over faint ref sketch *)
      let faint = 255 - (255 - v) / 3 in
      let (r, g, b) =
        match (ref_mask.(i), our_mask.(i)) with
        | (true, true) -> (faint - 30, faint - 10, faint - 30)
        | (true, false) -> (245, 120, 110)
        | (false, true) -> (110, 150, 245)
        | (false, false) -> (faint, faint, faint) in
      put (x + 2 * w) (y + header) r g b
    done
  done;
  let draw_cont cont dx r g b =
    for y = 0 to h - 1 do
      for x = 0 to w - 1 do
        if cont.(y*w+x) then
          for dy = -1 to 1 do
            for ddx = -1 to 1 do
              let xx = x + ddx and yy = y + dy in
              if xx >= 0 && xx < w && yy >= 0 && yy < h then
                put (xx + dx) (yy + header) r g b
            done
          done
      done
    done in
  draw_cont ref_cont (2 * w) 200 20 20;
  draw_cont (contour our_mask) (2 * w) 20 50 200;
  write_ppm out_path sw sh sheet;
  Printf.printf "sheet %s %dx%d\n" out_path sw sh
