(* Procedural blue-and-white teapot textures, seamless in u.
   Pure OCaml, no deps, own PNG encoder (stored zlib blocks).
   Bands/motifs/scales per docs/TEAPOT_TEXTURE.md.
   Run: ocaml bench/gen_teapot_texture.ml  (from plugin root) *)

type img = { w : int; h : int; px : Bytes.t }

let make w h (r, g, b) =
  let px = Bytes.make (w * h * 3) '\000' in
  for i = 0 to (w * h) - 1 do
    Bytes.set px (i * 3) (Char.chr r);
    Bytes.set px ((i * 3) + 1) (Char.chr g);
    Bytes.set px ((i * 3) + 2) (Char.chr b)
  done;
  { w; h; px }

let blend im x y (r, g, b) a =
  if y >= 0 && y < im.h then begin
    let x = ((x mod im.w) + im.w) mod im.w in
    let i = ((y * im.w) + x) * 3 in
    let mix old v =
      Char.chr (int_of_float ((float_of_int old *. (1. -. a)) +. (float_of_int v *. a)))
    in
    Bytes.set im.px i (mix (Char.code (Bytes.get im.px i)) r);
    Bytes.set im.px (i + 1) (mix (Char.code (Bytes.get im.px (i + 1))) g);
    Bytes.set im.px (i + 2) (mix (Char.code (Bytes.get im.px (i + 2))) b)
  end

let disc im cx cy rad col a =
  let r = int_of_float (ceil rad) in
  for y = int_of_float cy - r to int_of_float cy + r do
    for x = int_of_float cx - r to int_of_float cx + r do
      let dx = float_of_int x -. cx and dy = float_of_int y -. cy in
      if (dx *. dx) +. (dy *. dy) <= rad *. rad then blend im x y col a
    done
  done

let line im x0 y0 x1 y1 width col a =
  let len = sqrt (((x1 -. x0) ** 2.) +. ((y1 -. y0) ** 2.)) in
  let steps = max 1 (int_of_float (len *. 2.)) in
  for i = 0 to steps do
    let t = float_of_int i /. float_of_int steps in
    disc im (x0 +. ((x1 -. x0) *. t)) (y0 +. ((y1 -. y0) *. t)) (width /. 2.) col a
  done

let polyline im pts width col a =
  let rec go = function
    | (x0, y0) :: ((x1, y1) :: _ as rest) ->
        line im x0 y0 x1 y1 width col a;
        go rest
    | _ -> ()
  in
  go pts

let fill_poly im pts col a =
  let ys = List.map snd pts in
  let ymin = int_of_float (List.fold_left min max_float ys)
  and ymax = int_of_float (List.fold_left max min_float ys) in
  let edges =
    let rec go acc = function
      | (x0, y0) :: ((x1, y1) :: _ as rest) -> go ((x0, y0, x1, y1) :: acc) rest
      | [ (x0, y0) ] ->
          let x1, y1 = List.hd pts in
          (x0, y0, x1, y1) :: acc
      | [] -> acc
    in
    go [] pts
  in
  for y = ymin to ymax do
    let fy = float_of_int y +. 0.5 in
    let xs =
      List.fold_left
        (fun acc (x0, y0, x1, y1) ->
          if (y0 <= fy && fy < y1) || (y1 <= fy && fy < y0) then
            (x0 +. ((fy -. y0) *. (x1 -. x0) /. (y1 -. y0))) :: acc
          else acc)
        [] edges
      |> List.sort compare
    in
    let rec spans = function
      | x0 :: x1 :: rest ->
          for x = int_of_float x0 to int_of_float x1 do
            blend im x y col a
          done;
          spans rest
      | _ -> ()
    in
    spans xs
  done

let rect im x0 y0 x1 y1 col a =
  fill_poly im [ (x0, y0); (x1, y0); (x1, y1); (x0, y1) ] col a

let circle_outline im cx cy rad width col a =
  let steps = max 24 (int_of_float (rad *. 4.)) in
  let pts =
    List.init (steps + 1) (fun i ->
        let t = float_of_int i /. float_of_int steps *. 2. *. Float.pi in
        (cx +. (rad *. cos t), cy +. (rad *. sin t)))
  in
  polyline im pts width col a

let spiral im cx cy r0 turns width col a dir =
  let steps = 90 in
  let pts =
    List.init (steps + 1) (fun i ->
        let t = float_of_int i /. float_of_int steps in
        let ang = dir *. t *. turns *. 2. *. Float.pi in
        let r = r0 *. (1. -. (0.82 *. t)) in
        (cx +. (r *. cos ang), cy +. (r *. sin ang)))
  in
  polyline im pts width col a

(* palette: albedo, per docs/TEAPOT_TEXTURE.md *)
let ivory = (246, 247, 244)
let deep = (36, 52, 98)
let main_c = (52, 78, 138)
let mid = (84, 112, 162)
let pale = (150, 172, 205)

(* petal: base (bx,by), direction angle from vertical (deg, + = right),
   length L, half-width hw. Returns polygon points. *)
let petal_pts bx by ang_deg len hw =
  let a = ang_deg *. Float.pi /. 180. in
  let dx = sin a and dy = -.cos a in
  let px = cos a and py = sin a in
  let n = 14 in
  let side s =
    List.init (n + 1) (fun i ->
        let t = float_of_int i /. float_of_int n in
        let w = hw *. sin (Float.pi *. (0.12 +. (0.88 *. t))) *. (1. -. (0.25 *. t)) in
        ( bx +. (dx *. len *. t) +. (s *. px *. w),
          by +. (dy *. len *. t) +. (s *. py *. w) ))
  in
  side 1. @ List.rev (side (-1.))

let petal im bx by ang len hw col a =
  fill_poly im (petal_pts bx by ang len hw) col a

let lotus im cx cy r =
  (* back layer: deep outline petal + main fill *)
  List.iter
    (fun ang ->
      petal im cx cy ang (r *. 1.04) (r *. 0.27) deep 1.;
      petal im cx cy ang r (r *. 0.24) main_c 1.;
      petal im cx cy ang (r *. 0.82) (r *. 0.13) mid 0.85)
    [ -55.; -38.; -19.; 0.; 19.; 38.; 55. ];
  (* front layer *)
  List.iter
    (fun ang ->
      petal im cx cy ang (r *. 0.74) (r *. 0.26) deep 1.;
      petal im cx cy ang (r *. 0.70) (r *. 0.22) mid 1.;
      petal im cx cy ang (r *. 0.52) (r *. 0.11) pale 0.8)
    [ -40.; -20.; 0.; 20.; 40. ];
  (* centre bud + veins *)
  petal im cx cy 0. (r *. 0.46) (r *. 0.15) pale 1.;
  petal im cx cy 0. (r *. 0.34) (r *. 0.08) ivory 0.9;
  List.iter
    (fun ang ->
      let a = ang *. Float.pi /. 180. in
      line im cx cy (cx +. (sin a *. r *. 0.9)) (cy -. (cos a *. r *. 0.9)) 2.5 pale 0.55)
    [ -38.; -19.; 0.; 19.; 38. ];
  disc im cx cy (r *. 0.10) deep 1.

let leaf im bx by ang len =
  petal im bx by ang len (len *. 0.30) deep 1.;
  petal im bx by ang (len *. 0.92) (len *. 0.23) mid 1.

(* scrolling vine across [x0,x1] at centre y, integer periods for seamlessness *)
let vine im x0 x1 y amp periods width =
  let steps = int_of_float (x1 -. x0) in
  let pts =
    List.init (steps + 1) (fun i ->
        let t = float_of_int i /. float_of_int steps in
        ( x0 +. ((x1 -. x0) *. t),
          y +. (amp *. sin (t *. float_of_int periods *. 2. *. Float.pi)) ))
  in
  polyline im pts width mid 1.;
  polyline im pts (width *. 0.45) deep 0.8

(* ---- body texture 2048x1024: five bands ---- *)
let body () =
  let w = 2048 and h = 1024 in
  let im = make w h ivory in
  let fw = float_of_int w in
  (* band boundaries (v from top): neck .12 shoulder .16 main .52 foot .14 white .06 *)
  let y_neck = 0.12 *. float_of_int h in
  let y_sh = y_neck +. (0.16 *. float_of_int h) in
  let y_main = y_sh +. (0.52 *. float_of_int h) in
  let y_foot = y_main +. (0.14 *. float_of_int h) in
  (* neck: meander, 24 repeats, white ground *)
  line im 0. 8. fw 8. 5. main_c 1.;
  line im 0. (y_neck -. 8.) fw (y_neck -. 8.) 5. main_c 1.;
  let unit = fw /. 24. in
  for i = 0 to 23 do
    let x = float_of_int i *. unit in
    let m = unit *. 0.14 in
    let top = 22. and bot = y_neck -. 22. in
    let midy = (top +. bot) /. 2. in
    (* squared spiral *)
    polyline im
      [ (x +. m, bot); (x +. m, top); (x +. unit -. m, top);
        (x +. unit -. m, bot); (x +. (unit *. 0.34), bot);
        (x +. (unit *. 0.34), midy); (x +. (unit *. 0.66), midy) ]
      7. main_c 1.
  done;
  (* shoulder: ruyi cloud heads, 12 repeats, blue ground, scallop bottom *)
  let ru = fw /. 12. in
  rect im 0. y_neck fw (y_sh -. (ru *. 0.32)) main_c 1.;
  for i = 0 to 11 do
    let cx = (float_of_int i +. 0.5) *. ru in
    disc im cx (y_sh -. (ru *. 0.32)) (ru *. 0.5) main_c 1.
  done;
  for i = 0 to 11 do
    let cx = (float_of_int i +. 0.5) *. ru in
    let cy = y_neck +. ((y_sh -. y_neck) *. 0.42) in
    circle_outline im cx cy (ru *. 0.30) 6. ivory 0.95;
    circle_outline im (cx -. (ru *. 0.30)) (cy +. (ru *. 0.18)) (ru *. 0.17) 5. ivory 0.9;
    circle_outline im (cx +. (ru *. 0.30)) (cy +. (ru *. 0.18)) (ru *. 0.17) 5. ivory 0.9;
    spiral im cx cy (ru *. 0.20) 1.4 5. ivory 0.95 1.;
    disc im cx (y_sh -. (ru *. 0.30)) 5. ivory 0.9
  done;
  line im 0. (y_neck +. 4.) fw (y_neck +. 4.) 4. deep 0.8;
  (* main: lotus scroll, 6 lotus *)
  let main_cy = y_sh +. ((y_main -. y_sh) *. 0.58) in
  vine im 0. fw main_cy ((y_main -. y_sh) *. 0.17) 6 7.;
  vine im 0. fw (y_sh +. ((y_main -. y_sh) *. 0.26)) ((y_main -. y_sh) *. 0.08) 6 4.;
  for i = 0 to 5 do
    let cx = (float_of_int i +. 0.5) *. fw /. 6. in
    lotus im cx main_cy ((y_main -. y_sh) *. 0.36)
  done;
  for i = 0 to 5 do
    let cx = float_of_int i *. fw /. 6. in
    spiral im cx (y_sh +. ((y_main -. y_sh) *. 0.30)) 42. 1.6 6. mid 1. 1.;
    spiral im cx (y_main -. ((y_main -. y_sh) *. 0.16)) 36. 1.6 6. mid 1. (-1.);
    leaf im (cx -. 60.) (main_cy +. 60.) (-55.) 78.;
    leaf im (cx +. 60.) (main_cy +. 60.) 55. 78.;
    leaf im cx (y_sh +. ((y_main -. y_sh) *. 0.22)) (-30.) 60.;
    leaf im cx (y_sh +. ((y_main -. y_sh) *. 0.22)) 30. 60.
  done;
  (* foot: upright petals, 12 repeats, deep ground, white line *)
  rect im 0. y_main fw y_foot deep 1.;
  line im 0. (y_main +. 5.) fw (y_main +. 5.) 4. ivory 0.9;
  let fu = fw /. 12. in
  for i = 0 to 11 do
    let cx = (float_of_int i +. 0.5) *. fu in
    let base = y_foot -. 14. in
    let aw = fu *. 0.36 and atop = y_main +. 30. in
    let arch =
      List.init 17 (fun i ->
          let t = float_of_int i /. 16. *. Float.pi in
          (cx -. (aw *. cos t), atop +. (aw *. 0.55) -. (aw *. 0.55 *. sin t)))
    in
    polyline im
      ((cx -. aw, base) :: arch @ [ (cx +. aw, base) ])
      6. ivory 0.95;
    spiral im cx (base -. ((y_foot -. y_main) *. 0.38)) (fu *. 0.16) 1.3 5. ivory 0.9 1.;
    disc im cx (y_main +. 22.) 5. ivory 0.9
  done;
  line im 0. (y_foot +. 6.) fw (y_foot +. 6.) 5. main_c 1.;
  im

(* ---- lid texture 1024x512 ---- *)
let lid () =
  let w = 1024 and h = 512 in
  let im = make w h ivory in
  let fw = float_of_int w and fh = float_of_int h in
  (* fine lattice near pole (top rows, hides polar pinch) *)
  for i = 0 to 31 do
    let x = float_of_int i *. fw /. 32. in
    line im x 0. x (fh *. 0.14) 2. mid 0.45
  done;
  for j = 0 to 4 do
    let y = float_of_int j *. fh *. 0.035 in
    line im 0. y fw y 2. mid 0.45
  done;
  line im 0. (fh *. 0.16) fw (fh *. 0.16) 4. main_c 1.;
  (* small lotus scroll, 6 repeats *)
  let cy = fh *. 0.62 in
  vine im 0. fw cy (fh *. 0.16) 6 5.;
  for i = 0 to 5 do
    let cx = (float_of_int i +. 0.5) *. fw /. 6. in
    lotus im cx cy (fh *. 0.17)
  done;
  for i = 0 to 5 do
    let cx = float_of_int i *. fw /. 6. in
    spiral im cx (fh *. 0.40) 26. 1.5 5. mid 1. 1.;
    leaf im (cx -. 34.) (cy +. 34.) (-55.) 46.;
    leaf im (cx +. 34.) (cy +. 34.) 55. 46.
  done;
  (* double line at rim *)
  line im 0. (fh *. 0.88) fw (fh *. 0.88) 6. main_c 1.;
  line im 0. (fh *. 0.93) fw (fh *. 0.93) 4. main_c 1.;
  im

(* ---- trim texture 512x256: knob / spout / handle, mostly plain ---- *)
let trim () =
  let w = 512 and h = 256 in
  let im = make w h ivory in
  (* small flower at top centre (knob pole) *)
  lotus im 256. 92. 52.;
  (* root sprig at left 15% (spout/handle root) *)
  spiral im 52. 150. 30. 1.6 6. mid 1. 1.;
  leaf im 30. 196. (-40.) 54.;
  leaf im 78. 196. 40. 54.;
  im

(* ---- PNG encoder: stored zlib blocks ---- *)
let crc_table =
  Array.init 256 (fun n ->
      let c = ref n in
      for _ = 1 to 8 do
        c := if !c land 1 <> 0 then 0xedb88320 lxor (!c lsr 1) else !c lsr 1
      done;
      !c)

let crc32 bytes =
  let c = ref 0xffffffff in
  Bytes.iter
    (fun ch ->
      c := crc_table.((!c lxor Char.code ch) land 0xff) lxor (!c lsr 8))
    bytes;
  !c lxor 0xffffffff

let be32 buf n =
  Buffer.add_char buf (Char.chr ((n lsr 24) land 0xff));
  Buffer.add_char buf (Char.chr ((n lsr 16) land 0xff));
  Buffer.add_char buf (Char.chr ((n lsr 8) land 0xff));
  Buffer.add_char buf (Char.chr (n land 0xff))

let chunk buf name data =
  be32 buf (Bytes.length data);
  let body = Bytes.cat (Bytes.of_string name) data in
  Buffer.add_bytes buf body;
  be32 buf (crc32 body)

let write_png path im =
  let raw = Buffer.create (im.h * ((im.w * 3) + 1)) in
  for y = 0 to im.h - 1 do
    Buffer.add_char raw '\000';
    Buffer.add_subbytes raw im.px (y * im.w * 3) (im.w * 3)
  done;
  let raw = Buffer.to_bytes raw in
  (* zlib: header 0x78 0x01, stored blocks <=65535, adler32 *)
  let z = Buffer.create (Bytes.length raw + 64) in
  Buffer.add_char z '\x78';
  Buffer.add_char z '\x01';
  let pos = ref 0 in
  while !pos < Bytes.length raw do
    let n = min 65535 (Bytes.length raw - !pos) in
    Buffer.add_char z (if !pos + n >= Bytes.length raw then '\x01' else '\x00');
    Buffer.add_char z (Char.chr (n land 0xff));
    Buffer.add_char z (Char.chr ((n lsr 8) land 0xff));
    let nn = n lxor 0xffff in
    Buffer.add_char z (Char.chr (nn land 0xff));
    Buffer.add_char z (Char.chr ((nn lsr 8) land 0xff));
    Buffer.add_subbytes z raw !pos n;
    pos := !pos + n
  done;
  let a = ref 1 and b = ref 0 in
  Bytes.iter
    (fun ch ->
      a := (!a + Char.code ch) mod 65521;
      b := (!b + !a) mod 65521)
    raw;
  be32 z ((!b lsl 16) lor !a);
  let out = Buffer.create 1024 in
  Buffer.add_string out "\x89PNG\r\n\x1a\n";
  let ihdr = Bytes.make 13 '\000' in
  let put32 off n =
    for i = 0 to 3 do
      Bytes.set ihdr (off + i) (Char.chr ((n lsr (24 - (8 * i))) land 0xff))
    done
  in
  put32 0 im.w;
  put32 4 im.h;
  Bytes.set ihdr 8 '\x08';
  Bytes.set ihdr 9 '\x02';
  chunk out "IHDR" ihdr;
  chunk out "IDAT" (Buffer.to_bytes z);
  chunk out "IEND" Bytes.empty;
  let oc = open_out_bin path in
  Buffer.output_buffer oc out;
  close_out oc;
  Printf.printf "%s %dx%d\n" path im.w im.h

let blit dst src dx dy =
  for y = 0 to src.h - 1 do
    for x = 0 to src.w - 1 do
      let i = ((y * src.w) + x) * 3 in
      blend dst (dx + x) (dy + y)
        ( Char.code (Bytes.get src.px i),
          Char.code (Bytes.get src.px (i + 1)),
          Char.code (Bytes.get src.px (i + 2)) )
        1.
    done
  done

let () =
  let b = body () and l = lid () and t = trim () in
  write_png "examples/assets/teapot_body.png" b;
  write_png "examples/assets/teapot_lid.png" l;
  write_png "examples/assets/teapot_trim.png" t;
  (* contact sheet: body tiled 2x in u (seam check), lid, trim *)
  let sheet = make 2048 1408 (235, 235, 232) in
  blit sheet b 0 0;
  blit sheet b 1024 0;
  (* scale note: body drawn full width twice would overflow; instead
     sheet top half is body at half width via nearest sampling *)
  let sheet = make 2048 1408 (235, 235, 232) in
  for y = 0 to 511 do
    for x = 0 to 2047 do
      let sx = (x mod 1024) * 2 and sy = y * 2 in
      let i = ((sy * b.w) + sx) * 3 in
      blend sheet x y
        ( Char.code (Bytes.get b.px i),
          Char.code (Bytes.get b.px (i + 1)),
          Char.code (Bytes.get b.px (i + 2)) )
        1.
    done
  done;
  blit sheet l 0 544;
  blit sheet l 1024 544;
  blit sheet t 0 1088;
  blit sheet t 512 1088;
  write_png "bench/shots/teapot_texture_sheet.png" sheet
