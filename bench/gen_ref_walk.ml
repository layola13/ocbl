(* Reference-style vertical walkthrough generator (pure OCaml).
   Reuses bench/shots/floorplan_base.pipe (finished home, ceiling
   closed, strong AO in fast kernel), replaces the camera with the
   reference order: community gate -> entry -> living -> balcony
   tea -> dining -> kitchen -> public bath -> bed1/2/3 -> master
   -> master bath -> hallway back to entry.  Scene time base t0=85
   so every door is open, lights on, furniture complete.
   Adds: exterior gate + high-rises + trees, living bookshelf,
   dining wine shelf, balcony checker floor + tea set, entry
   medallion, ceiling fans.  Renders 540x960 vertical frames and
   encodes with yellow bold Chinese room labels (ffmpeg drawtext).
   Usage: gen_ref_walk [pipe|test|film] *)

let here = "bench/shots"
let base_pipe = here ^ "/floorplan_base.pipe"
let out_pipe = here ^ "/floorplan_ref.pipe"
let tbase = 85.0

(* plan mm -> world m *)
let wx x = (x -. 7200.) /. 1000.
let wy y = 5.3 -. y /. 1000.

type key = { t : float; eye : float * float * float;
             look : float * float * float }
let k t (ex, ey) (lx, ly) =
  { t; eye = (wx ex, wy ey, 1.6); look = (wx lx, wy ly, 1.25) }
let kw t eye look = { t; eye; look }

(* film timeline, seconds *)
let keys = [
  kw 0.0 (0.7, 22.0, 2.6) (0.7, 9.0, 3.1);        (* gate, slow push *)
  kw 3.0 (0.7, 15.0, 2.0) (0.7, 6.5, 2.2);
  kw 4.5 (0.72, 9.0, 1.7) (0.72, 4.8, 1.4);
  k 5.8 (8050., 1500.) (6600., 4200.);              (* entry hold *)
  k 8.0 (8000., 1900.) (6400., 4800.);
  k 9.4 (7200., 4200.) (8200., 7800.);
  k 10.6 (6900., 6100.) (5600., 8700.);             (* living: bookshelf *)
  k 13.0 (6900., 6400.) (10200., 9100.);            (* pan to TV *)
  k 14.4 (7900., 9500.) (9300., 11500.);
  k 15.6 (7300., 11100.) (9600., 11700.);           (* balcony tea hold *)
  k 18.0 (7200., 11200.) (7200., 12900.);           (* pan to view *)
  k 19.4 (8000., 9400.) (7000., 6400.);
  k 20.6 (8600., 6250.) (6100., 5300.);             (* dining hold *)
  k 23.0 (8600., 6150.) (5600., 4900.);
  k 24.2 (7400., 3800.) (5600., 2300.);
  k 25.4 (6650., 3250.) (4400., 1100.);             (* kitchen hold *)
  k 27.8 (6650., 3250.) (4200., 750.);
  k 29.0 (7600., 3600.) (9200., 3300.);
  k 30.0 (9475., 3250.) (9650., 1100.);             (* public bath hold *)
  k 32.2 (9475., 3250.) (9550., 850.);
  k 33.4 (10000., 4200.) (12000., 3300.);           (* to bed1 door centre *)
  k 34.2 (11100., 4200.) (12900., 2300.);           (* enter bed 1 *)
  k 34.8 (11250., 3550.) (13400., 2600.);           (* bed 1 hold: bed+wardrobe edge *)
  k 36.8 (11250., 3550.) (13100., 1900.);           (* pan to bed/window *)
  k 37.6 (11100., 4200.) (10200., 4800.);           (* exit bed 1 *)
  k 38.4 (10300., 4900.) (11200., 5400.);           (* to bed2 door centre *)
  k 39.2 (11150., 5150.) (13000., 6200.);           (* enter bed 2 *)
  k 39.8 (11250., 5800.) (13200., 5700.);           (* bed 2 hold: desk/wardrobe *)
  k 41.4 (11250., 5800.) (13200., 8800.);           (* pan to bed/window *)
  k 42.2 (11150., 5150.) (10000., 5600.);           (* exit bed 2 *)
  k 42.8 (10300., 5400.) (8400., 6500.);
  k 44.2 (6400., 6200.) (4600., 6000.);
  k 45.4 (4000., 5600.) (3200., 4500.);
  k 46.2 (3200., 4500.) (3200., 3400.);             (* to bed3 door centre *)
  k 46.8 (3350., 3500.) (1500., 3850.);             (* bed 3 hold: wardrobe *)
  k 48.8 (3350., 3500.) (1200., 1700.);             (* pan to bed/window *)
  k 50.0 (3300., 4700.) (3600., 6000.);
  k 51.2 (3500., 7300.) (1850., 9150.);             (* master hold *)
  k 53.6 (4450., 7600.) (1750., 9300.);
  k 54.8 (3000., 6400.) (1550., 6000.);
  k 55.8 (1850., 6450.) (800., 4900.);              (* master bath hold *)
  k 58.0 (1850., 6450.) (720., 4750.);
  k 59.2 (3000., 6250.) (4850., 6100.);             (* hallway return *)
  k 60.6 (5650., 6050.) (7650., 4700.);
  k 62.0 (7580., 3000.) (7925., 950.);
  k 63.2 (8050., 1600.) (6700., 4500.);             (* back at entry *)
  k 65.5 (8050., 1600.) (6600., 4800.);
]

let labels = [
  (0.0, 4.5, "小区大门"); (4.5, 8.6, "大门玄关");
  (8.6, 13.6, "客厅"); (13.6, 18.6, "阳台茶室");
  (19.4, 23.6, "餐厅"); (24.2, 28.4, "厨房");
  (29.0, 32.8, "公共卫生间"); (33.4, 37.4, "次卧一");
  (38.0, 42.0, "次卧二"); (45.4, 49.4, "次卧三");
  (50.0, 54.2, "主人房"); (54.8, 58.6, "主卧卫生间");
  (59.2, 62.6, "走廊"); (62.6, 65.6, "大门玄关");
]

let n = ref 0
let name p = incr n; Printf.sprintf "ref%s%d" p !n
let buf = Buffer.create 65536
let emit s = Buffer.add_string buf s; Buffer.add_char buf '\n'
(* procedural material for an addition part, by name prefix.
   All procedural, no texture images.  Returns shader kwargs
   with a darker color2 derived from the base colour. *)
let parse_col col =
  try Scanf.sscanf col "(%f,%f,%f)" (fun r g b -> (r, g, b))
  with _ -> (0.8, 0.8, 0.8)
let shader_for p col =
  let (r, g, b) = parse_col col in
  let dark k = Printf.sprintf "(%.3f,%.3f,%.3f)"
                 (r *. k) (g *. k) (b *. k) in
  let has s =
    let lp = String.length p and ls = String.length s in
    lp >= ls && String.sub p 0 ls = s in
  let (sh, scale, bump, c2) =
    if has "shelf" || has "console" || has "teatop"
       || has "chairback" || has "fanblade" || has "plaque"
    then ("wood", 5., 0.35, dark 0.45)
    else if has "bar" || has "rail" || has "fanrod"
    then ("brushed", 60., 0.3, dark 0.7)
    else if has "checker" || has "medal"
    then ("tile", 2.5, 0.6, "(0.45,0.45,0.43)")
    else if has "book" then ("fabric", 90., 0.4, dark 0.65)
    else if has "canopy" || has "ground"
    then ("carpet", 60., 0.5, dark 0.6)
    else if has "road" || has "plaza" || has "trunk"
    then ("noise", 6., 0.4, dark 0.65)
    else if has "cup" || has "vase" || has "teapot"
    then ("paint", 24., 0.25, dark 0.8)
    else ("paint", 16., 0.3, dark 0.82) in
  Printf.sprintf ",shader=\"%s\",scale=%.1f,bump=%.2f,color2=%s"
    sh scale bump c2
let bevel_for p =
  let has s =
    let lp = String.length p and ls = String.length s in
    lp >= ls && String.sub p 0 ls = s in
  if has "console" || has "teatop" || has "chairback"
  then " | bevel(all,0.025,segs=3)"
  else if has "shelf" then " | bevel(all,0.012,segs=2)"
  else ""
let box p w d h x y z0 col rough =
  emit (Printf.sprintf
    "%s = box(%.3f,%.3f,%.3f,at=(%.3f,%.3f,0),z0=%.3f)%s | mat(color=%s,roughness=%.2f%s)"
    (name p) w d h x y z0 (bevel_for p) col rough (shader_for p col))
let cyl p r h x y z col rough =
  emit (Printf.sprintf
    "%s = cyl(%.3f,%.3f,at=(%.3f,%.3f,%.3f)) | mat(color=%s,roughness=%.2f%s)"
    (name p) r h x y z col rough (shader_for p col))
let sph p r x y z col rough =
  emit (Printf.sprintf
    "%s = sphere(%.3f,at=(%.3f,%.3f,%.3f)) | mat(color=%s,roughness=%.2f%s)"
    (name p) r x y z col rough (shader_for p col))

let wood = "(0.42,0.27,0.16)" and wood2 = "(0.55,0.38,0.24)"
let cream = "(0.92,0.88,0.80)" and stone = "(0.78,0.74,0.68)"

let additions () =
  (* ---- exterior: ground, road, gate, fence, towers, trees ---- *)
  box "ground" 60. 40. 0.1 0. 18. (-0.11) "(0.62,0.66,0.58)" 0.95;
  box "road" 5. 14. 0.04 0.7 12. (-0.02) "(0.45,0.45,0.47)" 0.9;
  box "plaza" 16. 4. 0.04 0.7 9.2 (-0.02) "(0.80,0.77,0.71)" 0.9;
  (* gate pillars + beams + tile caps, opening centred x=0.7 *)
  List.iter (fun x ->
    box "pillar" 0.7 0.7 4.4 x 11. 0. cream 0.8;
    box "pillartrim" 0.9 0.9 0.25 x 11. 4.4 stone 0.8;
    box "pillarbase" 0.95 0.95 0.5 x 11. 0. stone 0.85)
    [-1.35; 2.75];
  box "beam" 5.6 0.8 0.7 0.7 11. 3.7 cream 0.8;
  box "beam2" 6.4 1.1 0.28 0.7 11. 4.4 "(0.62,0.30,0.22)" 0.85;
  box "beam3" 5.2 0.9 0.22 0.7 11. 4.68 "(0.55,0.26,0.20)" 0.85;
  box "plaque" 2.2 0.1 0.55 0.7 10.55 3.78 "(0.30,0.22,0.16)" 0.6;
  (* side fence walls + iron bars *)
  List.iter (fun (cx, w) ->
    box "fencewall" w 0.3 0.9 cx 11. 0. cream 0.85;
    box "fencecap" w 0.42 0.12 cx 11. 0.9 stone 0.85;
    let nb = int_of_float (w /. 0.45) in
    for i = 0 to nb do
      box "bar" 0.035 0.035 1.1
        (cx -. w /. 2. +. float_of_int i *. 0.45) 11. 1.02
        "(0.16,0.16,0.18)" 0.5
    done;
    box "rail" w 0.05 0.06 cx 11. 2.06 "(0.16,0.16,0.18)" 0.5)
    [(-5.6, 7.8); (7.0, 7.8)];
  (* high-rises flanking, window strips *)
  List.iter (fun (x, y, h, col) ->
    box "tower" 6.5 6.  h x y 0. col 0.9;
    box "towercap" 6.9 6.4 0.4 x y h "(0.55,0.35,0.28)" 0.9;
    let floors = int_of_float (h /. 2.9) in
    for f = 1 to floors do
      let z = float_of_int f *. 2.9 -. 1.6 in
      box "winstrip" 5.6 0.06 1.15 x (y +. 3.03) z
        "(0.55,0.68,0.78)" 0.25;
      box "balcony" 5.9 0.5 0.12 x (y +. 3.2) (z -. 0.65)
        "(0.85,0.82,0.78)" 0.85
    done)
    [(-6.2, 6., 30., "(0.86,0.80,0.72)");
     (7.8, 6., 34., "(0.84,0.78,0.70)");
     (-13., -6., 26., "(0.82,0.78,0.72)");
     (14., -8., 28., "(0.85,0.80,0.74)")];
  List.iter (fun (x, y) ->
    cyl "trunk" 0.09 1.6 x y 0.8 "(0.35,0.25,0.18)" 0.9;
    sph "canopy" 0.95 x y 2.3 "(0.30,0.52,0.28)" 0.95;
    sph "canopy" 0.7 (x +. 0.55) y 1.9 "(0.36,0.58,0.30)" 0.95)
    [(-3.4, 9.6); (4.8, 9.6); (-6.5, 12.5); (8., 12.5)];
  (* light facade cladding on north face, door/window cutouts *)
  List.iter (fun (cx, w) ->
    box "facade" w 0.08 2.9 cx 5.47 0. "(0.88,0.82,0.74)" 0.85)
    [(-3.6, 7.0); (4.35, 5.9)];
  List.iter (fun x ->
    box "facadewin" 1.5 0.06 1.4 x 5.53 0.95 "(0.32,0.45,0.56)" 0.25;
    box "facadeframe" 1.62 0.05 0.08 x 5.54 2.35 stone 0.7;
    box "facadeframe" 1.62 0.05 0.08 x 5.54 0.9 stone 0.7)
    [-5.4; -2.1; 2.5; 5.4];
  box "porch" 2.0 0.9 0.12 0.72 5.75 2.45 "(0.62,0.30,0.22)" 0.85;
  (* ---- entry medallion ---- *)
  cyl "medal" 0.95 0.012 0.62 4.35 0.045 "(0.25,0.22,0.20)" 0.4;
  cyl "medal" 0.72 0.014 0.62 4.35 0.046 "(0.88,0.84,0.76)" 0.4;
  cyl "medal" 0.45 0.016 0.62 4.35 0.047 "(0.35,0.28,0.22)" 0.4;
  cyl "medal" 0.2 0.018 0.62 4.35 0.048 "(0.85,0.80,0.70)" 0.4;
  (* shoe cabinet wood top already there; add entry console + vase *)
  box "console" 0.32 1.3 0.85 (-0.42) 4.15 0. wood 0.55;
  cyl "vase" 0.07 0.30 (-0.42) 3.9 1.0 "(0.75,0.82,0.85)" 0.3;
  sph "flowers" 0.11 (-0.42) 3.9 1.26 "(0.85,0.55,0.60)" 0.9;
  (* ---- living bookshelf, west wall ---- *)
  let shelf_unit cx cy len facing =
    (* facing=+1 front toward +x, -1 toward -x; unit runs along y *)
    box "shelfback" 0.06 len 2.3 (cx -. facing *. 0.15) cy 0. wood 0.6;
    box "shelftop" 0.36 len 0.06 cx cy 2.3 wood 0.6;
    box "shelfbase" 0.36 len 0.12 cx cy 0. wood 0.6;
    List.iter (fun dy ->
      box "shelfside" 0.36 0.05 2.3 cx (cy +. dy) 0. wood 0.6)
      [-. len /. 2.; len /. 2.];
    let palette = [|"(0.65,0.30,0.25)";"(0.25,0.40,0.62)";
      "(0.30,0.55,0.35)";"(0.85,0.70,0.35)";"(0.55,0.35,0.60)";
      "(0.90,0.85,0.75)";"(0.35,0.30,0.28)";"(0.75,0.50,0.30)"|] in
    for s = 0 to 4 do
      let z = 0.14 +. float_of_int s *. 0.43 in
      box "shelf" 0.34 len 0.04 cx cy z wood2 0.6;
      let nb = int_of_float (len /. 0.085) in
      for i = 0 to nb - 1 do
        if (i * 7 + s * 3) mod 9 <> 4 then
          box "book" 0.22 0.05
            (0.30 +. 0.05 *. float_of_int ((i + s) mod 3))
            (cx +. facing *. 0.02)
            (cy -. len /. 2. +. 0.08 +. float_of_int i *. 0.085)
            (z +. 0.04) palette.((i + s * 3) mod 8) 0.85
      done
    done in
  shelf_unit (wx 5220.) (wy 8800.) 2.6 1.;
  (* dining wine/book shelf, west wall *)
  shelf_unit (wx 5220.) (wy 5050.) 1.7 1.;
  (* ---- balcony checker floor + tea set ---- *)
  for ix = 0 to 7 do
    for iy = 0 to 2 do
      if (ix + iy) mod 2 = 0 then
        box "checker" 0.56 0.52 0.012
          (wx (6050. +. float_of_int ix *. 570.))
          (wy (10850. +. float_of_int iy *. 530.)) 0.035
          "(0.42,0.44,0.48)" 0.35
    done
  done;
  (* tea table wood top over existing, teapot + cups *)
  box "teatop" 0.95 0.95 0.05 (wx 9250.) (wy 11600.) 0.74 wood 0.45;
  sph "teapot" 0.11 (wx 9150.) (wy 11520.) 0.88 "(0.45,0.30,0.22)" 0.35;
  cyl "teapotlid" 0.045 0.05 (wx 9150.) (wy 11520.) 0.99
    "(0.35,0.22,0.16)" 0.35;
  List.iter (fun (dx, dy) ->
    cyl "cup" 0.04 0.055 (wx (9250. +. dx)) (wy (11600. +. dy)) 0.80
      "(0.95,0.93,0.88)" 0.3)
    [(180., -160.); (-190., 150.); (40., 260.)];
  (* wood chair backs on balcony *)
  List.iter (fun x ->
    box "chairback" 0.05 0.55 0.55 (wx x) (wy 11600.) 0.55 wood 0.55)
    [8480.; 10020.];
  (* ---- ceiling fans (living, dining, master) ---- *)
  List.iter (fun (x, y) ->
    cyl "fanrod" 0.025 0.32 x y 2.44 "(0.30,0.30,0.32)" 0.4;
    sph "fanhub" 0.11 x y 2.26 "(0.85,0.83,0.80)" 0.4;
    for a = 0 to 1 do
      let ang = a * 90 in
      emit (Printf.sprintf
        "%s = box(1.25,0.16,0.02,at=(0,0,0),z0=0) | bevel(all,0.008,segs=2) | rot(0,0,%d) | move(%.3f,%.3f,2.28) | mat(color=%s,roughness=0.6%s)"
        (name "fanblade") ang x y wood2 (shader_for "fanblade" wood2))
    done)
    [(wx 8150., wy 8900.); (wx 6800., wy 5550.); (wx 2500., wy 8800.)];
  (* warm extra light in living/dining for bright reference look *)
  emit "light(\"point\",at=(0.9,-3.6,2.3),power=14,color=(1,0.92,0.78))";
  emit "light(\"point\",at=(-0.4,-0.3,2.3),power=10,color=(1,0.92,0.78))"

let camera_line () =
  let fmt (x, y, z) = Printf.sprintf "(%.3f,%.3f,%.3f)" x y z in
  let eye = String.concat "," (List.map (fun k ->
    Printf.sprintf "(%.2f,%s)" (tbase +. k.t) (fmt k.eye)) keys) in
  let look = String.concat "," (List.map (fun k ->
    Printf.sprintf "(%.2f,%s)" (tbase +. k.t) (fmt k.look)) keys) in
  (* fov is vertical. 68 = ~42deg horizontal in portrait: telephoto
     zoom feel. 76 vertical = ~49deg horizontal, normal human /
     phone main-camera vision, eye height 1.6m (see k). *)
  Printf.sprintf
    "camera(keys(t+t0,[%s],ease=\"smooth\"),keys(t+t0,[%s],ease=\"smooth\"),fov=76,shift_y=-0.10,ortho=0)"
    eye look

let starts_with s p =
  String.length s >= String.length p &&
  String.sub s 0 (String.length p) = p

let replace_all s a b =
  let la = String.length a in
  let buf = Buffer.create (String.length s) in
  let rec go i =
    if i >= String.length s then ()
    else if i + la <= String.length s && String.sub s i la = a then
      (Buffer.add_string buf b; go (i + la))
    else (Buffer.add_char buf s.[i]; go (i + 1)) in
  go 0; Buffer.contents buf

(* ---- base scene upgrade: procedural materials + rounded
   furniture.  The base pipe is all mat(color,roughness) boxes;
   rewrite each part line by name prefix: shader kwargs into
   mat(), bevel(all) before mat() for furniture, chairs rebuilt
   as seat+back+legs, sofa gains seat/back cushions, beds gain
   blanket + headboard.  All procedural, no texture images. ---- *)
let part_prefix l =
  let i = ref 0 in
  while !i < String.length l
        && ((l.[!i] >= 'a' && l.[!i] <= 'z')
            || l.[!i] = '_') do incr i done;
  String.sub l 0 !i
let floats_of s =
  let out = ref [] and cur = Buffer.create 16 in
  let flush () =
    if Buffer.length cur > 0 then begin
      (match float_of_string_opt (Buffer.contents cur) with
       | Some f -> out := f :: !out | None -> ());
      Buffer.clear cur
    end in
  String.iter (fun c ->
    if (c >= '0' && c <= '9') || c = '.' || c = '-'
    then Buffer.add_char cur c else flush ()) s;
  flush (); List.rev !out
let mat_color l =
  (* color=(r,g,b) inside mat(...) *)
  let key = "color=(" in
  let rec find i =
    if i + String.length key > String.length l then None
    else if String.sub l i (String.length key) = key
    then Some (i + String.length key) else find (i + 1) in
  match find 0 with
  | None -> (0.8, 0.8, 0.8)
  | Some i ->
      let rest = String.sub l i (String.length l - i) in
      (match floats_of rest with
       | r :: g :: b :: _ -> (r, g, b) | _ -> (0.8, 0.8, 0.8))
let upgrade_line l =
  let p = part_prefix l in
  if p = "" || not (replace_all l "mat(color=" "" <> l) then l
  else begin
    let (r, g, b) = mat_color l in
    let dark k = Printf.sprintf "(%.3f,%.3f,%.3f)"
                   (r *. k) (g *. k) (b *. k) in
    let light k = Printf.sprintf "(%.3f,%.3f,%.3f)"
                    (min 1. (r *. k)) (min 1. (g *. k))
                    (min 1. (b *. k)) in
    let mem xs = List.mem p xs in
    (* (shader, scale, bump, color2, bevel width, rough override) *)
    let spec =
      if mem ["sofa"; "sofaback"; "sofaarm"]
      then Some ("fabric", 90., 0.55, dark 0.62, 0.085, None)
      else if mem ["pill"; "matt"]
      then Some ("fabric", 110., 0.5, dark 0.78,
                 (if p = "pill" then 0.055 else 0.07), None)
      else if mem ["rug"] then Some ("carpet", 150., 0.65, dark 0.6, 0.01, None)
      else if mem ["bed"; "desk"; "dtable"; "btable"; "coffee";
                   "tvconsole"; "ward"; "warddoor"; "counter";
                   "wallcab"; "doorleaf"; "doorpanel";
                   "doorpanelin"; "architrave"; "winframe";
                   "winsash"; "beam"; "deskleg"; "wardplinth";
                   "wardcornice"; "toekick"; "threshold"]
      then Some ("wood", 4.5, 0.35, dark 0.42,
                 (if mem ["bed"] then 0.05
                  else if mem ["dtable"; "btable"; "desk"; "coffee"]
                  then 0.025 else 0.012), None)
      else if mem ["countertop"; "basin"; "toilet"]
      then Some ("marble", 2.2, 0.2, "(0.35,0.36,0.40)", 0.02, Some 0.18)
      else if mem ["doorhandle"; "doorneck"; "doorplate";
                   "wardhandle"; "hinge"; "hingeplate";
                   "winhandle"; "winhandleneck"; "winhandleplate";
                   "showerrail"; "showerpost"; "showerhandle";
                   "balchandle"; "fridge"; "stove"; "hood";
                   "hoodchimney"; "waterheater"; "gasmeter"]
      then Some ("brushed", 70., 0.3, dark 0.65, 0.006, Some 0.32)
      else if mem ["floor"] then
        (* blue-grey floors are bath/kitchen tile, tan = wood *)
        if b > r then Some ("tile", 2.5, 0.65, "(0.48,0.50,0.50)", 0., Some 0.3)
        else Some ("wood", 2.6, 0.3, dark 0.5, 0., Some 0.55)
      else if mem ["wall"; "ceilslab"; "bulkhead"; "slab";
                   "covetrough"; "accesspanel"; "plateframe"]
      then Some ("paint", 16., 0.32, dark 0.8, 0., None)
      else if mem ["tv"; "tvpanel"] then Some ("paint", 30., 0.15, dark 0.5, 0.01, Some 0.25)
      else if mem ["leaf"; "pot"] then Some ("noise", 24., 0.5, dark 0.55, 0., None)
      else if mem ["chair"; "bchair"]
      then Some ("fabric", 90., 0.5, dark 0.62, 0.04, None)
      else None in
    match spec with
    | None -> l
    | Some (sh, scale, bump, c2, bev, rough_o) ->
        let l = match rough_o with
          | None -> l
          | Some ro ->
              (* replace roughness=<num> value *)
              let key = "roughness=" in
              let rec find i =
                if i + String.length key > String.length l then l
                else if String.sub l i (String.length key) = key
                then begin
                  let j = ref (i + String.length key) in
                  while !j < String.length l
                        && ((l.[!j] >= '0' && l.[!j] <= '9')
                            || l.[!j] = '.') do incr j done;
                  String.sub l 0 i
                  ^ Printf.sprintf "roughness=%.2f" ro
                  ^ String.sub l !j (String.length l - !j)
                end else find (i + 1) in
              find 0 in
        let metal = if sh = "brushed" && replace_all l "metallic=" "" = l then ",metallic=0.9" else "" in
        let l = replace_all l "roughness="
                  (Printf.sprintf
                     "shader=\"%s\",scale=%.1f,bump=%.2f,color2=%s%s,roughness="
                     sh scale bump c2 metal) in
        if bev > 0. && replace_all l "box(" "" <> l then
          replace_all l " | mat("
            (Printf.sprintf " | bevel(all,%.3f,segs=4) | mat(" bev)
        else l
  end
(* extra rounded furniture pieces, from parsed base geometry *)
let extra_furniture l =
  let p = part_prefix l in
  let fs = floats_of l in
  (* box(dx,dy,dz*r(..),at=(x,y,0),z0=..) floats:
     dx dy dz a b x y 0 z0 .. colour.. *)
  match p, fs with
  | "sofa", dx :: dy :: _ :: _ :: _ :: x :: y :: _ ->
      (* 3 seat cushions + 3 tilted back cushions, fabric *)
      let out = Buffer.create 1024 in
      for i = 0 to 2 do
        let cy = y -. dy /. 2. +. dy *. (float_of_int i +. 0.5) /. 3. in
        Printf.bprintf out
          "%s = box(%.3f,%.3f,0.17,at=(%.3f,%.3f,0),z0=0.42) | bevel(all,0.07,segs=4) | mat(color=(0.88,0.86,0.79),roughness=0.92,shader=\"fabric\",scale=90,bump=0.55,color2=(0.55,0.53,0.47))\n"
          (name "seatcushion") (dx -. 0.12) (dy /. 3. -. 0.07)
          (x +. 0.03) cy;
        Printf.bprintf out
          "%s = box(0.20,%.3f,0.52,at=(0,0,0),z0=0) | bevel(all,0.08,segs=4) | rot(0,-14,0) | move(%.3f,%.3f,0.62) | mat(color=(0.85,0.83,0.76),roughness=0.92,shader=\"fabric\",scale=90,bump=0.55,color2=(0.53,0.51,0.45))\n"
          (name "backcushion") (dy /. 3. -. 0.07)
          (x -. dx /. 2. +. 0.16) cy
      done;
      Buffer.contents out
  | "matt", dx :: dy :: _ :: _ :: _ :: x :: y :: _ ->
      (* blanket over foot half + headboard at head end *)
      Printf.sprintf
        "%s = box(%.3f,%.3f,0.09,at=(%.3f,%.3f,0),z0=0.55) | bevel(all,0.04,segs=4) | mat(color=(0.62,0.70,0.78),roughness=0.95,shader=\"fabric\",scale=100,bump=0.55,color2=(0.38,0.45,0.52))\n%s = box(0.10,%.3f,1.05,at=(%.3f,%.3f,0),z0=0) | bevel(all,0.04,segs=4) | mat(color=(0.55,0.40,0.27),roughness=0.6,shader=\"wood\",scale=4.5,bump=0.35,color2=(0.25,0.17,0.10))\n"
        (name "blanket") (dx *. 0.52) (dy -. 0.06)
        (x +. dx *. 0.22) y
        (name "headboard") dy (x -. dx /. 2. -. 0.03) y
  | ("chair" | "bchair"), dx :: dy :: _ :: _ :: _ :: x :: y :: _ ->
      (* rebuild solid chair block: seat + back + 4 legs *)
      let out = Buffer.create 1024 in
      Printf.bprintf out
        "%s = box(%.3f,%.3f,0.09,at=(%.3f,%.3f,0),z0=0.44) | bevel(all,0.035,segs=4) | mat(color=(0.80,0.68,0.52),roughness=0.9,shader=\"fabric\",scale=90,bump=0.5,color2=(0.50,0.41,0.30))\n"
        (name "chairseat") dx dy x y;
      Printf.bprintf out
        "%s = box(%.3f,0.07,0.48,at=(%.3f,%.3f,0),z0=0.50) | bevel(all,0.03,segs=4) | mat(color=(0.76,0.63,0.47),roughness=0.9,shader=\"fabric\",scale=90,bump=0.5,color2=(0.47,0.38,0.27))\n"
        (name "chairback") dx x (y -. dy /. 2. +. 0.035);
      List.iter (fun (sx, sy) ->
        Printf.bprintf out
          "%s = cyl(0.022,0.45,at=(%.3f,%.3f,0.225)) | mat(color=(0.45,0.33,0.22),roughness=0.55,shader=\"wood\",scale=5,bump=0.3,color2=(0.22,0.15,0.09))\n"
          (name "chairleg") (x +. sx *. (dx /. 2. -. 0.05))
          (y +. sy *. (dy /. 2. -. 0.05)))
        [(-1.,-1.); (1.,-1.); (-1.,1.); (1.,1.)];
      Buffer.contents out
  | _ -> ""
let is_chair l =
  let p = part_prefix l in p = "chair" || p = "bchair"

let gen_pipe () =
  let ic = open_in base_pipe in
  let oc = open_out out_pipe in
  let rec loop () =
    match input_line ic with
    | exception End_of_file -> ()
    | l ->
      if starts_with l "camera(" || starts_with l "render(" then ()
      else if l = "t0 = 0" then
        output_string oc (Printf.sprintf "t0 = %.0f\n" tbase)
      else begin
        (* door swings: entry outward only, interior doors inward.
           Base pipe had entry inward and main-bath/dressing/kitchen
           outward; flip those four by hinge move() coords. *)
        let l = replace_all l "power=4.2" "power=5.2" in
        let l =
          if starts_with l "door" &&
             (let has sub = replace_all l sub "" <> l in
              has "move(0.250,5.300,0)")
          then replace_all l ",-105)" ",105)"
          else if starts_with l "door" &&
             (let has sub = replace_all l sub "" <> l in
              has "move(-5.100,-0.550,0)" ||
              has "move(-2.200,-0.300,0)" ||
              has "move(-0.400,2.600,0)")
          then replace_all l ",105)" ",-105)"
          else l in
        if is_chair l then output_string oc (extra_furniture l)
        else begin
          output_string oc (upgrade_line l ^ "\n");
          output_string oc (extra_furniture l)
        end
      end;
      loop () in
  loop (); close_in ic;
  additions ();
  output_string oc (Buffer.contents buf);
  output_string oc (camera_line () ^ "\n");
  output_string oc
    "render(size=(540,960),spp=16,frames=262,fps=4,ground=false,exposure=1.18)\n";
  close_out oc;
  Printf.printf "wrote %s additions=%d parts\n" out_pipe !n

let run cmd =
  Printf.printf "+ %s\n%!" cmd;
  let rc = Sys.command cmd in
  if rc <> 0 then (Printf.eprintf "FAILED rc=%d\n" rc; exit 1)

let test_frames () =
  gen_pipe ();
  let times = [1.5; 6.8; 11.8; 16.8; 21.8; 26.6; 31.1; 35.8; 40.6;
               47.8; 52.4; 56.9; 64.3] in
  List.iteri (fun i t ->
    run (Printf.sprintf
      "BOB_THREADS=4 BOB_FAST_SS=1 OCAMLRUNPARAM=o=20 ./bob eval --fast -q --size 540x960 --frames 1 --fps 5 --set t0=%.2f --render %s/ref_check_%02d.png %s"
      (tbase +. t) here i out_pipe)) times;
  run (Printf.sprintf
    "ffmpeg -y -v error -i %s/ref_check_%%02d.png -filter_complex tile=7x2 %s/ref_check_sheet.png"
    here here)

let film () =
  gen_pipe ();
  let dir = here ^ "/floorplan_ref_frames" in
  run ("mkdir -p " ^ dir);
  let t_start = Unix.gettimeofday () in
  (* 65.5 s at 4 fps = 262 frames, 4 chunks sequential *)
  for c = 0 to 3 do
    let first = c * 66 + 1 in
    let nfr = if c = 3 then 64 else 66 in
    let t0 = tbase +. float_of_int (c * 66) /. 4. in
    run (Printf.sprintf
      "BOB_THREADS=4 BOB_FAST_SS=1 OCAMLRUNPARAM=o=20 ./bob eval --fast -q --size 540x960 --frames %d --fps 4 --set t0=%.2f --render %s/chunk%d.y4m %s"
      nfr t0 dir c out_pipe);
    run (Printf.sprintf
      "ffmpeg -y -v error -i %s/chunk%d.y4m -start_number %d %s/f%%03d.png && rm %s/chunk%d.y4m"
      dir c first dir dir c)
  done;
  let render_s = Unix.gettimeofday () -. t_start in
  (* labels: yellow bold, black outline, bottom centre, side rules *)
  let font = "/usr/share/fonts/opentype/noto/NotoSerifCJK-Bold.ttc" in
  let draw = String.concat "," (List.map (fun (a, b, txt) ->
    Printf.sprintf
      "drawtext=fontfile=%s:text='— %s —':fontsize=44:fontcolor=0xFFE600:borderw=3:bordercolor=black:x=(w-text_w)/2:y=h-150:enable='between(t,%.2f,%.2f)'"
      font txt a b) labels) in
  run (Printf.sprintf
    "ffmpeg -y -v error -framerate 4 -i %s/f%%03d.png -vf \"%s,fps=12\" -c:v libx264 -pix_fmt yuv420p -crf 19 -preset veryfast %s/floorplan_ref_walk.mp4"
    dir draw here);
  Printf.printf "render_s=%.1f total_s=%.1f\n" render_s
    (Unix.gettimeofday () -. t_start)

let stills () =
  gen_pipe ();
  (* modelling check stills only: living sofa close, bedroom,
     kitchen/bath materials.  No film. *)
  List.iter (fun (tag, t) ->
    run (Printf.sprintf
      "BOB_THREADS=4 BOB_FAST_SS=2 OCAMLRUNPARAM=o=20 ./bob eval --fast -q --size 720x960 --frames 1 --fps 5 --set t0=%.2f --render %s/model_check_%s.png %s"
      (tbase +. t) here tag out_pipe))
    [("living", 11.8); ("bedroom", 35.8); ("kitchen", 26.6);
     ("master", 52.4)]

let () =
  match Sys.argv with
  | [| _; "test" |] -> test_frames ()
  | [| _; "stills" |] -> stills ()
  | [| _; "film" |] -> film ()
  | _ -> gen_pipe ()
