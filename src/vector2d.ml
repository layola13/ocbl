(* vector2d.ml - Flash-like vector 2D animation engine, inside the
   Blender plugin (canonical implementation; bench/shots/vector2d.py
   is the Python reference mirror).  Shapes (rect/circle/ellipse/
   polygon/bezier/text), gradient/stroke paint, symbols/movieclips
   with nested timelines, layers, keyframes, motion tween
   (position/scale/rotation/opacity + easing), shape tween (polygon
   points), frame labels, loop, onion skin.  Export SVG per frame +
   animated SVG here; raster frames are RGB bytes consumed by the
   plugin render/export path (Export.png/gif/y4m in blender_common).
   Residuals: no GUI editor, no ActionScript, no bone IK yet,
   rasterisation approximation (bezier flatten, gradient by y,
   stroke by segment distance, stroke-font text). *)

type rgb = int * int * int
type paint = NoFill | Solid of rgb | Gradient of string * (float * rgb) list
type seg = M of float * float | L of float * float
         | C of float * float * float * float * float * float | Z
type kind =
  | Rect of float * float * float * float        (* x y w h *)
  | Circle of float * float * float              (* cx cy r *)
  | Ellipse of float * float * float * float
  | Polygon of (float * float) list
  | Bezier of seg list
  | Text of string * float                       (* text, cap height *)
type shape = { kind : kind; fill : paint; stroke : rgb option;
               stroke_w : float }
let shape ?(fill = Solid (0,0,0)) ?stroke ?(stroke_w = 1.) kind =
  { kind; fill; stroke; stroke_w }

type transform = { x : float; y : float; sx : float; sy : float;
                   rot : float; opacity : float }
let tf ?(x=0.) ?(y=0.) ?(sx=1.) ?(sy=1.) ?(rot=0.) ?(opacity=1.) () =
  { x; y; sx; sy; rot; opacity }

type keyframe = { frame : int; tf : transform;
                  points : (float * float) list option;
                  easing : string; label : string }
let kf ?(tf = tf ()) ?points ?(easing = "linear") ?(label = "") frame =
  { frame; tf; points; easing; label }

type target = Shape of shape | Instance of symbol
and track = { target : target; keys : keyframe list }
and layer = { lname : string; tracks : track list; visible : bool }
and symbol = { name : string; duration : int; fps : int; loop : bool;
               layers : layer list }
let track target keys =
  { target; keys = List.sort (fun a b -> compare a.frame b.frame) keys }
let layer ?(visible = true) lname tracks = { lname; tracks; visible }
let symbol ?(fps = 12) ?(loop = true) name duration layers =
  { name; duration; fps; loop; layers }

(* easing *)
let ease name t =
  let t = max 0. (min 1. t) in
  match name with
  | "linear" -> t
  | "ease-in" -> t *. t
  | "ease-out" -> 1. -. (1. -. t) *. (1. -. t)
  | "ease-in-out" ->
      if t < 0.5 then 2. *. t *. t
      else 1. -. ((-.2. *. t +. 2.) ** 2.) /. 2.
  | "bounce" ->
      let n = 7.5625 and d = 2.75 in
      if t < 1. /. d then n *. t *. t
      else if t < 2. /. d then let t = t -. 1.5 /. d in n*.t*.t +. 0.75
      else if t < 2.5 /. d then let t = t -. 2.25 /. d in n*.t*.t +. 0.9375
      else let t = t -. 2.625 /. d in n *. t *. t +. 0.984375
  | "back" ->
      let c = 1.70158 and u = t -. 1. in
      1. +. (c +. 1.) *. u *. u *. u +. c *. u *. u
  | _ -> failwith ("vector2d: unknown easing " ^ name)

(* affine matrix a b c d e f *)
type mat = float * float * float * float * float * float
let ident : mat = (1.,0.,0.,1.,0.,0.)
let mat_mul (a,b,c,d,e,f) (g,h,i,j,k,l) : mat =
  (a*.g+.c*.h, b*.g+.d*.h, a*.i+.c*.j, b*.i+.d*.j, a*.k+.c*.l+.e, b*.k+.d*.l+.f)
let mat_apply (a,b,c,d,e,f) (x,y) = (a*.x+.c*.y+.e, b*.x+.d*.y+.f)
let tf_mat t : mat =
  let r = t.rot *. Float.pi /. 180. in
  let co = cos r and si = sin r in
  (co*.t.sx, si*.t.sx, -.si*.t.sy, co*.t.sy, t.x, t.y)
let lerp a b t = a +. (b -. a) *. t
let tf_lerp a b t =
  { x = lerp a.x b.x t; y = lerp a.y b.y t;
    sx = lerp a.sx b.sx t; sy = lerp a.sy b.sy t;
    rot = lerp a.rot b.rot t; opacity = lerp a.opacity b.opacity t }

let track_sample tr frame =
  match tr.keys with
  | [] -> failwith "vector2d: track without keyframes"
  | first :: _ ->
      let last = List.nth tr.keys (List.length tr.keys - 1) in
      if frame <= first.frame then (first.tf, first.points)
      else if frame >= last.frame then (last.tf, last.points)
      else
        let rec go = function
          | a :: (b :: _ as rest) ->
              if a.frame <= frame && frame <= b.frame then
                let raw = float_of_int (frame - a.frame)
                          /. float_of_int (b.frame - a.frame) in
                let t = ease a.easing raw in
                let pts = match a.points, b.points with
                  | Some pa, Some pb ->
                      if List.length pa <> List.length pb then
                        failwith "vector2d: shape tween point count differs";
                      Some (List.map2 (fun (x1,y1) (x2,y2) ->
                        (lerp x1 x2 t, lerp y1 y2 t)) pa pb)
                  | Some pa, None -> Some pa
                  | _ -> None in
                (tf_lerp a.tf b.tf t, pts)
              else go rest
          | _ -> assert false in
        go tr.keys

let labels sym =
  List.concat_map (fun lay ->
    List.concat_map (fun tr ->
      List.filter_map (fun k ->
        if k.label = "" then None else Some (k.label, k.frame)) tr.keys)
      lay.tracks) sym.layers

type flat = shape * mat * float * (float * float) list option
let rec sample ?(parent = ident) ?(opacity = 1.) sym frame : flat list =
  let f = if sym.loop then ((frame mod sym.duration) + sym.duration)
                             mod sym.duration
          else max 0 (min frame (sym.duration - 1)) in
  List.concat_map (fun lay ->
    if not lay.visible then [] else
    List.concat_map (fun tr ->
      let (t, pts) = track_sample tr f in
      let m = mat_mul parent (tf_mat t) in
      let op = opacity *. t.opacity in
      match tr.target with
      | Instance inner -> sample ~parent:m ~opacity:op inner f
      | Shape s -> [(s, m, op, pts)]) lay.tracks) sym.layers

let onion_skin sym frame before after =
  List.filter_map (fun off ->
    if off = 0 then None else
    let fade = 0.35 /. float_of_int (abs off) in
    Some (off, List.map (fun (s,m,op,p) -> (s,m,op*.fade,p))
                  (sample sym (frame + off))))
    (List.init (before + after + 1) (fun i -> i - before))

(* stroke font: glyphs as polylines in a 0..0.7 x 0..1 box (y down) *)
let glyph c : (float * float) list list =
  let p = List.map (fun (x,y) -> (x *. 0.7, y)) in
  List.map p (match Char.uppercase_ascii c with
  | 'A' -> [[(0.,1.);(0.5,0.);(1.,1.)];[(0.22,0.65);(0.78,0.65)]]
  | 'B' -> [[(0.,0.);(0.,1.)];[(0.,0.);(0.65,0.);(0.85,0.25);(0.65,0.5);(0.,0.5)];
            [(0.,0.5);(0.7,0.5);(0.9,0.75);(0.7,1.);(0.,1.)]]
  | 'C' -> [[(1.,0.2);(0.6,0.);(0.2,0.15);(0.,0.5);(0.2,0.85);(0.6,1.);(1.,0.8)]]
  | 'D' -> [[(0.,0.);(0.,1.)];[(0.,0.);(0.6,0.);(1.,0.5);(0.6,1.);(0.,1.)]]
  | 'E' -> [[(1.,0.);(0.,0.);(0.,1.);(1.,1.)];[(0.,0.5);(0.75,0.5)]]
  | 'F' -> [[(1.,0.);(0.,0.);(0.,1.)];[(0.,0.5);(0.75,0.5)]]
  | 'G' -> [[(1.,0.2);(0.6,0.);(0.2,0.15);(0.,0.5);(0.2,0.85);(0.6,1.);(1.,0.85);
             (1.,0.55);(0.6,0.55)]]
  | 'H' -> [[(0.,0.);(0.,1.)];[(1.,0.);(1.,1.)];[(0.,0.5);(1.,0.5)]]
  | 'I' -> [[(0.5,0.);(0.5,1.)];[(0.15,0.);(0.85,0.)];[(0.15,1.);(0.85,1.)]]
  | 'K' -> [[(0.,0.);(0.,1.)];[(1.,0.);(0.,0.55)];[(0.3,0.38);(1.,1.)]]
  | 'L' -> [[(0.,0.);(0.,1.);(1.,1.)]]
  | 'M' -> [[(0.,1.);(0.,0.);(0.5,0.55);(1.,0.);(1.,1.)]]
  | 'N' -> [[(0.,1.);(0.,0.);(1.,1.);(1.,0.)]]
  | 'O' | '0' -> [[(0.5,0.);(0.9,0.15);(1.,0.5);(0.9,0.85);(0.5,1.);(0.1,0.85);
                   (0.,0.5);(0.1,0.15);(0.5,0.)]]
  | 'P' -> [[(0.,1.);(0.,0.);(0.7,0.);(1.,0.25);(0.7,0.5);(0.,0.5)]]
  | 'R' -> [[(0.,1.);(0.,0.);(0.7,0.);(1.,0.25);(0.7,0.5);(0.,0.5)];
            [(0.45,0.5);(1.,1.)]]
  | 'S' -> [[(1.,0.18);(0.6,0.);(0.15,0.12);(0.05,0.38);(0.5,0.52);(0.92,0.62);
             (0.85,0.88);(0.4,1.);(0.,0.82)]]
  | 'T' -> [[(0.,0.);(1.,0.)];[(0.5,0.);(0.5,1.)]]
  | 'U' -> [[(0.,0.);(0.,0.75);(0.25,1.);(0.75,1.);(1.,0.75);(1.,0.)]]
  | 'V' -> [[(0.,0.);(0.5,1.);(1.,0.)]]
  | 'W' -> [[(0.,0.);(0.25,1.);(0.5,0.35);(0.75,1.);(1.,0.)]]
  | 'Y' -> [[(0.,0.);(0.5,0.45);(1.,0.)];[(0.5,0.45);(0.5,1.)]]
  | '1' -> [[(0.3,0.2);(0.6,0.);(0.6,1.)]]
  | '2' -> [[(0.1,0.25);(0.45,0.);(0.9,0.2);(0.9,0.45);(0.,1.);(1.,1.)]]
  | '3' -> [[(0.1,0.15);(0.6,0.);(0.9,0.25);(0.6,0.5);(0.9,0.7);(0.6,1.);(0.1,0.85)]]
  | '/' -> [[(0.85,0.);(0.15,1.)]]
  | '-' -> [[(0.1,0.5);(0.9,0.5)]]
  | '>' -> [[(0.15,0.15);(0.85,0.5);(0.15,0.85)]]
  | '.' -> [[(0.45,0.95);(0.55,0.95)]]
  | '+' -> [[(0.5,0.2);(0.5,0.8)];[(0.2,0.5);(0.8,0.5)]]
  | ' ' -> []
  | _ -> [[(0.,0.);(1.,0.);(1.,1.);(0.,1.);(0.,0.)]])
let text_width text size =
  float_of_int (String.length text) *. size *. 0.85
let text_polylines text size =
  let out = ref [] in
  String.iteri (fun i c ->
    let ox = float_of_int i *. size *. 0.85 -. text_width text size /. 2. in
    List.iter (fun line ->
      out := List.map (fun (x,y) ->
        (ox +. x *. size, (y -. 0.5) *. size)) line :: !out)
      (glyph c)) text;
  List.rev !out

let outline s pts : (float * float) list =
  match s.kind, pts with
  | Polygon _, Some p -> p
  | Polygon p, None -> p
  | Rect (x,y,w,h), _ -> [(x,y);(x+.w,y);(x+.w,y+.h);(x,y+.h)]
  | Circle (cx,cy,r), _ ->
      List.init 48 (fun i -> let a = float_of_int i *. 2. *. Float.pi /. 48. in
        (cx +. r *. cos a, cy +. r *. sin a))
  | Ellipse (cx,cy,rx,ry), _ ->
      List.init 48 (fun i -> let a = float_of_int i *. 2. *. Float.pi /. 48. in
        (cx +. rx *. cos a, cy +. ry *. sin a))
  | Bezier segs, _ ->
      let pts = ref [] and cur = ref (0.,0.) and start = ref (0.,0.) in
      List.iter (function
        | M (x,y) -> cur := (x,y); start := (x,y); pts := (x,y) :: !pts
        | L (x,y) -> cur := (x,y); pts := (x,y) :: !pts
        | C (x1,y1,x2,y2,x,y) ->
            let (x0,y0) = !cur in
            for i = 1 to 24 do
              let t = float_of_int i /. 24. and u = 1. -. float_of_int i /. 24. in
              pts := (u**3.*.x0+.3.*.u*.u*.t*.x1+.3.*.u*.t*.t*.x2+.t**3.*.x,
                      u**3.*.y0+.3.*.u*.u*.t*.y1+.3.*.u*.t*.t*.y2+.t**3.*.y)
                     :: !pts
            done; cur := (x,y)
        | Z -> pts := !start :: !pts; cur := !start) segs;
      List.rev !pts
  | Text _, _ -> []

(* SVG export *)
let hex (r,g,b) = Printf.sprintf "#%02x%02x%02x" r g b
let paint_attrs s =
  let f = match s.fill with
    | NoFill -> "fill=\"none\""
    | Solid c -> Printf.sprintf "fill=\"%s\"" (hex c)
    | Gradient (gid, _) -> Printf.sprintf "fill=\"url(#%s)\"" gid in
  match s.stroke with
  | Some c -> Printf.sprintf "%s stroke=\"%s\" stroke-width=\"%0.2f\""
                f (hex c) s.stroke_w
  | None -> f
let shape_svg s pts =
  match s.kind with
  | Rect (x,y,w,h) ->
      Printf.sprintf "<rect x=\"%0.2f\" y=\"%0.2f\" width=\"%0.2f\" \
                      height=\"%0.2f\" %s/>" x y w h (paint_attrs s)
  | Circle (cx,cy,r) ->
      Printf.sprintf "<circle cx=\"%0.2f\" cy=\"%0.2f\" r=\"%0.2f\" %s/>"
        cx cy r (paint_attrs s)
  | Ellipse (cx,cy,rx,ry) ->
      Printf.sprintf "<ellipse cx=\"%0.2f\" cy=\"%0.2f\" rx=\"%0.2f\" \
                      ry=\"%0.2f\" %s/>" cx cy rx ry (paint_attrs s)
  | Polygon _ ->
      let p = outline s pts in
      Printf.sprintf "<polygon points=\"%s\" %s/>"
        (String.concat " " (List.map (fun (x,y) ->
           Printf.sprintf "%0.2f,%0.2f" x y) p)) (paint_attrs s)
  | Bezier segs ->
      let d = String.concat " " (List.map (function
        | M (x,y) -> Printf.sprintf "M%0.2f %0.2f" x y
        | L (x,y) -> Printf.sprintf "L%0.2f %0.2f" x y
        | C (a,b,c,d,x,y) ->
            Printf.sprintf "C%0.2f %0.2f %0.2f %0.2f %0.2f %0.2f" a b c d x y
        | Z -> "Z") segs) in
      Printf.sprintf "<path d=\"%s\" %s/>" d (paint_attrs s)
  | Text (text, size) ->
      let col = match s.stroke, s.fill with
        | Some c, _ -> c | _, Solid c -> c | _ -> (0,0,0) in
      String.concat "" (List.map (fun line ->
        Printf.sprintf "<polyline fill=\"none\" stroke=\"%s\" \
                        stroke-width=\"%0.2f\" stroke-linecap=\"round\" \
                        points=\"%s\"/>" (hex col) s.stroke_w
          (String.concat " " (List.map (fun (x,y) ->
             Printf.sprintf "%0.2f,%0.2f" x y) line)))
        (text_polylines text size))
let gradients flat =
  let seen = ref [] in
  List.iter (fun (s,_,_,_) -> match s.fill with
    | Gradient (gid, stops) ->
        if not (List.mem_assoc gid !seen) then seen := (gid, stops) :: !seen
    | _ -> ()) flat;
  List.rev !seen
let defs_svg grads =
  "<defs>" ^ String.concat "" (List.map (fun (gid, stops) ->
    Printf.sprintf "<linearGradient id=\"%s\" x1=\"0\" y1=\"0\" x2=\"0\" \
                    y2=\"1\">%s</linearGradient>" gid
      (String.concat "" (List.map (fun (o,c) ->
         Printf.sprintf "<stop offset=\"%0.3f\" stop-color=\"%s\"/>"
           o (hex c)) stops))) grads) ^ "</defs>"
let flat_svg flat =
  String.concat "" (List.map (fun (s,(a,b,c,d,e,f),op,pts) ->
    Printf.sprintf "<g transform=\"matrix(%0.4f %0.4f %0.4f %0.4f %0.4f %0.4f)\" \
                    opacity=\"%0.3f\">%s</g>"
      a b c d e f op (shape_svg s pts)) flat)
let frame_svg ?(w=640) ?(h=360) ?(bg=(255,255,255)) sym frame =
  let flat = sample sym frame in
  Printf.sprintf "<svg xmlns=\"http://www.w3.org/2000/svg\" width=\"%d\" \
    height=\"%d\" viewBox=\"0 0 %d %d\">%s<rect width=\"%d\" height=\"%d\" \
    fill=\"%s\"/>%s</svg>\n"
    w h w h (defs_svg (gradients flat)) w h (hex bg) (flat_svg flat)
let animated_svg ?(w=640) ?(h=360) ?(bg=(255,255,255)) sym =
  let n = sym.duration in
  let dur = float_of_int n /. float_of_int sym.fps in
  let flats = List.init n (sample sym) in
  let grads = gradients (List.concat flats) in
  let css = Buffer.create 4096 and groups = Buffer.create 65536 in
  List.iteri (fun f flat ->
    let a = 100. *. float_of_int f /. float_of_int n in
    let b = 100. *. float_of_int (f+1) /. float_of_int n in
    Buffer.add_string css (Printf.sprintf
      "@keyframes v%d{0%%,%0.3f%%{opacity:0}%0.3f%%,%0.3f%%{opacity:1}\
       %0.3f%%,100%%{opacity:0}}.f%d{opacity:0;animation:v%d %0.3fs \
       steps(1,end) infinite}"
      f a (a+. 0.001) b (min (b+. 0.001) 100.) f f dur);
    Buffer.add_string groups
      (Printf.sprintf "<g class=\"f%d\">%s</g>" f (flat_svg flat))) flats;
  Printf.sprintf "<svg xmlns=\"http://www.w3.org/2000/svg\" width=\"%d\" \
    height=\"%d\" viewBox=\"0 0 %d %d\"><style>%s</style>%s\
    <rect width=\"%d\" height=\"%d\" fill=\"%s\"/>%s</svg>\n"
    w h w h (Buffer.contents css) (defs_svg grads) w h (hex bg)
    (Buffer.contents groups)

(* rasterise to RGB bytes for the plugin render/export path *)
let gradient_at stops t =
  let st = List.sort (fun (a,_) (b,_) -> compare a b) stops in
  match st with
  | [] -> (0,0,0)
  | (o0,c0) :: _ when t <= o0 -> c0
  | _ ->
      let rec go = function
        | [( _, c)] -> c
        | (o1,(r1,g1,b1)) :: ((o2,(r2,g2,b2)) :: _ as rest) ->
            if t <= o2 then
              let u = if o2 = o1 then 0. else (t-.o1)/.(o2-.o1) in
              (int_of_float (lerp (float_of_int r1) (float_of_int r2) u),
               int_of_float (lerp (float_of_int g1) (float_of_int g2) u),
               int_of_float (lerp (float_of_int b1) (float_of_int b2) u))
            else go rest
        | [] -> (0,0,0) in
      go st
let rasterise ?(w=640) ?(h=360) ?(bg=(255,255,255)) sym frame =
  let img = Bytes.make (w*h*3) '\000' in
  let (br,bgc,bb) = bg in
  for i = 0 to w*h-1 do
    Bytes.set img (i*3) (Char.chr br);
    Bytes.set img (i*3+1) (Char.chr bgc);
    Bytes.set img (i*3+2) (Char.chr bb)
  done;
  let blend x y (r,g,b) alpha =
    let alpha = max 0. (min 1. alpha) in
    if x >= 0 && x < w && y >= 0 && y < h && alpha > 0. then begin
      let i = (y*w+x)*3 in
      let mix old v = Char.chr (int_of_float
        (lerp (float_of_int (Char.code old)) (float_of_int v) alpha)) in
      Bytes.set img i (mix (Bytes.get img i) r);
      Bytes.set img (i+1) (mix (Bytes.get img (i+1)) g);
      Bytes.set img (i+2) (mix (Bytes.get img (i+2)) b)
    end in
  let in_poly poly x y =
    let inside = ref false in
    let arr = Array.of_list poly in
    let n = Array.length arr in
    for i = 0 to n-1 do
      let (x1,y1) = arr.(i) and (x2,y2) = arr.((i+1) mod n) in
      if (y1 > y) <> (y2 > y) then
        let xi = x1 +. (y-.y1) *. (x2-.x1) /. (y2-.y1) in
        if x < xi then inside := not !inside
    done; !inside in
  let seg_dist (px,py) (ax,ay) (bx,by) =
    let dx = bx-.ax and dy = by-.ay in
    let len2 = dx*.dx +. dy*.dy in
    let t = if len2 = 0. then 0.
            else max 0. (min 1. (((px-.ax)*.dx+.(py-.ay)*.dy)/.len2)) in
    let cx = ax+.t*.dx and cy = ay+.t*.dy in
    sqrt ((px-.cx)**2. +. (py-.cy)**2.) in
  List.iter (fun (s,m,op,pts) ->
    let lines = match s.kind with
      | Text (text,size) ->
          List.map (List.map (mat_apply m)) (text_polylines text size)
      | _ -> [] in
    let poly = List.map (mat_apply m) (outline s pts) in
    let all = poly @ List.concat lines in
    if all <> [] then begin
      let ys = List.map snd all in
      let ymin = List.fold_left min 1e9 ys
      and ymax = List.fold_left max (-1e9) ys in
      (* scanline fill *)
      (match s.fill, poly with
       | NoFill, _ | _, [] -> ()
       | fill, _ ->
           let arr = Array.of_list poly in
           let n = Array.length arr in
           let y0 = max 0 (int_of_float ymin)
           and y1 = min (h-1) (int_of_float ymax) in
           for y = y0 to y1 do
             let fy = float_of_int y +. 0.5 in
             let xs = ref [] in
             for i = 0 to n-1 do
               let (x1,y1) = arr.(i) and (x2,y2) = arr.((i+1) mod n) in
               if (y1 > fy) <> (y2 > fy) then
                 xs := (x1 +. (fy-.y1) *. (x2-.x1) /. (y2-.y1)) :: !xs
             done;
             let xs = List.sort compare !xs in
             let col = match fill with
               | Solid c -> c
               | Gradient (_, stops) ->
                   gradient_at stops
                     (if ymax = ymin then 0.
                      else (fy-.ymin)/.(ymax-.ymin))
               | NoFill -> (0,0,0) in
             let rec spans = function
               | a :: b :: rest ->
                   for x = max 0 (int_of_float (ceil a))
                       to min (w-1) (int_of_float (floor b)) do
                     blend x y col op
                   done; spans rest
               | _ -> () in
             spans xs
           done);
      (* stroke: stamp discs along segments *)
      let stroke_col = match s.stroke, s.kind with
        | Some c, _ -> Some c
        | None, Text _ ->
            (match s.fill with Solid c -> Some c | _ -> None)
        | None, _ -> None in
      (match stroke_col with
       | None -> ()
       | Some c ->
           let r = s.stroke_w /. 2. in
           let stamp (cx,cy) =
             for y = int_of_float (cy-.r) to int_of_float (cy+.r) do
               for x = int_of_float (cx-.r) to int_of_float (cx+.r) do
                 let dx = float_of_int x+.0.5-.cx
                 and dy = float_of_int y+.0.5-.cy in
                 if dx*.dx+.dy*.dy <= r*.r+.0.25 then blend x y c op
               done
             done in
           let stroke_line line =
             let rec go = function
               | (ax,ay) :: ((bx,by) :: _ as rest) ->
                   let len = sqrt ((bx-.ax)**2. +. (by-.ay)**2.) in
                   let steps = max 1 (int_of_float (len *. 2.)) in
                   for i = 0 to steps do
                     let t = float_of_int i /. float_of_int steps in
                     stamp (ax+.(bx-.ax)*.t, ay+.(by-.ay)*.t)
                   done; go rest
               | [a] -> stamp a
               | [] -> () in
             go line in
           let closed = match poly with
             | [] -> [] | p -> [p @ [List.hd p]] in
           List.iter stroke_line (lines @ closed))
    end) (sample sym frame);
  img

(* ---- SA/SLA intro scene, made with our Blender plugin ---- *)
let intro_scene () =
  let bg = shape ~fill:(Gradient ("introbg",
      [(0.,(10,16,40)); (1.,(28,60,110))])) (Rect (0.,0.,640.,360.)) in
  let grid_line x =
    track (Shape (shape ~fill:NoFill ~stroke:(70,120,190) ~stroke_w:1.
                    (Polygon [(x,0.);(x,360.)])))
      [kf 0; kf 71] in
  let dot cx cy r col =
    shape ~fill:(Solid col) (Circle (cx,cy,r)) in
  let particles = symbol "particles" 72
    [layer "dots" (List.init 14 (fun i ->
       let x = 40. +. float_of_int (i*47 mod 560)
       and y = 30. +. float_of_int (i*83 mod 300) in
       track (Shape (dot 0. 0. (2. +. float_of_int (i mod 3))
                       (140,200,255)))
         [kf ~tf:(tf ~x ~y ~opacity:0.25 ()) 0;
          kf ~tf:(tf ~x:(x+.30.) ~y:(y-.40.) ~opacity:0.9 ()) 71]))] in
  let sa = shape ~fill:NoFill ~stroke:(255,255,255) ~stroke_w:10.
             (Text ("SA", 120.)) in
  let sla = shape ~fill:NoFill ~stroke:(255,210,80) ~stroke_w:8.
              (Text ("SLA", 84.)) in
  let sub = shape ~fill:NoFill ~stroke:(190,225,255) ~stroke_w:3.
              (Text ("SAFE ASM", 30.)) in
  let flow = shape ~fill:NoFill ~stroke:(160,255,190) ~stroke_w:3.5
               (Text ("SLA > SA", 34.)) in
  let fast = shape ~fill:NoFill ~stroke:(255,255,255) ~stroke_w:3.
               (Text ("COMPILE FAST", 28.)) in
  let sq = [(-26.,-26.);(0.,-26.);(26.,-26.);(26.,0.);(26.,26.);
            (0.,26.);(-26.,26.);(-26.,0.)] in
  let rd = List.map (fun d -> let a = d *. Float.pi /. 180. in
              (26. *. cos a, 26. *. sin a))
             [225.;270.;315.;0.;45.;90.;135.;180.] in
  let morph = shape ~fill:(Gradient ("morph",
      [(0.,(120,220,255));(1.,(60,90,230))]))
      ~stroke:(220,245,255) ~stroke_w:2. (Polygon sq) in
  let bar h col = shape ~fill:(Solid col) (Rect (0.,-.h,34.,h)) in
  symbol ~fps:12 "sa_sla_intro" 72 [
    layer "bg" [track (Shape bg) [kf ~label:"intro" 0]];
    layer "grid" (List.init 8 (fun i -> grid_line (80. *. float_of_int i)));
    layer "particles" [track (Instance particles) [kf 0]];
    layer "morph" [track (Shape morph) [
      kf ~tf:(tf ~x:90. ~y:290. ()) ~points:sq ~easing:"ease-in-out" 0;
      kf ~tf:(tf ~x:320. ~y:296. ~rot:90. ()) ~points:rd
         ~easing:"bounce" 36;
      kf ~tf:(tf ~x:550. ~y:290. ~rot:180. ()) ~points:sq 71]];
    layer "bars" [
      track (Shape (bar 90. (90,200,140)))
        [kf ~tf:(tf ~x:470. ~y:330. ~sy:0.05 ()) ~easing:"ease-out" 40;
         kf ~tf:(tf ~x:470. ~y:330. ()) 58];
      track (Shape (bar 45. (240,170,80)))
        [kf ~tf:(tf ~x:520. ~y:330. ~sy:0.05 ()) ~easing:"ease-out" 44;
         kf ~tf:(tf ~x:520. ~y:330. ()) 62]];
    layer "title" [
      track (Shape sa) [
        kf ~tf:(tf ~x:190. ~y:120. ~sx:0.2 ~sy:0.2 ~opacity:0. ())
           ~easing:"back" ~label:"sa" 0;
        kf ~tf:(tf ~x:190. ~y:120. ()) 18;
        kf ~tf:(tf ~x:190. ~y:112. ()) 71];
      track (Shape sla) [
        kf ~tf:(tf ~x:820. ~y:128. ~opacity:0. ()) ~easing:"ease-out" 12;
        kf ~tf:(tf ~x:455. ~y:128. ()) ~label:"sla" 30;
        kf ~tf:(tf ~x:455. ~y:120. ()) 71];
      track (Shape sub) [
        kf ~tf:(tf ~x:320. ~y:215. ~opacity:0. ()) 20;
        kf ~tf:(tf ~x:320. ~y:205. ()) 36;
        kf ~tf:(tf ~x:320. ~y:205. ()) 71];
      track (Shape flow) [
        kf ~tf:(tf ~x:190. ~y:262. ~opacity:0. ()) 34;
        kf ~tf:(tf ~x:190. ~y:262. ()) 48;
        kf ~tf:(tf ~x:190. ~y:262. ()) 71];
      track (Shape fast) [
        kf ~tf:(tf ~x:455. ~y:262. ~opacity:0. ()) 46;
        kf ~tf:(tf ~x:455. ~y:262. ()) ~label:"end" 60;
        kf ~tf:(tf ~x:455. ~y:262. ()) 71]];
  ]
