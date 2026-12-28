(* Reference-image contour calibration + surface projection/fit.
   Astra P0: multi-view silhouette extraction, orthographic
   projection of a triangle soup, contour error metrics
   (IoU / chamfer / Hausdorff via boundary points), and an
   automatic parameter-adjustment loop (bounded Nelder-Mead +
   coordinate polish) that drives a parametric model toward
   reference silhouettes.  Pure OCaml, no dependencies, so it
   can run in the plugin, in tests, and in batch calibration.

   Coordinate conventions: masks are row-major, y down (image).
   Orthographic views map world (x,y,z) to image (u,v) with
   v down: front = (x,-z), side = (y,-z), top = (x,y), or a
   caller-supplied orthonormal basis (right, up). *)

type mask = { w : int; h : int; px : bool array }

let mask_make w h = { w; h; px = Array.make (w * h) false }
let mask_get m x y =
  x >= 0 && x < m.w && y >= 0 && y < m.h && m.px.(y * m.w + x)
let mask_set m x y v =
  if x >= 0 && x < m.w && y >= 0 && y < m.h then
    m.px.(y * m.w + x) <- v
let mask_count m =
  Array.fold_left (fun a b -> if b then a + 1 else a) 0 m.px

(* ---------- silhouette extraction from raster images ---------- *)

(* Threshold a luminance/alpha raster into a silhouette.
   [data] is packed bytes, [channels] 1 (grey), 3 (RGB) or
   4 (RGBA).  Foreground = alpha above [alpha_min] when RGBA,
   else luminance distance from the corner background colour
   above [dist_min] (reference photos on a plain backdrop). *)
let silhouette_of_raster ~w ~h ~channels ~data
    ?(alpha_min = 128) ?(dist_min = 40.0) () =
  let m = mask_make w h in
  let lum i =
    if channels = 1 then float_of_int (Char.code data.[i])
    else
      let r = float_of_int (Char.code data.[i])
      and g = float_of_int (Char.code data.[i + 1])
      and b = float_of_int (Char.code data.[i + 2]) in
      0.299 *. r +. 0.587 *. g +. 0.114 *. b in
  let bg = lum 0 in
  for y = 0 to h - 1 do
    for x = 0 to w - 1 do
      let i = (y * w + x) * channels in
      let fg =
        if channels = 4 then Char.code data.[i + 3] >= alpha_min
        else abs_float (lum i -. bg) >= dist_min in
      m.px.(y * w + x) <- fg
    done
  done;
  m

(* Keep only the largest 4-connected component (drops backdrop
   clutter / text / secondary objects in reference sheets). *)
let largest_component m =
  let label = Array.make (m.w * m.h) (-1) in
  let best = ref (-1) and best_n = ref 0 and cur = ref 0 in
  let stack = Array.make (m.w * m.h) 0 in
  for s = 0 to m.w * m.h - 1 do
    if m.px.(s) && label.(s) < 0 then begin
      let sp = ref 0 and n = ref 0 in
      stack.(0) <- s; label.(s) <- !cur;
      while !sp >= 0 do
        let p = stack.(!sp) in decr sp; incr n;
        let x = p mod m.w and y = p / m.w in
        let visit q =
          if m.px.(q) && label.(q) < 0 then begin
            label.(q) <- !cur; incr sp; stack.(!sp) <- q
          end in
        if x > 0 then visit (p - 1);
        if x + 1 < m.w then visit (p + 1);
        if y > 0 then visit (p - m.w);
        if y + 1 < m.h then visit (p + m.w)
      done;
      if !n > !best_n then begin best_n := !n; best := !cur end;
      incr cur
    end
  done;
  let out = mask_make m.w m.h in
  if !best >= 0 then
    for i = 0 to m.w * m.h - 1 do
      out.px.(i) <- label.(i) = !best
    done;
  out

(* Fill interior holes (scanline flood from the border). *)
let fill_holes m =
  let outside = Array.make (m.w * m.h) false in
  let stack = Array.make (m.w * m.h) 0 and sp = ref (-1) in
  let push p =
    if not m.px.(p) && not outside.(p) then begin
      outside.(p) <- true; incr sp; stack.(!sp) <- p
    end in
  for x = 0 to m.w - 1 do push x; push ((m.h - 1) * m.w + x) done;
  for y = 0 to m.h - 1 do push (y * m.w); push (y * m.w + m.w - 1) done;
  while !sp >= 0 do
    let p = stack.(!sp) in decr sp;
    let x = p mod m.w and y = p / m.w in
    if x > 0 then push (p - 1);
    if x + 1 < m.w then push (p + 1);
    if y > 0 then push (p - m.w);
    if y + 1 < m.h then push (p + m.w)
  done;
  let out = mask_make m.w m.h in
  for i = 0 to m.w * m.h - 1 do out.px.(i) <- not outside.(i) done;
  out

let silhouette_clean m = fill_holes (largest_component m)

(* Boundary contour points (foreground pixel with a background
   4-neighbour), in scan order. *)
let contour_points m =
  let acc = ref [] in
  for y = 0 to m.h - 1 do
    for x = 0 to m.w - 1 do
      if m.px.(y * m.w + x)
         && not (mask_get m (x - 1) y && mask_get m (x + 1) y
                 && mask_get m x (y - 1) && mask_get m x (y + 1))
      then acc := (float_of_int x, float_of_int y) :: !acc
    done
  done;
  Array.of_list (List.rev !acc)

let bbox m =
  let x0 = ref m.w and y0 = ref m.h and x1 = ref (-1) and y1 = ref (-1) in
  for y = 0 to m.h - 1 do
    for x = 0 to m.w - 1 do
      if m.px.(y * m.w + x) then begin
        if x < !x0 then x0 := x; if x > !x1 then x1 := x;
        if y < !y0 then y0 := y; if y > !y1 then y1 := y
      end
    done
  done;
  if !x1 < 0 then None else Some (!x0, !y0, !x1, !y1)

(* ---------- orthographic projection of a triangle soup ---------- *)

type view = Front | Side | Top | Basis of (float * float * float)
                                          * (float * float * float)

let view_axes = function
  | Front -> ((1., 0., 0.), (0., 0., 1.))
  | Side -> ((0., 1., 0.), (0., 0., 1.))
  | Top -> ((1., 0., 0.), (0., -1., 0.))
  | Basis (r, u) -> (r, u)

(* Project [tris] (flat xyz, 9 floats/tri) orthographically
   into a w x h mask.  World bounds [lo,hi] in projected
   (u,v) coordinates map to the image with [margin] px spare;
   aspect is preserved (uniform scale, centred). *)
let project_ortho_gen ~view ~w ~h ~margin ~bounds tris =
  let (rx, ry, rz), (ux, uy, uz) = view_axes view in
  let n = Array.length tris / 9 in
  let uv = Array.make (n * 6) 0. in
  let umin = ref infinity and umax = ref neg_infinity in
  let vmin = ref infinity and vmax = ref neg_infinity in
  for i = 0 to n * 3 - 1 do
    let x = tris.(i * 3) and y = tris.(i * 3 + 1)
    and z = tris.(i * 3 + 2) in
    let u = x *. rx +. y *. ry +. z *. rz in
    let v = x *. ux +. y *. uy +. z *. uz in
    uv.(i * 2) <- u; uv.(i * 2 + 1) <- v;
    if u < !umin then umin := u; if u > !umax then umax := u;
    if v < !vmin then vmin := v; if v > !vmax then vmax := v
  done;
  (match bounds with
   | Some (bu0, bv0, bu1, bv1) ->
     umin := bu0; vmin := bv0; umax := bu1; vmax := bv1
   | None -> ());
  let m = mask_make w h in
  if n = 0 || !umax <= !umin || !vmax <= !vmin then m
  else begin
    let scale =
      min (float_of_int (w - 2 * margin) /. (!umax -. !umin))
          (float_of_int (h - 2 * margin) /. (!vmax -. !vmin)) in
    let ou = (float_of_int w -. (!umax -. !umin) *. scale) /. 2.
    and ov = (float_of_int h -. (!vmax -. !vmin) *. scale) /. 2. in
    let px u = ou +. (u -. !umin) *. scale in
    let py v = float_of_int h -. (ov +. (v -. !vmin) *. scale) in
    for t = 0 to n - 1 do
      let x0 = px uv.(t * 6) and y0 = py uv.(t * 6 + 1) in
      let x1 = px uv.(t * 6 + 2) and y1 = py uv.(t * 6 + 3) in
      let x2 = px uv.(t * 6 + 4) and y2 = py uv.(t * 6 + 5) in
      let area = (x1 -. x0) *. (y2 -. y0) -. (x2 -. x0) *. (y1 -. y0) in
      if abs_float area > 1e-12 then begin
        let bx0 = max 0 (int_of_float (floor (min x0 (min x1 x2)))) in
        let bx1 = min (w - 1)
          (int_of_float (ceil (max x0 (max x1 x2)))) in
        let by0 = max 0 (int_of_float (floor (min y0 (min y1 y2)))) in
        let by1 = min (h - 1)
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
            if w0 >= 0. && w1 >= 0. && w2 >= 0. then
              m.px.(y * w + x) <- true
          done
        done
      end
    done;
    m
  end

(* ---------- contour error metrics ---------- *)

let iou a b =
  if a.w <> b.w || a.h <> b.h then invalid_arg "Calibrate.iou size";
  let inter = ref 0 and union = ref 0 in
  for i = 0 to a.w * a.h - 1 do
    if a.px.(i) && b.px.(i) then incr inter;
    if a.px.(i) || b.px.(i) then incr union
  done;
  if !union = 0 then 1. else float_of_int !inter /. float_of_int !union

(* Exact-ish Euclidean distance transform (two-pass chamfer
   with 1 / sqrt2 weights) to the nearest foreground pixel. *)
let distance_transform m =
  let inf = 1e9 and d = Array.make (m.w * m.h) 1e9 in
  for i = 0 to m.w * m.h - 1 do if m.px.(i) then d.(i) <- 0. done;
  let s2 = sqrt 2. in
  for y = 0 to m.h - 1 do
    for x = 0 to m.w - 1 do
      let i = y * m.w + x in
      if x > 0 then d.(i) <- min d.(i) (d.(i - 1) +. 1.);
      if y > 0 then begin
        d.(i) <- min d.(i) (d.(i - m.w) +. 1.);
        if x > 0 then d.(i) <- min d.(i) (d.(i - m.w - 1) +. s2);
        if x + 1 < m.w then d.(i) <- min d.(i) (d.(i - m.w + 1) +. s2)
      end
    done
  done;
  for y = m.h - 1 downto 0 do
    for x = m.w - 1 downto 0 do
      let i = y * m.w + x in
      if x + 1 < m.w then d.(i) <- min d.(i) (d.(i + 1) +. 1.);
      if y + 1 < m.h then begin
        d.(i) <- min d.(i) (d.(i + m.w) +. 1.);
        if x + 1 < m.w then d.(i) <- min d.(i) (d.(i + m.w + 1) +. s2);
        if x > 0 then d.(i) <- min d.(i) (d.(i + m.w - 1) +. s2)
      end
    done
  done;
  ignore inf; d

type metrics = {
  iou : float;
  chamfer_px : float;    (* symmetric mean contour distance *)
  hausdorff_px : float;  (* symmetric max contour distance *)
  area_ratio : float;    (* candidate / reference area *)
}

(* Index boundary pixels, not the filled mask: an inset contour still
   has a non-zero distance to the outer contour. A balanced 2D tree
   gives exact Euclidean correspondences in both directions. *)
type contour_tree =
  | Empty
  | Node of int * int * contour_tree * contour_tree

type contour = { points : (int * int) array; tree : contour_tree }

let contour m =
  let points = Array.map (fun (x,y) -> int_of_float x, int_of_float y)
      (contour_points m) in
  let rec build horizontal a =
    let n = Array.length a in
    if n = 0 then Empty else begin
      let coord = if horizontal then fst else snd in
      Array.sort (fun p q -> Int.compare (coord p) (coord q)) a;
      let i = n / 2 in
      let x,y = a.(i) in
      Node (x,y, build (not horizontal) (Array.sub a 0 i),
            build (not horizontal) (Array.sub a (i+1) (n-i-1)))
    end in
  { points; tree = build true (Array.copy points) }

let nearest tree x y =
  let best = ref max_int and bx = ref 0 and by = ref 0 in
  let rec visit horizontal = function
    | Empty -> ()
    | Node (u,v,left,right) ->
        let dx = x-u and dy = y-v in
        let d = dx*dx + dy*dy in
        if d < !best then (best := d; bx := u; by := v);
        let t = if horizontal then dx else dy in
        if !best > 0 then visit (not horizontal) (if t < 0 then left else right);
        if t*t < !best then visit (not horizontal) (if t < 0 then right else left)
  in
  visit true tree;
  (!bx, !by, sqrt (float !best))

(* The optional callback always receives candidate -> reference pairs,
   including the reverse search, for transferring residuals to the mesh. *)
let match_contours ?on_pair ~reference ~candidate ref_edge cand_edge =
  if reference.w <> candidate.w || reference.h <> candidate.h then
    invalid_arg "Calibrate.contour_metrics size";
  let stats reverse src dst =
    let sum = ref 0. and mx = ref 0. in
    let n = Array.length src.points in
    if n = 0 then (0.,0.)
    else if dst.tree = Empty then (infinity,infinity)
    else begin
      Array.iter (fun (x,y) ->
        let u,v,d = nearest dst.tree x y in
        sum := !sum +. d; mx := max !mx d;
        match on_pair with
        | None -> ()
        | Some f -> if reverse then f u v x y else f x y u v
      ) src.points;
      (!sum /. float n, !mx)
    end in
  let m1,h1 = stats false cand_edge ref_edge in
  let m2,h2 = stats true ref_edge cand_edge in
  let nr = mask_count reference in
  { iou = iou reference candidate;
    chamfer_px = (m1 +. m2) /. 2.;
    hausdorff_px = max h1 h2;
    area_ratio = if nr = 0 then 0. else float (mask_count candidate) /. float nr }

let contour_metrics ~reference ~candidate =
  match_contours ~reference ~candidate (contour reference) (contour candidate)

(* Scalar calibration score: 0 = perfect.  IoU dominates,
   chamfer (normalised by image diagonal) breaks ties. *)
let score_of_metrics ~w ~h mt =
  let diag = sqrt (float_of_int (w * w + h * h)) in
  (1. -. mt.iou) +. mt.chamfer_px /. diag

(* ---------- automatic parameter adjustment ---------- *)

type fit_result = {
  params : float array;
  score : float;
  evaluations : int;
  history : (int * float) list; (* eval count, best score *)
}

(* Bounded Nelder-Mead over [params] with per-parameter
   [step] initial simplex offsets and [lo,hi] bounds (clamped).
   [objective] maps parameters to a score (lower is better),
   typically score_of_metrics over several reference views:
   multi-view calibration is just a sum of per-view scores. *)
let fit_parameters ~objective ~params ~step ~lo ~hi
    ?(max_evals = 400) ?(tol = 1e-6) () =
  let n = Array.length params in
  let evals = ref 0 and history = ref [] in
  let clamp p =
    Array.init n (fun i -> max lo.(i) (min hi.(i) p.(i))) in
  let best = ref infinity in
  let eval p =
    let p = clamp p in
    incr evals;
    let s = objective p in
    if s < !best then begin
      best := s; history := (!evals, s) :: !history
    end;
    (p, s) in
  (* initial simplex *)
  let simplex =
    Array.init (n + 1) (fun k ->
      let p = Array.copy params in
      if k > 0 then p.(k - 1) <- p.(k - 1) +. step.(k - 1);
      eval p) in
  let sort_simplex () =
    Array.sort (fun (_, a) (_, b) -> compare a b) simplex in
  let centroid_except_worst () =
    let c = Array.make n 0. in
    for k = 0 to n - 1 do
      let (p, _) = simplex.(k) in
      for i = 0 to n - 1 do c.(i) <- c.(i) +. p.(i) /. float_of_int n done
    done;
    c in
  let combine c p a =
    Array.init n (fun i -> c.(i) +. a *. (c.(i) -. p.(i))) in
  let rec loop () =
    sort_simplex ();
    let (_, s_best) = simplex.(0) and (_, s_worst) = simplex.(n) in
    if !evals >= max_evals || s_worst -. s_best < tol then ()
    else begin
      let c = centroid_except_worst () in
      let (worst_p, _) = simplex.(n) in
      let reflected = eval (combine c worst_p 1.0) in
      let (_, s_refl) = reflected in
      if s_refl < s_best then begin
        let expanded = eval (combine c worst_p 2.0) in
        simplex.(n) <-
          (if snd expanded < s_refl then expanded else reflected)
      end else if s_refl < snd simplex.(n - 1) then
        simplex.(n) <- reflected
      else begin
        let contracted = eval (combine c worst_p (-0.5)) in
        if snd contracted < s_worst then simplex.(n) <- contracted
        else begin
          (* shrink toward best *)
          let (best_p, _) = simplex.(0) in
          for k = 1 to n do
            let (p, _) = simplex.(k) in
            simplex.(k) <- eval
              (Array.init n (fun i ->
                 best_p.(i) +. 0.5 *. (p.(i) -. best_p.(i))))
          done
        end
      end;
      loop ()
    end in
  loop ();
  sort_simplex ();
  (* Projected masks are piecewise constant. The entire simplex can
     land on the same pixel plateau far from the optimum. Use the
     remaining budget to try progressively smaller coordinate steps. *)
  let current = ref simplex.(0) in
  if snd simplex.(0) = snd simplex.(n) && snd !current > tol then
    for level = 1 to 5 do
      for i = 0 to n-1 do
        let p,_ = !current in
        let d = Float.ldexp step.(i) (-level) in
        let probe offset =
          if !evals < max_evals then begin
            let q = Array.copy p in
            q.(i) <- q.(i) +. offset;
            let trial = eval q in
            if snd trial < snd !current then current := trial
          end in
        probe d; probe (-.d)
      done
    done;
  let p,s = !current in
  { params = p; score = s; evaluations = !evals;
    history = List.rev !history }

(* ---------- surface projection / fit ---------- *)

type vec3 = float * float * float
let vsub (a, b, c) (d, e, f) : vec3 = (a -. d, b -. e, c -. f)
let vadd (a, b, c) (d, e, f) : vec3 = (a +. d, b +. e, c +. f)
let vmul s (a, b, c) : vec3 = (s *. a, s *. b, s *. c)
let vdot (a, b, c) (d, e, f) = a *. d +. b *. e +. c *. f
let vcross (a, b, c) (d, e, f) : vec3 =
  (b *. f -. c *. e, c *. d -. a *. f, a *. e -. b *. d)
let vlen v = sqrt (vdot v v)
let vnorm v =
  let l = vlen v in if l < 1e-15 then (0., 0., 0.) else vmul (1. /. l) v

(* Closest point on triangle (Ericson, Real-Time Collision
   Detection 5.1.5), with barycentric coordinates. *)
let closest_on_triangle p a b c =
  let ab = vsub b a and ac = vsub c a and ap = vsub p a in
  let d1 = vdot ab ap and d2 = vdot ac ap in
  if d1 <= 0. && d2 <= 0. then (a, (1., 0., 0.))
  else begin
    let bp = vsub p b in
    let d3 = vdot ab bp and d4 = vdot ac bp in
    if d3 >= 0. && d4 <= d3 then (b, (0., 1., 0.))
    else begin
      let vc = d1 *. d4 -. d3 *. d2 in
      if vc <= 0. && d1 >= 0. && d3 <= 0. then begin
        let v = d1 /. (d1 -. d3) in
        (vadd a (vmul v ab), (1. -. v, v, 0.))
      end else begin
        let cp = vsub p c in
        let d5 = vdot ab cp and d6 = vdot ac cp in
        if d6 >= 0. && d5 <= d6 then (c, (0., 0., 1.))
        else begin
          let vb = d5 *. d2 -. d1 *. d6 in
          if vb <= 0. && d2 >= 0. && d6 <= 0. then begin
            let w = d2 /. (d2 -. d6) in
            (vadd a (vmul w ac), (1. -. w, 0., w))
          end else begin
            let va = d3 *. d6 -. d5 *. d4 in
            if va <= 0. && (d4 -. d3) >= 0. && (d5 -. d6) >= 0. then begin
              let w = (d4 -. d3) /. ((d4 -. d3) +. (d5 -. d6)) in
              (vadd b (vmul w (vsub c b)), (0., 1. -. w, w))
            end else begin
              let denom = 1. /. (va +. vb +. vc) in
              let v = vb *. denom and w = vc *. denom in
              (vadd a (vadd (vmul v ab) (vmul w ac)),
               (1. -. v -. w, v, w))
            end
          end
        end
      end
    end
  end

(* Project a point onto a triangle soup (flat xyz 9/tri):
   returns (closest point, tri index, barycentric, distance).
   Uniform-grid acceleration: triangles are bucketed by their
   centroid cell; the search expands ring by ring and stops
   when the ring distance exceeds the best hit.  Falls back
   to brute force for small soups. *)
let project_to_surface tris p =
  let n = Array.length tris / 9 in
  if n = 0 then invalid_arg "Calibrate.project_to_surface empty";
  let tri i =
    ((tris.(i * 9), tris.(i * 9 + 1), tris.(i * 9 + 2)),
     (tris.(i * 9 + 3), tris.(i * 9 + 4), tris.(i * 9 + 5)),
     (tris.(i * 9 + 6), tris.(i * 9 + 7), tris.(i * 9 + 8))) in
  let best = ref infinity and best_i = ref 0 in
  let best_q = ref (0., 0., 0.) and best_b = ref (1., 0., 0.) in
  let consider i =
    let (a, b, c) = tri i in
    let (q, bary) = closest_on_triangle p a b c in
    let d = vlen (vsub p q) in
    if d < !best then begin
      best := d; best_i := i; best_q := q; best_b := bary
    end in
  if n < 4096 then
    for i = 0 to n - 1 do consider i done
  else begin
    (* grid over soup bbox, ~cbrt(n) cells per axis *)
    let lo = Array.make 3 infinity and hi = Array.make 3 neg_infinity in
    for i = 0 to n * 3 - 1 do
      for k = 0 to 2 do
        let v = tris.(i * 3 + k) in
        if v < lo.(k) then lo.(k) <- v;
        if v > hi.(k) then hi.(k) <- v
      done
    done;
    let cells = max 4 (int_of_float (float_of_int n ** (1. /. 3.))) in
    let cell = Array.init 3 (fun k ->
      max 1e-12 ((hi.(k) -. lo.(k)) /. float_of_int cells)) in
    let grid = Array.make (cells * cells * cells) [] in
    let cell_of v k =
      max 0 (min (cells - 1)
               (int_of_float ((v -. lo.(k)) /. cell.(k)))) in
    let max_radius = ref 0. in
    for i = 0 to n - 1 do
      let (a, b, c) = tri i in
      let cen = vmul (1. /. 3.) (vadd a (vadd b c)) in
      let (cx, cy, cz) = cen in
      let gi = (cell_of cz 2 * cells + cell_of cy 1) * cells
               + cell_of cx 0 in
      grid.(gi) <- i :: grid.(gi);
      let r = max (vlen (vsub a cen))
                (max (vlen (vsub b cen)) (vlen (vsub c cen))) in
      if r > !max_radius then max_radius := r
    done;
    let (px, py, pz) = p in
    let pc = [| cell_of px 0; cell_of py 1; cell_of pz 2 |] in
    let min_cell = min cell.(0) (min cell.(1) cell.(2)) in
    let rec ring r =
      for gz = max 0 (pc.(2) - r) to min (cells - 1) (pc.(2) + r) do
        for gy = max 0 (pc.(1) - r) to min (cells - 1) (pc.(1) + r) do
          for gx = max 0 (pc.(0) - r) to min (cells - 1) (pc.(0) + r) do
            if max (abs (gx - pc.(0)))
                 (max (abs (gy - pc.(1))) (abs (gz - pc.(2)))) = r
            then
              List.iter consider
                grid.((gz * cells + gy) * cells + gx)
          done
        done
      done;
      (* any unsearched tri is at least (r*min_cell - max_radius)
         away; stop when that cannot beat the best hit *)
      if r < cells
         && float_of_int r *. min_cell -. !max_radius <= !best
      then ring (r + 1) in
    ring 0
  end;
  (!best_q, !best_i, !best_b, !best)

(* Least-squares plane fit (centroid + smallest covariance
   eigenvector by inverse-free power iteration on the
   shifted covariance).  Returns (centroid, unit normal, rms). *)
let fit_plane pts =
  let n = Array.length pts in
  if n < 3 then invalid_arg "Calibrate.fit_plane <3 points";
  let cen = Array.fold_left vadd (0., 0., 0.) pts
            |> vmul (1. /. float_of_int n) in
  let cov = Array.make 9 0. in
  Array.iter (fun p ->
    let (x, y, z) = vsub p cen in
    cov.(0) <- cov.(0) +. x *. x; cov.(1) <- cov.(1) +. x *. y;
    cov.(2) <- cov.(2) +. x *. z; cov.(4) <- cov.(4) +. y *. y;
    cov.(5) <- cov.(5) +. y *. z; cov.(8) <- cov.(8) +. z *. z) pts;
  cov.(3) <- cov.(1); cov.(6) <- cov.(2); cov.(7) <- cov.(5);
  (* largest eigenvector by power iteration, then deflate twice
     to reach the smallest *)
  let apply v =
    let (x, y, z) = v in
    (cov.(0) *. x +. cov.(1) *. y +. cov.(2) *. z,
     cov.(3) *. x +. cov.(4) *. y +. cov.(5) *. z,
     cov.(6) *. x +. cov.(7) *. y +. cov.(8) *. z) in
  let power avoid =
    let v = ref (vnorm (1., 0.3, 0.7)) in
    for _ = 1 to 200 do
      let w = apply !v in
      let w = List.fold_left
        (fun w a -> vsub w (vmul (vdot w a) a)) w avoid in
      v := vnorm w
    done;
    !v in
  let e1 = power [] in
  let e2 = power [ e1 ] in
  let normal = vnorm (vcross e1 e2) in
  let rms =
    sqrt (Array.fold_left
            (fun a p -> let d = vdot (vsub p cen) normal in
                        a +. d *. d) 0. pts /. float_of_int n) in
  (cen, normal, rms)

(* Algebraic sphere fit (Kasa): returns (centre, radius, rms
   radial residual).  Solves the 4x4 normal equations by
   Gaussian elimination with partial pivoting. *)
let fit_sphere pts =
  let n = Array.length pts in
  if n < 4 then invalid_arg "Calibrate.fit_sphere <4 points";
  let a = Array.make_matrix 4 5 0. in
  Array.iter (fun (x, y, z) ->
    let row = [| 2. *. x; 2. *. y; 2. *. z; 1. |] in
    let rhs = x *. x +. y *. y +. z *. z in
    for i = 0 to 3 do
      for j = 0 to 3 do
        a.(i).(j) <- a.(i).(j) +. row.(i) *. row.(j)
      done;
      a.(i).(4) <- a.(i).(4) +. row.(i) *. rhs
    done) pts;
  for col = 0 to 3 do
    let piv = ref col in
    for r = col + 1 to 3 do
      if abs_float a.(r).(col) > abs_float a.(!piv).(col) then piv := r
    done;
    if !piv <> col then begin
      let tmp = a.(col) in a.(col) <- a.(!piv); a.(!piv) <- tmp
    end;
    let d = a.(col).(col) in
    if abs_float d < 1e-15 then invalid_arg "Calibrate.fit_sphere singular";
    for r = 0 to 3 do
      if r <> col then begin
        let f = a.(r).(col) /. d in
        for j = col to 4 do a.(r).(j) <- a.(r).(j) -. f *. a.(col).(j) done
      end
    done
  done;
  let cx = a.(0).(4) /. a.(0).(0) and cy = a.(1).(4) /. a.(1).(1) in
  let cz = a.(2).(4) /. a.(2).(2) and c = a.(3).(4) /. a.(3).(3) in
  let radius = sqrt (max 0. (c +. cx *. cx +. cy *. cy +. cz *. cz)) in
  let centre = (cx, cy, cz) in
  let rms =
    sqrt (Array.fold_left
            (fun acc p ->
               let d = vlen (vsub p centre) -. radius in
               acc +. d *. d) 0. pts /. float_of_int n) in
  (centre, radius, rms)

(* Auto-framed projection (bounds from the soup itself;
   scale-invariant -- for shape-only comparison). *)
let project_ortho ~view ~w ~h ~margin tris =
  project_ortho_gen ~view ~w ~h ~margin ~bounds:None tris

(* Fixed-bounds projection: absolute scale/position are
   identifiable, which parameter calibration requires. *)
let project_ortho_bounds ~view ~w ~h ~margin ~bounds tris =
  project_ortho_gen ~view ~w ~h ~margin ~bounds:(Some bounds) tris
