(* flat.ml — counterpart of upstream bob src/flat.rt (309 lines),
   plus the sketch constructors of lang.rt `sketch` (rect2d /
   circle2d / ellipse2d / slot2d / regpoly2d / fillet2d /
   chamfer2d / offset2d / union2d / cut2d / intersect2d) and
   ops.rt corner/crosses/round_outline they rely on.
   Copied algorithm-for-algorithm: region() winding-rule booleans,
   tidy(), offset(), extrude() prism over region loops.
   Depends only on Math and Mesh (compiled before this module). *)

type p = float * float
type loops = p list list

let join_rule = 0
let cut_rule = 1
let common_rule = 2
let around_rule = 3
let nested_rule = 4

let pi = Math.pi
let clamp x lo hi = max lo (min hi x)

(* csg.rt area2: signed area, CCW positive.  List fold in the
   same edge/summation order as the array form, no array copy
   (area2 is called per loop in extrude/offset/report paths). *)
let area2 (l : p list) =
  match l with
  | [] | [_] -> 0.
  | (fx, fy) :: rest ->
    (* upstream 1.3.2 csg::area2: first point as origin *)
    let s = ref 0. and px = ref fx and py = ref fy in
    List.iter (fun (bx, by) ->
      s := !s +. (!px -. fx) *. (by -. fy)
                 -. (bx -. fx) *. (!py -. fy);
      px := bx; py := by) rest;
    !s *. 0.5

(* flat.rt tidy: drop points on the line through their neighbours.
   Ping-pong flat buffers instead of an array copy + cons list +
   reversal per pass; same cross/dist arithmetic and keep rule,
   list materialised once at the exit. *)
let tidy_gen tol (from : p list) : p list =
  (* upstream 1.3.2 flat::tidy: half span, translation must
     not enlarge the weld distance *)
  let size =
    match from with
    | [] -> 0.
    | (x0, y0) :: _ ->
      let lox = ref x0 and loy = ref y0
      and hix = ref x0 and hiy = ref y0 in
      List.iter (fun (x, y) ->
        lox := min !lox x; loy := min !loy y;
        hix := max !hix x; hiy := max !hiy y) from;
      max (!hix -. !lox) (!hiy -. !loy) *. 0.5 in
  let n0 = List.length from in
  if n0 = 0 then []
  else begin
    let cur = ref (Array.make (2 * n0) 0.) in
    let nxt = ref (Array.make (2 * n0) 0.) in
    let i = ref 0 in
    List.iter (fun (x, y) ->
      !cur.(!i) <- x; !cur.(!i + 1) <- y; i := !i + 2) from;
    let m = ref n0 and first = ref true and result = ref [] in
    let done_ = ref false in
    while not !done_ do
      let src = !cur and dst = !nxt and mm = !m in
      let no = ref 0 in
      for k = 0 to mm - 1 do
        let (ax, ay) =
          if !no > 0 then (dst.(2 * (!no - 1)), dst.(2 * (!no - 1) + 1))
          else (src.(2 * (mm - 1)), src.(2 * (mm - 1) + 1)) in
        let bx = src.(2 * k) and by = src.(2 * k + 1) in
        let (cx, cy) =
          if k + 1 < mm then (src.(2 * (k + 1)), src.(2 * (k + 1) + 1))
          else if !no > 0 then (dst.(0), dst.(1))
          else (src.(0), src.(1)) in
        let cross = (bx -. ax) *. (cy -. ay) -. (by -. ay) *. (cx -. ax) in
        let dist = sqrt ((cx -. ax) ** 2. +. (cy -. ay) ** 2.) in
        if abs_float cross > max (size *. 2e-8) tol *. dist then begin
          dst.(2 * !no) <- bx; dst.(2 * !no + 1) <- by; incr no
        end
      done;
      if !no = (if !first then 0 else mm) || !no < 3 then begin
        let l = ref [] in
        for k = !no - 1 downto 0 do
          l := (dst.(2 * k), dst.(2 * k + 1)) :: !l
        done;
        result := !l; done_ := true
      end else begin
        let t = !cur in cur := !nxt; nxt := t;
        m := !no; first := false
      end
    done;
    !result
  end

let tidy from = tidy_gen 0. from

(* ---- flat.rt region: winding-rule boolean of two sketches ---- *)

let within rule a b =
  match rule with
  | 0 -> a <> 0 || b <> 0
  | 1 -> a <> 0 && b = 0
  | 2 -> a <> 0 && b <> 0
  | 3 -> a > 0 && b <= 0
  | _ -> a land 1 <> 0 && b = 0

(* sides of both sketches, b first, as a flat float array
   [ax;ay;bx;by] per segment; count of b's; overall size.
   Segment/point order and size fold as the list form. *)
let sides (a : loops) (b : loops) =
  let total = ref 0 in
  List.iter (fun ls ->
    List.iter (fun l -> total := !total + List.length l) ls) [b; a];
  let ends = Array.make (4 * !total) 0. in
  let nout = ref 0 and own = ref 0 in
  (* upstream 1.3.2 flat::sides: half span, not max |coord| *)
  let lox = ref 1e300 and loy = ref 1e300
  and hix = ref (-1e300) and hiy = ref (-1e300) in
  List.iter (fun ls ->
    own := !nout;
    List.iter (fun l ->
      match l with
      | [] -> ()
      | first :: _ ->
        let (lx, ly) = List.fold_left (fun _ q -> q) first l in
        let px = ref lx and py = ref ly in
        List.iter (fun (qx, qy) ->
          lox := min !lox qx; loy := min !loy qy;
          hix := max !hix qx; hiy := max !hiy qy;
          let o = 4 * !nout in
          ends.(o) <- !px; ends.(o + 1) <- !py;
          ends.(o + 2) <- qx; ends.(o + 3) <- qy;
          incr nout; px := qx; py := qy) l) ls) [b; a];
  (ends, !own, max 0. (max (!hix -. !lox) (!hiy -. !loy)) *. 0.5)

let side2 (ax, ay) (bx, by) (px, py) =
  (bx -. ax) *. (py -. ay) -. (by -. ay) *. (px -. ax)

(* scalar form over flat ends (inside runs per region piece
   over all ends) *)
let inside ends own rule px py =
  let wa = ref 0 and wb = ref 0 in
  for j = 0 to Array.length ends / 4 - 1 do
    let o = 4 * j in
    let ax = ends.(o) and ay = ends.(o + 1)
    and bx = ends.(o + 2) and by = ends.(o + 3) in
    let up = by > py in
    if (ay > py) <> up
       && ((bx -. ax) *. (py -. ay) -. (by -. ay) *. (px -. ax)
           > 0.) = up then begin
      let w = if j < own then wb else wa in
      w := !w + (if up then 1 else -1)
    end
  done;
  within rule !wa !wb

let along ax ay bx by xx xy eps =
  let dx = bx -. ax and dy = by -. ay in
  let t = ((xx -. ax) *. dx +. (xy -. ay) *. dy)
          /. max (dx *. dx +. dy *. dy) 1e-300 in
  if t >= 0. && t <= 1.
     && sqrt ((ax +. dx *. t -. xx) ** 2. +. (ay +. dy *. t -. xy) ** 2.) <= eps
  then t else -1.

let region (a : loops) (b : loops) rule : loops =
  let ends, own, size = sides a b in
  let nseg = Array.length ends / 4 in
  let eps = size *. 1e-8 in
  (* welded points in a doubling flat array: ids/order as
     the tuple-array form *)
  let pts = ref (Array.make 128 0.) and npts = ref 0 in
  let grid = Hashtbl.create 1024 in
  let cell = if eps > 0. then eps else 1e-12 in
  (* packed cell key: a packing collision only merges cells,
     and candidates are distance-filtered exactly, so the
     weld result is unchanged; saves a tuple alloc per lookup *)
  let cell_key i j =
    ((i lsl 32) lor (j land 0xffffffff)) * 2654435761 in
  (* PGrid.join: weld point within eps, return its number *)
  let join_pt x y =
    let cx = int_of_float (floor (x /. cell))
    and cy = int_of_float (floor (y /. cell)) in
    let found = ref (-1) in
    for i = cx - 1 to cx + 1 do
      for j = cy - 1 to cy + 1 do
        match Hashtbl.find_opt grid (cell_key i j) with
        | None -> ()
        | Some ids ->
          List.iter (fun id ->
            if !found < 0 then begin
              let qx = !pts.(2 * id) and qy = !pts.(2 * id + 1) in
              if sqrt ((qx -. x) ** 2. +. (qy -. y) ** 2.) <= eps
              then found := id
            end) ids
      done
    done;
    if !found >= 0 then !found
    else begin
      let id = !npts in
      if 2 * id = Array.length !pts then begin
        let bigger = Array.make (4 * id) 0. in
        Array.blit !pts 0 bigger 0 (2 * id);
        pts := bigger
      end;
      !pts.(2 * id) <- x; !pts.(2 * id + 1) <- y;
      incr npts;
      let key = cell_key cx cy in
      let old = match Hashtbl.find_opt grid key with
        | Some l -> l | None -> [] in
      Hashtbl.replace grid key (id :: old);
      id
    end in
  (* directed piece keys packed u<<32|v in a growable buffer
     (u,v < 2^30 in any sketch that fits in memory, so packed
     order is the old tuple order) *)
  let keys_buf = ref (Array.make 64 0) and nkeys = ref 0 in
  let push_key u v =
    if !nkeys = Array.length !keys_buf then begin
      let bigger = Array.make (2 * !nkeys) 0 in
      Array.blit !keys_buf 0 bigger 0 !nkeys;
      keys_buf := bigger
    end;
    !keys_buf.(!nkeys) <- (u lsl 32) lor v; incr nkeys in
  (* per-segment touches (t,id) in flat buffers, discovery
     order; sorting ties match the old stable sort over the
     consed list (t ascending, discovery descending) *)
  let ot = ref (Array.make 16 0.) and oid = ref (Array.make 16 0)
  and non = ref 0 in
  let push_on t id =
    if !non = Array.length !ot then begin
      let nb = Array.make (2 * !non) 0. in
      Array.blit !ot 0 nb 0 !non; ot := nb;
      let nb = Array.make (2 * !non) 0 in
      Array.blit !oid 0 nb 0 !non; oid := nb
    end;
    !ot.(!non) <- t; !oid.(!non) <- id; incr non in
  for i = 0 to nseg - 1 do
    let o = 4 * i in
    let px = ends.(o) and py = ends.(o + 1)
    and qx = ends.(o + 2) and qy = ends.(o + 3) in
    let dx = qx -. px and dy = qy -. py in
    non := 0;
    for j = 0 to nseg - 1 do
      let o = 4 * j in
      let rx = ends.(o) and ry = ends.(o + 1)
      and sx = ends.(o + 2) and sy = ends.(o + 3) in
      let mid_dist =
        sqrt ((px +. qx -. rx -. sx) ** 2. +. (py +. qy -. ry -. sy) ** 2.) in
      let reach =
        sqrt ((px -. qx) ** 2. +. (py -. qy) ** 2.)
        +. sqrt ((rx -. sx) ** 2. +. (ry -. sy) ** 2.) +. eps *. 4. in
      if mid_dist <= reach then begin
        let touch = ref (i = j) in
        let t = along px py qx qy rx ry eps in
        if t >= 0. then begin
          push_on t (join_pt rx ry);
          touch := true
        end;
        let t = along px py qx qy sx sy eps in
        if t >= 0. then begin
          push_on t (join_pt sx sy);
          touch := true
        end;
        let n = (sx -. rx) *. (py -. ry) -. (sy -. ry) *. (px -. rx)
        and o = (sx -. rx) *. (qy -. ry) -. (sy -. ry) *. (qx -. rx) in
        if not !touch
           && along rx ry sx sy px py eps < 0.
           && along rx ry sx sy qx qy eps < 0.
           && ((qx -. px) *. (ry -. py) -. (qy -. py) *. (rx -. px))
              *. ((qx -. px) *. (sy -. py)
                  -. (qy -. py) *. (sx -. px)) < 0.
           && n *. o < 0. then begin
          let t = n /. (n -. o) in
          push_on t (join_pt (px +. dx *. t) (py +. dy *. t))
        end
      end
    done;
    let dl = sqrt (dx *. dx +. dy *. dy) in
    let (lx, ly) =
      if dl < 1e-300 then (0., 0.)
      else (-.dy /. dl *. eps *. 4., dx /. dl *. eps *. 4.) in
    (* sorted touch order as indices into ot/oid *)
    let ord =
      if !non <= 1 then Array.init !non (fun k -> k)
      else begin
        let idx = Array.init !non (fun k -> k) in
        Array.stable_sort (fun x y ->
          let cmp = compare !ot.(x) !ot.(y) in
          if cmp <> 0 then cmp else compare y x) idx;
        idx
      end in
    (* pts no longer grows once touches are built *)
    let parr = !pts in
    for k = 0 to !non - 2 do
      let u = !oid.(ord.(k)) and v = !oid.(ord.(k + 1)) in
      if u <> v then begin
        let ux = parr.(2 * u) and uy = parr.(2 * u + 1)
        and vx = parr.(2 * v) and vy = parr.(2 * v + 1) in
        let mx = (ux +. vx) *. 0.5 and my = (uy +. vy) *. 0.5 in
        let one = inside ends own rule (mx +. lx) (my +. ly) in
        if one <> inside ends own rule (mx -. lx) (my -. ly) then
          if one then push_key u v else push_key v u
      end
    done
  done;
  let parr = !pts in
  let keys = Array.sub !keys_buf 0 !nkeys in
  Array.sort compare keys;
  (* dedup adjacent (sort_uniq) *)
  let nk = ref 0 in
  for i = 0 to Array.length keys - 1 do
    if i = 0 || keys.(i) <> keys.(!nk - 1) then begin
      keys.(!nk) <- keys.(i); incr nk
    end
  done;
  let nk = !nk in
  (* head-vertex -> key indices in increasing index order
     (counting sort), so the loop walk visits exactly the
     candidates the old full scan did, in the same order *)
  let cnt = Array.make !npts 0 in
  for j = 0 to nk - 1 do
    let u = keys.(j) lsr 32 in cnt.(u) <- cnt.(u) + 1
  done;
  let head_pos = Array.make !npts 0 in
  let acc = ref 0 in
  for v = 0 to !npts - 1 do
    head_pos.(v) <- !acc; acc := !acc + cnt.(v)
  done;
  let head_idx = Array.make nk 0 in
  let cursor = Array.copy head_pos in
  for j = 0 to nk - 1 do
    let u = keys.(j) lsr 32 in
    head_idx.(cursor.(u)) <- j; cursor.(u) <- cursor.(u) + 1
  done;
  let used = Bytes.make nk '\000' in
  let res = ref [] in
  for i = 0 to nk - 1 do
    if Bytes.get used i = '\000' then begin
      let l = ref [] and k = ref i in
      while Bytes.get used !k = '\000' do
        Bytes.set used !k '\001';
        let key = keys.(!k) in
        let u = key lsr 32 and v = key land 0xffffffff in
        l := (parr.(2 * u), parr.(2 * u + 1)) :: !l;
        let hx = parr.(2 * v) and hy = parr.(2 * v + 1) in
        let bx = parr.(2 * u) -. hx and by = parr.(2 * u + 1) -. hy in
        let least = ref 9. and next = ref (-1) in
        for t = head_pos.(v) to head_pos.(v) + cnt.(v) - 1 do
          let j = head_idx.(t) in
          let v2 = keys.(j) land 0xffffffff in
          let dx = parr.(2 * v2) -. hx
          and dy = parr.(2 * v2 + 1) -. hy in
          let g = atan2 (dx *. by -. dy *. bx) (dx *. bx +. dy *. by) in
          let g = if g <= 0. then g +. 2. *. pi else g in
          if g < !least then begin least := g; next := j end
        done;
        if !next < 0 then k := i (* dead end: loop exits via used.(i) *)
        else k := !next
      done;
      let o = tidy (List.rev !l) in
      if abs_float (area2 o) > eps *. size then res := o :: !res
    end
  done;
  List.rev !res

(* ---- ops.rt corner / crosses / round_outline ---- *)

(* corner scalars over a prebuilt array: crosses/
   round_outline/offset ask for every corner of one loop;
   the tuple form boxed two unit vectors + two lengths per
   corner.  Same arithmetic, inlined at each use. *)
let cross2 a b c = side2 a b c

let seg_cross (ax, ay) (bx, by) (cx, cy) (dx, dy) =
  let d1 = side2 (cx, cy) (dx, dy) (ax, ay)
  and d2 = side2 (cx, cy) (dx, dy) (bx, by)
  and d3 = side2 (ax, ay) (bx, by) (cx, cy)
  and d4 = side2 (ax, ay) (bx, by) (dx, dy) in
  ((d1 > 0. && d2 < 0.) || (d1 < 0. && d2 > 0.))
  && ((d3 > 0. && d4 < 0.) || (d3 < 0. && d4 > 0.))

let crosses (pts : p list) =
  let a = Array.of_list pts in
  let n = Array.length a in
  let bad = ref false in
  for i = 0 to n - 1 do
    if not !bad then begin
      let (ax, ay) = a.((i + n - 1) mod n)
      and (bx, by) = a.(i)
      and (cx, cy) = a.((i + 1) mod n) in
      let x1 = ax -. bx and y1 = ay -. by
      and x2 = cx -. bx and y2 = cy -. by in
      let l1 = sqrt (x1 *. x1 +. y1 *. y1)
      and l2 = sqrt (x2 *. x2 +. y2 *. y2) in
      let u1x = x1 /. l1 and u1y = y1 /. l1
      and u2x = x2 /. l2 and u2y = y2 /. l2 in
      if abs_float (u1x *. u2y -. u1y *. u2x) < 1e-12
         && u1x *. u2x +. u1y *. u2y > 0. then bad := true;
      if i + 2 < n then begin
        let p = a.(i) and q = a.(i + 1) in
        let c = ref a.(i + 2) and s = ref (cross2 p q a.(i + 2)) in
        for j = i + 2 to n - 1 do
          let d = a.((j + 1) mod n) in
          let t = cross2 p q d in
          if ((!s > 0. && t < 0.) || (!s < 0. && t > 0.))
             && (i > 0 || j + 1 < n) && seg_cross p q !c d
          then bad := true;
          c := d; s := t
        done
      end
    end
  done;
  !bad

(* corners turning >= 20deg cut back by w (chamfer, segs=1) or
   rounded with radius r over segs segments (fillet: w=0) *)
let round_outline (pts : p list) w segs r : p list option =
  let out = ref [] in
  let a = Array.of_list pts in
  let n = Array.length a in
  for i = 0 to n - 1 do
    let (ax, ay) = a.((i + n - 1) mod n)
    and (bx, by) = a.(i)
    and (cx, cy) = a.((i + 1) mod n) in
    let x1 = ax -. bx and y1 = ay -. by
    and x2 = cx -. bx and y2 = cy -. by in
    let l1 = sqrt (x1 *. x1 +. y1 *. y1)
    and l2 = sqrt (x2 *. x2 +. y2 *. y2) in
    let u1x = x1 /. l1 and u1y = y1 /. l1
    and u2x = x2 /. l2 and u2y = y2 /. l2 in
    let dot = u1x *. u2x +. u1y *. u2y in
    if dot < (if r < 0. then -0.9396926 else -1. +. 1e-12) then
      out := (bx, by) :: !out
    else begin
      let half = acos (clamp dot (-1.) 1.) *. 0.5 in
      let side = min l1 l2 in
      let d =
        if r < 0. then min w (side *. 0.5)
        else min (w +. r /. tan half) (side *. 0.48) in
      let dc = d /. cos half /. sqrt (2. +. 2. *. dot) in
      let ctx = bx +. (u1x +. u2x) *. dc
      and cty = by +. (u1y +. u2y) *. dc in
      let rr = d *. tan half in
      let a0 = atan2 (u1y *. d +. by -. cty) (u1x *. d +. bx -. ctx) in
      let da =
        let d0 = atan2 (u2y *. d +. by -. cty) (u2x *. d +. bx -. ctx) -. a0 in
        if d0 > pi then d0 -. 2. *. pi
        else if d0 < -.pi then d0 +. 2. *. pi else d0 in
      for s = 0 to segs do
        let t = a0 +. da *. float_of_int s /. float_of_int segs in
        let qx = ctx +. rr *. cos t and qy = cty +. rr *. sin t in
        let keep = match !out with
          | (lx, ly) :: _ ->
            abs_float (lx -. qx) +. abs_float (ly -. qy) > w *. 1e-9
          | [] -> true in
        if keep then out := (qx, qy) :: !out
      done
    end
  done;
  let out = List.rev !out in
  let out = match out, List.rev out with
    | (ax, ay) :: _, (bx, by) :: _
      when abs_float (ax -. bx) +. abs_float (ay -. by) <= w *. 1e-9 ->
      List.rev (List.tl (List.rev out))
    | _ -> out in
  if crosses out then None else Some out

(* ---- flat.rt offset ---- *)

(* loops moved outward by d (inward below 0); segs>0 round joins
   with that many sides per quarter turn, else miter/bevel *)
let offset (ls : loops) d segs : loops =
  let out = ref [] and holes = ref [] in
  List.iter (fun l0 ->
    let l = tidy_gen (abs_float d *. 0.02) l0 in
    let turned = area2 l < 0. in
    let hole = turned && List.length ls > 1 in
    let l = if turned then List.rev l else l in
    let o = ref [] in
    let la = Array.of_list l in
    let n = Array.length la in
    for i = 0 to n - 1 do
      let (ax, ay) = la.((i + n - 1) mod n)
      and (bx, by) = la.(i)
      and (cx, cy) = la.((i + 1) mod n) in
      let x1 = ax -. bx and y1 = ay -. by
      and x2 = cx -. bx and y2 = cy -. by in
      let l1 = sqrt (x1 *. x1 +. y1 *. y1)
      and l2 = sqrt (x2 *. x2 +. y2 *. y2) in
      let ux = x1 /. l1 and uy = y1 /. l1
      and vx = x2 /. l2 and vy = y2 /. l2 in
      let nx = -.uy and ny = ux and mx = vy and my = -.vx in
      let g = atan2 (nx *. my -. ny *. mx) (nx *. mx +. ny *. my) in
      let k = 1. +. nx *. mx +. ny *. my in
      if g *. d < 0. then begin
        o := (bx +. nx *. d, by +. ny *. d) :: !o;
        o := (bx +. nx *. 0., by +. ny *. 0.) :: !o;
        o := (bx +. mx *. d, by +. my *. d) :: !o
      end else if segs > 0 then begin
        let s = int_of_float
          (clamp (ceil (abs_float g *. float_of_int segs *. 2. /. pi -. 1e-9))
             1. (float_of_int segs)) in
        for j = 0 to s do
          let t = g *. float_of_int j /. float_of_int s in
          let rx = nx *. cos t -. ny *. sin t
          and ry = nx *. sin t +. ny *. cos t in
          o := (bx +. rx *. d, by +. ry *. d) :: !o
        done
      end else if k >= 0.125 then
        o := (bx +. (nx +. mx) *. (d /. k),
              by +. (ny +. my) *. (d /. k)) :: !o
      else begin
        o := (bx +. nx *. d, by +. ny *. d) :: !o;
        o := (bx +. mx *. d, by +. my *. d) :: !o
      end
    done;
    if hole then holes := List.rev !o :: !holes
    else out := List.rev !o :: !out) ls;
  region (List.rev !out) (List.rev !holes) around_rule

(* ---- flat.rt extrude: prism z0..z1 over region loops ---- *)

let point_in_loop (px, py) (l : p list) =
  match l with
  | [] -> false
  | ((fx, fy) as first) :: rest ->
    let inside = ref false in
    let edge (ax, ay) (bx, by) =
      if (ay > py) <> (by > py)
         && px < (bx -. ax) *. (py -. ay) /. (by -. ay) +. ax
      then inside := not !inside in
    let prev = ref first in
    List.iter (fun q -> edge !prev q; prev := q) rest;
    edge !prev (fx, fy);
    !inside

(* Discard zero-length sides, including a repeated closing point. *)
let dedup_outline = function
  | [] -> []
  | first :: _ as pts ->
    let rec drop = function
      | a :: (b :: _ as rest) when a = b -> drop rest
      | [a] when a = first -> []
      | a :: rest -> a :: drop rest
      | [] -> [] in
    drop pts

(* upstream lang.rt extruded + mesh.rt extrude2d + flat.rt extrude:
   one loop goes through mesh extrude2d (reversed when clockwise,
   caps are single n-gon faces); several loops first go through
   region(.., NESTED) -- a loop in another is a hole, one in that
   solid again, whatever winding was written -- then flat extrude
   caps them with csg triangulate_loops.  The old local version
   only recognised CCW outers, so a clockwise outline (the studio
   backdrop profile, the tree leaf card) produced no caps and the
   caller reported "nothing is inside these loops". *)
let extrude (ls : loops) z0 z1 : Mesh.mesh =
  let (z0, z1) = (min z0 z1, max z0 z1) in
  match ls with
  | [] -> Mesh.empty
  | [l] ->
    (* mesh.rt extrude2d *)
    let l = dedup_outline l in
    let n = List.length l in
    if n < 3 then Mesh.empty
    else begin
      let l = if area2 l > 0. then l else List.rev l in
      let la = Array.of_list l in
      let verts = Array.make (2 * n) Math.zero in
      for i = 0 to n - 1 do
        let (x, y) = la.(i) in
        verts.(i) <- Math.v3 x y z0;
        verts.(n + i) <- Math.v3 x y z1
      done;
      (* face order as the consed list form: side walls in
         reverse edge order, then reversed bottom, then top *)
      let bot_rev = List.init n (fun i -> n - 1 - i) in
      let top = List.init n (fun i -> n + i) in
      let faces = ref [bot_rev; top] in
      for i = 0 to n - 1 do
        let j = (i + 1) mod n in
        faces := [i; j; n + j; n + i] :: !faces
      done;
      Mesh.split_nonmanifold { Mesh.verts; faces = !faces }
    end
  | _ ->
    (* lang.rt: region(all, holes, NESTED); holes arrive already
       appended to ls by the caller, winding as written/flipped --
       the odd-winding rule reads either form the same *)
    let ls = region ls [] nested_rule in
    if ls = [] then Mesh.empty
    else begin
      (* flat segment buffers in the old cons order (side
         walls, then per cap tri top/bottom), reversed into
         final face order at the exit and registered, so
         Mesh.weld reuses the flat form *)
      let npts = List.fold_left (fun a l -> a + List.length l) 0 ls in
      let verts = ref (Array.make (max 64 (4 * npts)) Math.zero)
      and nv = ref 0 in
      let addv v =
        if !nv = Array.length !verts then begin
          let bigger = Array.make (2 * !nv) Math.zero in
          Array.blit !verts 0 bigger 0 !nv; verts := bigger
        end;
        !verts.(!nv) <- v; incr nv; !nv - 1 in
      let fc = ref (Array.make (max 64 (4 * npts)) 0) and nc = ref 0 in
      let fo = ref (Array.make 64 0) and nf = ref 0 in
      let push_c v =
        if !nc = Array.length !fc then begin
          let bigger = Array.make (2 * !nc) 0 in
          Array.blit !fc 0 bigger 0 !nc; fc := bigger
        end;
        !fc.(!nc) <- v; incr nc in
      let begin_face () =
        if !nf = Array.length !fo then begin
          let bigger = Array.make (2 * !nf) 0 in
          Array.blit !fo 0 bigger 0 !nf; fo := bigger
        end;
        !fo.(!nf) <- !nc; incr nf in
      (* flat.rt extrude side walls, upstream winding *)
      List.iter (fun l ->
        let a = Array.of_list l in
        let n = Array.length a in
        for i = 0 to n - 1 do
          let (px, py) = a.((i + n - 1) mod n) and (qx, qy) = a.(i) in
          begin_face ();
          push_c (addv (Math.v3 px py z0));
          push_c (addv (Math.v3 qx qy z0));
          push_c (addv (Math.v3 qx qy z1));
          push_c (addv (Math.v3 px py z1))
        done) ls;
      let rings =
        List.map (List.map (fun (x, y) -> Math.v3 x y 0.)) ls in
      match Csg.triangulate_loops rings (Math.v3 0. 0. 1.) with
      | None | Some [] -> Mesh.empty
      | Some fs ->
        List.iter (fun f ->
          begin_face ();
          List.iter (fun p ->
            push_c (addv (Math.v3 p.Math.x p.Math.y z1))) f;
          (* bottom: verts appended in f order (rev_map call
             order), face corners in reverse *)
          let ids = List.map (fun p ->
            addv (Math.v3 p.Math.x p.Math.y z0)) f in
          begin_face ();
          List.iter push_c (List.rev ids)) fs;
        (* reverse segments into final face order *)
        let fc2 = Array.make !nc 0 and fo2 = Array.make (!nf + 1) 0 in
        let pos = ref 0 in
        for fi = !nf - 1 downto 0 do
          fo2.(!nf - 1 - fi) <- !pos;
          let s0 = !fo.(fi) in
          let e0 = if fi + 1 < !nf then !fo.(fi + 1) else !nc in
          Array.blit !fc s0 fc2 !pos (e0 - s0);
          pos := !pos + (e0 - s0)
        done;
        fo2.(!nf) <- !pos;
        (* upstream weld(1e-12) then split_nonmanifold *)
        Mesh.split_nonmanifold (Mesh.weld
          (Mesh.mesh_of_flat_arr
             (Array.sub !verts 0 !nv) fc2 fo2 !nf !pos)
          1e-12)
    end

(* ---- lang.rt sketch constructors ---- *)

let circle_loop r n =
  List.init n (fun j ->
    let a = 2. *. pi *. float_of_int j /. float_of_int n in
    (r *. cos a, r *. sin a))

let place (l : p list) x y turn (atx, aty) =
  let (c, s) = (cos turn, sin turn) in
  tidy (List.map (fun (px, py) ->
    let (u, v) = (px *. x, py *. y) in
    (u *. c -. v *. s +. atx, u *. s +. v *. c +. aty)) l)

let check_size name least ls =
  if not (least > 0. && least < infinity) then
    invalid_arg (name ^ ": sizes must be numbers above 0");
  if ls = [] then
    invalid_arg (name ^ ": nothing is left, or the outline crosses itself");
  ls

let apply_round name ls w n r least =
  if max r w > 0. && least > 0. then begin
    let o = List.filter_map (fun l ->
      match round_outline (tidy l) w n r with
      | Some l when List.length l > 2 -> Some l
      | _ -> None) ls in
    check_size name least o
  end else check_size name least ls

(* rect2d(w,h,at=(x,y),r=0,segs=8): unit loop scaled, r rounds corners *)
let rect2d ?(at = (0., 0.)) ?(r = 0.) ?(segs = 8) w h : loops =
  let segs = int_of_float (clamp (float_of_int segs) 2. 256.) in
  let m = 1 and q = 0. in
  let l = List.init ((m + 1) * 2) (fun i ->
    let s = if i > m then -0.5 else 0.5 in
    let t = pi *. (float_of_int (i - (if i > m then 1 else 0))
                   /. float_of_int m -. 0.5) in
    ((cos t *. 0.5 -. s) *. q +. s, sin t *. 0.5)) in
  let ls = [place l w h 0. at] in
  apply_round "rect2d" ls 0. segs r (min w h)

(* circle2d(r,at=,segs=32) *)
let circle2d ?(at = (0., 0.)) ?(segs = 32) r : loops =
  let segs = int_of_float (clamp (float_of_int segs) 3. 256.) in
  check_size "circle2d" r [place (circle_loop 1. segs) r r 0. at]

(* ellipse2d(rx,ry,at=), segs default 32, at least 6 *)
let ellipse2d ?(at = (0., 0.)) ?(segs = 32) rx ry : loops =
  let segs = int_of_float (clamp (float_of_int segs) 6. 256.) in
  check_size "ellipse2d" (min rx ry) [place (circle_loop 1. segs) rx ry 0. at]

(* slot2d(length,width,at=), segs default 16 per end *)
let slot2d ?(at = (0., 0.)) ?(segs = 16) length width : loops =
  let m = int_of_float (clamp (float_of_int segs) 4. 256.) in
  let q = width /. length in
  let y = if length < width then 0. else width in
  let l = List.init ((m + 1) * 2) (fun i ->
    let s = if i > m then -0.5 else 0.5 in
    let t = pi *. (float_of_int (i - (if i > m then 1 else 0))
                   /. float_of_int m -. 0.5) in
    ((cos t *. 0.5 -. s) *. q +. s, sin t *. 0.5)) in
  if not (y > 0.) then
    invalid_arg "slot2d: the width must be above 0 and the length no less";
  check_size "slot2d" (min length y) [place l length y 0. at]

(* regpoly2d(n,r,at=,rot=0 degrees) *)
let regpoly2d ?(at = (0., 0.)) ?(rot = 0.) n r : loops =
  if n < 3 then invalid_arg "regpoly2d: n must be a whole number of at least 3";
  let n = min n 4096 in
  check_size "regpoly2d" r
    [place (circle_loop 1. n) r r (rot *. pi /. 180.) at]

(* sketch | fillet2d(r,segs=6) *)
let fillet2d ?(segs = 6) r (ls : loops) : loops =
  let segs = int_of_float (clamp (float_of_int segs) 2. 256.) in
  apply_round "fillet2d" ls 0. segs r (r +. 1e-300)

(* sketch | chamfer2d(d): corners cut back d along both sides *)
let chamfer2d d (ls : loops) : loops =
  apply_round "chamfer2d" ls d 1 0. (d +. 1e-300)

(* sketch | offset2d(d,join=miter|round,segs=6) *)
let offset2d ?(join = `Miter) ?(segs = 6) d (ls : loops) : loops =
  let segs = match join with
    | `Miter -> 0
    | `Round -> int_of_float (clamp (float_of_int segs) 2. 256.) in
  check_size "offset2d" 1. (offset ls d segs)

let union2d (a : loops) (b : loops) : loops =
  check_size "union2d" 1. (region a b join_rule)

let cut2d (a : loops) (b : loops) : loops =
  check_size "cut2d" 1. (region a b cut_rule)

let intersect2d (a : loops) (b : loops) : loops =
  check_size "intersect2d" 1. (region a b common_rule)
