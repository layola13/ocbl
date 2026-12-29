(* ops.ml — counterpart of upstream bob src/ops.rt (3078 lines).
   Copied: select_edges, chain, width limiting, bevel_profile/
   bevel_arc/bevel_planes/clip_convex, cutter_profile/
   chain_edge/chain_cutter, flat_sides (inset.rt), bevel_split
   with crossings check (csg.rt pierces/enters/crossings),
   z_foot prism rebuild (sharp_rim_width, corner/crosses,
   round_outline, inset_dirs/rim_width/inset, rim_rings,
   extrude2d), lines_near cutter batching with boolean_near
   contract (csg.rt local-face internals replaced by the whole
   Csg.boolean + closed-shape check: same accept/reject
   semantics, no local-region speed), face_sides/edges order,
   bevel no-edge identity + boolean_once batches, shell
   (offset_raw order, untangle wound, no exit cleanup),
   subsurf/deform/deform_curve/roughen/remesh/smooth_*.
   Residual: the bevel-changed-nothing warning lives in
   lang, not here. *)

open Math

type edge = { a : int; b : int; n1 : v3; n2 : v3; fwd : bool }

let face_normal (m : Mesh.mesh) f =
  match Csg.poly_of_pts (List.map (fun i -> m.Mesh.verts.(i)) f) with
  | Some p -> p.Csg.n | None -> zero

(* upstream runs / face_sides / edges: sides sorted by their
   ends, manifold pairs only (a boundary or triple side is not
   an edge), in that sorted order -- cutter order, and so the
   boolean batches and face counts, follow it. *)
let runs f a b =
  let fa = Array.of_list f in
  let k = Array.length fa in
  let rec go i =
    i < k && ((fa.(i) = a && fa.((i + 1) mod k) = b) || go (i + 1)) in
  go 0

let face_sides (m : Mesh.mesh) =
  let list = ref [] in
  List.iteri (fun fi f ->
    match f with
    | [] -> ()
    | first :: _ ->
      let a = ref first in
      List.iter (fun b ->
        list := (min !a b, max !a b, fi) :: !list; a := b)
        (List.tl f @ [first])) m.Mesh.faces;
  Array.of_list (List.sort compare (List.rev !list))

let edges (m : Mesh.mesh) =
  let list = face_sides m in
  let faces = Array.of_list m.Mesh.faces in
  let normals = Array.map (face_normal m) faces in
  let out = ref [] and i = ref 0 in
  while !i + 1 < Array.length list do
    let (a, b, f0) = list.(!i) and (a2, b2, f1) = list.(!i + 1) in
    if a = a2 && b = b2 then begin
      out := { a; b; n1 = normals.(f0); n2 = normals.(f1);
               fwd = runs faces.(f0) a b } :: !out;
      i := !i + 2
    end else incr i
  done;
  List.rev !out

(* upstream is_sharp: the margin keeps edges at exactly the
   threshold angle on one side regardless of rounding *)
let is_sharp e angle_deg =
  dot e.n1 e.n2 < cos (angle_deg *. Float.pi /. 180.) -. 1e-9

let edge_convex e pa pb =
  let d = if e.fwd then sub pb pa else sub pa pb in
  let c = cross e.n1 e.n2 in
  len c > 1e-6 && dot c d > 0.

(* upstream select_edges *)
let select_edges (m : Mesh.mesh) sel =
  let lo, hi = Mesh.bbox m in
  let tol = 1e-5 *. len (sub hi lo) in
  List.filter_map (fun e ->
    if not (is_sharp e 30.) then None
    else begin
      let pa = m.Mesh.verts.(e.a) and pb = m.Mesh.verts.(e.b) in
      let d = norm (sub pb pa) in
      let vertical = abs_float d.z >= 0.7 -. 1e-9 in
      let horizontal = abs_float d.z <= 0.2 in
      let horiz = abs_float d.z < 1e-3 in
      let top = abs_float (pa.z -. hi.z) < tol
                && abs_float (pb.z -. hi.z) < tol in
      let bottom = abs_float (pa.z -. lo.z) < tol
                   && abs_float (pb.z -. lo.z) < tol in
      let rim = horiz && (abs_float e.n1.z > 0.99
                          || abs_float e.n2.z > 0.99) in
      let convex = edge_convex e pa pb in
      let pick = match sel with
        | "vertical" -> vertical && convex
        | "horizontal" -> horizontal && convex
        | "top_rim" | "top" -> top && convex
        | "bottom_rim" | "bottom" -> bottom && convex
        | "outer_rim" | "rims" -> (top || bottom) && convex
        | "rim" -> rim && convex
        | "sharp" | "all" -> true
        | "convex" -> convex
        | "concave" -> not convex
        | _ -> false in
      if pick then Some (pa, pb, e.n1, e.n2) else None
    end) (edges m)

(* upstream bevel_arc: rational quadratic, corner at origin *)
let bevel_arc a b d segs =
  let weight = sin (acos (max (-1.) (min 1. d)) *. 0.5) in
  let prof = ref [a] in
  for i = 1 to segs - 1 do
    let t = float i /. float segs in
    let w0 = (1. -. t) *. (1. -. t) in
    let w1 = 2. *. t *. (1. -. t) *. weight in
    let w2 = t *. t in
    prof := mul (add (mul a w0) (mul b w2))
              (1. /. (w0 +. w1 +. w2)) :: !prof
  done;
  List.rev (b :: !prof)

let bevel_profile pa pb n1 n2 w1 w2 segs =
  let l = len (sub pb pa) in
  if l < 1e-9 then None
  else begin
    let e = mul (sub pb pa) (1. /. l) in
    let t1 = norm (cross e n1) in
    let t1 = if dot t1 n2 > 0. then neg t1 else t1 in
    let t2 = norm (cross e n2) in
    let t2 = if dot t2 n1 > 0. then neg t2 else t2 in
    Some (e, bevel_arc (mul t1 w1) (mul t2 w2) (dot t1 t2) segs)
  end

let bevel_planes pa pb n1 n2 w1 w2 segs =
  match bevel_profile pa pb n1 n2 w1 w2 segs with
  | None -> []
  | Some (e, prof) ->
    let rec go acc = function
      | p0 :: (p1 :: _ as tl) ->
        let q0 = add pa p0 and q1 = add pa p1 in
        let n = norm (cross e (sub q1 q0)) in
        let n = if dot n (sub pa q0) < 0. then neg n else n in
        go ((n, dot n q0) :: acc) tl
      | _ -> List.rev acc in
    go [] prof

let is_convex_solid (m : Mesh.mesh) =
  let lo, hi = Mesh.bbox m in
  let tol = 1e-7 *. max 1. (len (sub hi lo)) in
  List.for_all (fun f ->
    let n = face_normal m f in
    let w = dot n m.Mesh.verts.(List.hd f) in
    Array.for_all (fun p -> dot n p -. w <= tol) m.Mesh.verts)
    m.Mesh.faces

let perp n =
  let a = if abs_float n.x < 0.9 then v3 1. 0. 0. else v3 0. 1. 0. in
  norm (cross n a)

(* upstream clip_convex *)
let clip_convex polys n w =
  let eps = 1e-10 in
  let cut_pts = ref [] in
  let kept = List.filter_map (fun poly ->
    let k = List.length poly in
    if k < 3 then None
    else if List.for_all (fun p -> dot n p -. w < -.eps) poly then
      Some poly
    else begin
      let a = Array.of_list poly in
      let np = ref [] in
      for i = 0 to k - 1 do
        let pa = a.(i) and pb = a.((i + 1) mod k) in
        let da = dot n pa -. w and db = dot n pb -. w in
        if da <= eps then begin
          np := pa :: !np;
          if abs_float da <= eps then cut_pts := pa :: !cut_pts
        end;
        if (da < -.eps && db > eps) || (da > eps && db < -.eps) then begin
          let p = lerp pa pb (da /. (da -. db)) in
          np := p :: !np; cut_pts := p :: !cut_pts
        end
      done;
      let np = List.rev !np in
      if List.length np >= 3 then Some np else None
    end) polys in
  if List.length !cut_pts < 3 then kept
  else begin
    let c = mul (List.fold_left add zero !cut_pts)
              (1. /. float (List.length !cut_pts)) in
    let u = perp n in
    let v = cross n u in
    let pts = List.fold_left (fun acc p ->
      if List.exists (fun q -> len2 (sub q p) < 1e-18) acc then acc
      else p :: acc) [] !cut_pts in
    let sorted = List.sort (fun p q ->
      compare (atan2 (dot (sub p c) v) (dot (sub p c) u))
              (atan2 (dot (sub q c) v) (dot (sub q c) u))) pts in
    let cap = match Csg.poly_of_pts sorted with
      | Some p when dot p.Csg.n n < 0. -> List.rev sorted
      | _ -> sorted in
    if List.length cap >= 3 then kept @ [cap] else kept
  end

(* upstream bevel, convex-solid path. None = not convex /
   no edges: caller keeps labelled approximation. *)
let bevel_convex (m : Mesh.mesh) sel w segs =
  if w = 0. then Some m
  else if not (is_convex_solid m) then None
  else begin
    let es = select_edges m sel in
    if es = [] then None
    else begin
      let polys = ref (List.map (fun f ->
        List.map (fun i -> m.Mesh.verts.(i)) f) m.Mesh.faces) in
      List.iter (fun (pa, pb, n1, n2) ->
        List.iter (fun (n, pw) -> polys := clip_convex !polys n pw)
          (bevel_planes pa pb n1 n2 w w segs)) es;
      if segs = 1 then begin
        (* chamfer corners where three chamfered edges meet *)
        let ends = List.concat_map (fun (pa, pb, _, _) ->
          let d = sub pb pa in
          let l = len d in
          if l > 1e-12 then
            [(pa, mul d (1. /. l)); (pb, mul d (-1. /. l))]
          else []) es in
        let lo, hi = Mesh.bbox m in
        let tol = 1e-5 *. len (sub hi lo) in
        let used = Array.make (List.length ends) false in
        List.iteri (fun i (v, _) ->
          if not used.(i) then begin
            let dirs = ref [] in
            List.iteri (fun j (u, d) ->
              if not used.(j) && len (sub u v) <= tol then begin
                used.(j) <- true; dirs := d :: !dirs
              end) ends;
            match !dirs with
            | [d0; d1; d2] ->
              let at a b = add v (mul (add a b)
                (w /. max (len (cross a b)) 1e-9)) in
              let p0 = at d0 d1 and p1 = at d1 d2 and p2 = at d2 d0 in
              let n = cross (sub p1 p0) (sub p2 p0) in
              if len n > 1e-14 then begin
                let n = norm n in
                let n = if dot n (sub v p0) < 0. then neg n else n in
                polys := clip_convex !polys n (dot n p0)
              end
            | _ -> ()
          end) ends
      end;
      let verts = ref [] and nv = ref 0 in
      let faces = List.map (fun poly ->
        List.map (fun v -> verts := v :: !verts; incr nv; !nv - 1) poly)
        !polys in
      let r = { Mesh.verts = Array.of_list (List.rev !verts); faces } in
      Some (Mesh.cleanup r)
    end
  end

(* ---- upstream chain: join collinear edges sharing normals ---- *)
let chain es tol =
  let es = Array.of_list es in
  let n = Array.length es in
  let own = Array.init n (fun i -> i) in
  let rec find i = if own.(i) = i then i else (own.(i) <- find own.(i); own.(i)) in
  let changed = ref true in
  while !changed do
    changed := false;
    for i = 0 to n - 1 do
      if own.(i) = i then begin
        let j = ref (i + 1) in
        while !j < n do
          let k = !j in
          if find k = k then begin
            let (a1,b1,n11,n12) = es.(i) and (a2,b2,n21,n22) = es.(k) in
            let meet p q = len (sub p q) < tol in
            let joined =
              if meet b1 a2 then Some (a1,b2)
              else if meet b1 b2 then Some (a1,a2)
              else if meet a1 a2 then Some (b1,b2)
              else if meet a1 b2 then Some (b1,a2)
              else None in
            match joined with
            | Some (p,q) ->
              let same p q = len (sub p q) < 1e-6 in
              if ((same n11 n21 && same n12 n22)
                  || (same n11 n22 && same n12 n21))
                 && len (cross (norm (sub b1 a1)) (norm (sub b2 a2))) < 1e-6
              then begin
                es.(i) <- (p,q,n11,n12); own.(k) <- i; changed := true
              end;
              incr j
            | None -> incr j
          end else incr j
        done
      end
    done
  done;
  List.filteri (fun i _ -> own.(i) = i) (Array.to_list es)

let upright n ax = let c = abs_float (dot n ax) in c *. (1. -. c) < 1e-6

let reach ps ax =
  List.fold_left (fun (lo,hi) p ->
    (min lo (dot p ax), max hi (dot p ax))) (infinity, neg_infinity) ps

(* upstream level_rims *)
let level_rims (m : Mesh.mesh) es ax tol =
  if List.exists (fun (a,b,n1,n2) ->
       abs_float (dot (sub a b) ax) > tol
       || not (upright n1 ax) || not (upright n2 ax)) es then ""
  else begin
    let lo, hi = reach (List.map (fun (a,_,_,_) -> a) es) ax in
    let a, b = reach (Array.to_list m.Mesh.verts) ax in
    if hi > lo +. tol then "rims"
    else if hi > (a +. b) *. 0.5 then "top" else "bottom"
  end

(* upstream width limiting in bevel: returns (sel, ax, ws).
   No edge cut wider than half a neighbouring sharp edge; a
   neighbour in one face narrows that face only; z-prism rims
   held to 0.45/0.9 of height and keeping a tenth of cap edge. *)
let width_limit (m : Mesh.mesh) sel0 es w tol =
  let sharp = chain (select_edges m "sharp") tol in
  let convex = es <> [] && is_convex_solid m in
  let sel = ref sel0 and ax = ref (v3 0. 0. 1.) in
  if convex && (sel0 = "all" || sel0 = "convex") then begin
    let (_,_,n1,n2) = List.hd es in
    List.iter (fun a ->
      if !sel = sel0 then begin
        let s = level_rims m es a tol in
        if s <> "" then (sel := s; ax := a)
      end) [!ax; n1; n2]
  end;
  let flat_prism = List.for_all (fun (_,_,n1,n2) ->
    upright n1 !ax && upright n2 !ax) sharp in
  let prism =
    (match !sel with "" -> false
     | s -> List.mem s.[0] ['v';'h';'t';'b';'o';'r']) && flat_prism in
  let top, bot = match !sel with
    | "top_rim" | "top" -> (true, false)
    | "bottom_rim" | "bottom" -> (false, true)
    | "outer_rim" | "rims" | "rim" | "all" -> (true, true)
    | "horizontal" -> (prism, prism)
    | _ -> (false, false) in
  let rim = prism && !sel <> "all" && (top || bot) in
  let pad = max tol 1e-5 in
  let plane_tol = if convex then tol else pad in
  let z0, z1 = reach (Array.to_list m.Mesh.verts) !ax in
  let near a b = len2 (sub a b) <= tol *. tol in
  let ws = List.map (fun (pa,pb,n1,n2) ->
    let w1 = ref (if rim then min w ((z1-.z0) *. if top && bot then 0.45 else 0.9) else w) in
    let w2 = ref !w1 in
    let shrink = ref 0. in
    List.iter (fun (qa,qb,_,_) ->
      let shared = List.fold_left (fun acc (x,y) ->
        if near x y then acc + 1 else acc) 0
        [(qa,pa);(qa,pb);(qb,pa);(qb,pb)] in
      let q = sub qb qa in
      if shared = 1 && rim then begin
        if abs_float (dot q !ax) <= tol then begin
          let s, f = if len (sub qa pa) <= tol || len (sub qb pa) <= tol
                     then (pa,pb) else (pb,pa) in
          let other = if len (sub qa s) <= tol then qb else qa in
          let c = max (-1.) (min 0.999999
            (dot (norm (sub f s)) (norm (sub other s)))) in
          shrink := !shrink +. sqrt ((1.+.c) /. (1.-.c))
        end
      end else if shared = 1 then begin
        let f1 = not prism && abs_float (dot q n1) <= plane_tol in
        let f2 = not prism && abs_float (dot q n2) <= plane_tol in
        let lim = len q *. 0.5 *. (if prism then 1.
          else len (cross (norm q) (norm (sub pb pa)))) in
        if not f2 || f1 then w1 := min !w1 lim;
        if not f1 || f2 then w2 := min !w2 lim
      end) sharp;
    if !shrink > 0. then begin
      w1 := min !w1 (len (sub pb pa) *. 0.9 /. !shrink); w2 := !w1
    end;
    (!w1, !w2)) es in
  (!sel, !ax, prism, top, bot, ws)

(* upstream skin (mesh.rt): rings joined, caps unless closed *)
let skin rings closed =
  let n = List.length rings in
  let k = if n > 0 then List.length (List.hd rings) else 0 in
  if n < 2 || k < 3 || List.exists (fun r -> List.length r <> k) rings
  then Mesh.empty
  else begin
    let verts = Array.of_list (List.concat rings) in
    let faces = ref [] in
    let spans = if closed then n else n - 1 in
    for i = 0 to spans - 1 do
      let a = i * k and b = ((i + 1) mod n) * k in
      for j = 0 to k - 1 do
        let jn = (j + 1) mod k in
        faces := [a+j; a+jn; b+jn; b+j] :: !faces
      done
    done;
    (* upstream skin appends side quads in ring order, then
       the two caps; consing them reversed changed cutter
       face order and boolean face counts (studio bevel) *)
    let faces = List.rev !faces in
    let faces = if not closed then
      faces @ [List.init k (fun j -> k - 1 - j);
               List.init k (fun j -> (n-1)*k + j)] else faces in
    Mesh.orient { Mesh.verts; faces }
  end

let end_of es a =
  let (pa,pb,_,_) = List.nth es (a / 2) in
  if a mod 2 = 0 then pa else pb

(* upstream bends_in *)
let bends_in es a b =
  let (_,_,n1,n2) = List.nth es (a / 2) in
  let (_,_,m1,m2) = List.nth es (b / 2) in
  let d = norm (sub (end_of es a) (end_of es (a lxor 1))) in
  let f = norm (sub (end_of es (b lxor 1)) (end_of es b)) in
  dot d f > 0.7071 && dot f (add n1 n2) > 1e-6
  && max (max (dot n1 m1) (dot n1 m2)) (max (dot n2 m1) (dot n2 m2))
     > 1. -. 1e-9

(* upstream cutter_profile *)
let cutter_profile pa pb n1 n2 w1 w2 segs fill =
  let w = max w1 w2 in
  match bevel_profile pa pb n1 n2 w1 w2 segs with
  | None -> None
  | Some (e, prof) ->
    let out_dir = norm (add n1 n2) in
    if fill then
      Some (e, List.map neg prof @ [mul out_dir (-0.02 *. w)])
    else begin
      let a = List.hd prof and b = List.nth prof segs in
      let h = w *. 0.75 in
      Some (e, prof @ [add b (mul n2 h); mul out_dir (2. *. h);
                       add a (mul n1 h)])
    end

(* upstream chain_edge *)
let chain_edge es ws code q segs fill =
  let (pa,pb,n1,n2) = List.nth es (code / 2) in
  let (w1,w2) = List.nth ws (code / 2) in
  let pa, pb = if code land 1 = 0 then (pb,pa) else (pa,pb) in
  let n1,n2,w1,w2 =
    if dot (fst q) n2 +. dot (snd q) n1
       > dot (fst q) n1 +. dot (snd q) n2
    then (n2,n1,w2,w1) else (n1,n2,w1,w2) in
  match cutter_profile pa pb n1 n2 w1 w2 segs fill with
  | None -> None
  | Some (e, prof) ->
    Some (pa, pb, e, (if fill then 0. else max w1 w2), prof, (n1,n2))

let onto p e n = sub p (mul e (dot p n /. dot e n))

(* upstream chain_cutter (1.3.2): mitred swept cutter along
   a chain; run: how far past its ends, below 0 narrowing.
   Fill runs take at most 3/4 of its edge, thinner on a
   short one (k), else they cross / leave slivers *)
let chain_cutter es ws ch closed segs fill run =
  let nc = List.length ch in
  let (from,too,_,_) = List.nth es (List.hd ch / 2) in
  let k =
    if fill then
      min 1. (len (sub from too) *. -0.75
              /. min (fst run +. snd run) (-1e-300))
    else 1. in
  let run = (fst run *. k, snd run *. k) in
  let (_,_,n1,n2) = List.nth es (List.hd ch / 2) in
  match chain_edge es ws (List.nth ch (nc-1)) (n1,n2) segs fill with
  | None -> None
  | Some (_,_,f0,_,pf0,_) ->
    let rings = ref [] in
    let f = ref f0 and pf = ref pf0 and q = ref (n1,n2) in
    let ok = ref true in
    List.iteri (fun j code ->
      if !ok then
        match chain_edge es ws code (if j = 0 then (n1,n2) else !q) segs fill with
        | None -> ok := false
        | Some (v,b,e,_w,pk,nq) ->
          let mv = norm (add e !f) in
          let r = List.map2 (fun p o ->
            let p = mul p k and o = mul o k in
            if j = 0 && not closed then
              add (sub v (mul e (fst run))) p
            else
              add v (mul (add (onto p e mv) (onto o !f mv)) 0.5)) pk !pf in
          rings := r :: !rings;
          if j + 1 = nc && not closed then
            rings := List.map (fun p ->
              add (add b (mul e (snd run))) (mul p k)) pk :: !rings;
          q := nq; f := e; pf := pk) ch;
    if not !ok then None
    else begin
      let rings = ref (List.rev !rings) in
      List.iteri (fun i s ->
        if s < 0. then begin
          let at = end_of es
            (if i = 0 then List.hd ch lxor 1
             else List.nth ch (nc - 1)) in
          let src = if i = 0 then List.hd !rings
                    else List.nth !rings (List.length !rings - 1) in
          let tip = List.map (fun p ->
            add at (mul (sub p at) 0.01)) src in
          rings := !rings @ [tip];
          if i = 0 then begin
            (* upstream: swap(0,2) then swap(1,2) *)
            let a = Array.of_list !rings in
            let n = Array.length a in
            if n >= 3 then begin
              let t = a.(0) in a.(0) <- a.(2); a.(2) <- t;
              let t = a.(1) in a.(1) <- a.(2); a.(2) <- t;
              rings := Array.to_list a
            end
          end
        end) [fst run; snd run];
      Some (skin !rings closed)
    end

(* ---- flat sides / half-edges (upstream inset.rt) ---- *)
type rim = { mutable r0 : int; mutable r1 : int;
             mutable r2 : int; mutable r3 : int }

let half_edges (m : Mesh.mesh) =
  let e = ref [] in
  List.iteri (fun fi f ->
    let b = List.length !e in
    let a = Array.of_list f in
    let k = Array.length a in
    for j = 0 to k - 1 do
      e := { r0 = a.(j); r1 = b + ((j+1) mod k); r2 = fi; r3 = 0 } :: !e
    done) m.Mesh.faces;
  let e = Array.of_list (List.rev !e) in
  let nh = Array.length e in
  let norms = Array.init (List.length m.Mesh.faces)
    (fun fi -> face_normal m (List.nth m.Mesh.faces fi)) in
  let side = Array.init (List.length m.Mesh.faces) (fun i -> i) in
  let rec find i = if side.(i) = i then i
    else (side.(i) <- find side.(i); side.(i)) in
  let tbl = Hashtbl.create 256 in
  Array.iteri (fun h r ->
    let p = r.r0 and q = e.(r.r1).r0 in
    let key = if p < q then (p,q) else (q,p) in
    let lst = try Hashtbl.find tbl key with Not_found -> [] in
    Hashtbl.replace tbl key (h :: lst)) e;
  let ok = ref true in
  Hashtbl.iter (fun _ lst ->
    match lst with
    | [a;b] when e.(a).r0 <> e.(b).r0 ->
      e.(a).r3 <- b; e.(b).r3 <- a;
      if dot norms.(e.(a).r2) norms.(e.(b).r2) > 1. -. 1e-9 then
        side.(find e.(a).r2) <- find e.(b).r2
    | _ -> ok := false;
      List.iter (fun h -> e.(h).r3 <- nh) lst) tbl;
  Array.iter (fun r -> r.r2 <- find r.r2) e;
  (e, norm, !ok)

let around e h = e.(e.(h).r3).r1
let along (m : Mesh.mesh) e h =
  sub m.Mesh.verts.(e.(e.(h).r1).r0) m.Mesh.verts.(e.(h).r0)

let next_rim e h =
  let k = ref e.(h).r1 in
  while e.(!k).r2 = e.(e.(!k).r3).r2 do k := around e !k done;
  !k

let straight (m : Mesh.mesh) e h =
  let c = next_rim e e.(h).r3 in
  c <> h && next_rim e e.(c).r3 = h
  && dot (norm (along m e h)) (norm (along m e c)) < 1e-12 -. 1.

(* upstream flat_sides *)
let flat_sides (m : Mesh.mesh) =
  let e, _norm, ok = half_edges m in
  if not ok then None
  else begin
    let nh = Array.length e in
    let norms = Array.make (List.length m.Mesh.faces) zero in
    for h = 0 to nh - 1 do
      let s = e.(h).r2 in
      let p = sub m.Mesh.verts.(e.(h).r0) m.Mesh.verts.(0) in
      norms.(s) <- add norms.(s) (cross p (along m e h))
    done;
    let out = Array.init nh (fun h ->
      if e.(h).r2 <> e.(e.(h).r3).r2 && not (straight m e h) then begin
        let j = ref h in
        let r = { r0 = e.(h).r0; r1 = next_rim e h;
                  r2 = e.(h).r2; r3 = 0 } in
        while straight m e r.r1 do
          j := r.r1; r.r1 <- next_rim e !j
        done;
        r.r3 <- e.(!j).r3; r
      end else { r0 = -1; r1 = 0; r2 = -1; r3 = 0 }) in
    Some (out, Array.map norm norms)
  end

(* ear-clip a simple polygon (projected); None if it folds *)
let triangulate_loop pts n =
  let u = perp n in
  let v = cross n u in
  let p2 = Array.of_list (List.map (fun p -> (dot p u, dot p v)) pts) in
  let idx = ref (List.init (Array.length p2) (fun i -> i)) in
  let cross2 (ax,ay) (bx,by) (cx,cy) =
    (bx-.ax)*.(cy-.ay) -. (by-.ay)*.(cx-.ax) in
  let area = ref 0. in
  List.iter (fun i ->
    let j = (i+1) mod Array.length p2 in
    area := !area +. fst p2.(i) *. snd p2.(j) -. fst p2.(j) *. snd p2.(i))
    !idx;
  if !area < 0. then idx := List.rev !idx;
  let inside (px,py) a b c =
    cross2 a b (px,py) > 1e-12 && cross2 b c (px,py) > 1e-12
    && cross2 c a (px,py) > 1e-12 in
  let tris = ref [] and guard = ref 0 in
  while List.length !idx > 3 && !guard < 100000 do
    incr guard;
    let a = Array.of_list !idx in
    let k = Array.length a in
    let cut = ref (-1) in
    for i = 0 to k - 1 do
      if !cut < 0 then begin
        let i0 = a.((i+k-1) mod k) and i1 = a.(i) and i2 = a.((i+1) mod k) in
        if cross2 p2.(i0) p2.(i1) p2.(i2) > 1e-12
           && not (List.exists (fun j ->
                     j <> i0 && j <> i1 && j <> i2
                     && inside p2.(j) p2.(i0) p2.(i1) p2.(i2)) !idx)
        then cut := i
      end
    done;
    if !cut < 0 then guard := 100000
    else begin
      let i = !cut in
      tris := [a.((i+k-1) mod k); a.(i); a.((i+1) mod k)] :: !tris;
      idx := List.filteri (fun j _ -> j <> i) !idx
    end
  done;
  if List.length !idx = 3 then begin
    tris := !idx :: !tris;
    let pts_a = Array.of_list pts in
    Some (List.map (List.map (fun i -> pts_a.(i))) !tris)
  end else None


(* ---- upstream corner/crosses/round_outline/inset_dirs/
   rim_width/inset/rim_rings/z_foot/sharp_rim_width ---- *)
let corner2 p i =
  let a = Array.of_list p and n = List.length p in
  let (ax,ay) = a.((i+n-1) mod n) and (bx,by) = a.(i)
  and (cx,cy) = a.((i+1) mod n) in
  let x1,y1 = ax-.bx, ay-.by and x2,y2 = cx-.bx, cy-.by in
  let l1 = sqrt (x1*.x1+.y1*.y1) and l2 = sqrt (x2*.x2+.y2*.y2) in
  ((bx,by), (x1/.l1,y1/.l1), (x2/.l2,y2/.l2), l1, l2)

(* upstream crosses: ring sides cross or double back *)
let crosses_outline p =
  let a = Array.of_list p and n = List.length p in
  let hit = ref false in
  for i = 0 to n - 1 do
    if not !hit then begin
      let (_,(u1x,u1y),(u2x,u2y),_,_) = corner2 p i in
      if abs_float (u1x*.u2y -. u1y*.u2x) < 1e-12
         && u1x*.u2x +. u1y*.u2y > 0. then hit := true
      else begin
        let j = ref (i+2) in
        if !j < n then begin
          let pa = a.(i) and pb = a.(i+1) in
          let c = ref a.(!j) in
          let sg = ref (Csg.cross2 pa pb !c) in
          while !j < n && not !hit do
            let d = a.(if !j+1 < n then !j+1 else 0) in
            let t = Csg.cross2 pa pb d in
            if ((!sg > 0. && t < 0.) || (!sg < 0. && t > 0.))
               && (i > 0 || !j+1 < n) && Csg.seg_cross pa pb !c d
            then hit := true;
            c := d; sg := t; incr j
          done
        end
      end
    end
  done;
  !hit

(* upstream round_outline *)
let round_outline p w segs r =
  let out = ref [] and own = ref [] in
  List.iteri (fun i _ ->
    let ((bx,by),(u1x,u1y),(u2x,u2y),l1,l2) = corner2 p i in
    let dt = u1x*.u2x +. u1y*.u2y in
    if dt < (if r < 0. then -0.9396926 else -1. +. 1e-12) then begin
      out := (bx,by) :: !out; own := i :: !own
    end else begin
      let half = acos dt *. 0.5 in
      let side = min l1 l2 in
      let d = if r < 0. then min w (side *. 0.5)
              else min (w +. r /. tan half) (side *. 0.48) in
      let dc = d /. cos half /. sqrt (2. +. 2. *. dt) in
      let cx = bx +. (u1x+.u2x) *. dc and cy = by +. (u1y+.u2y) *. dc in
      let rr = d *. tan half in
      let a0 = atan2 (u1y*.d +. by -. cy) (u1x*.d +. bx -. cx) in
      let da = atan2 (u2y*.d +. by -. cy) (u2x*.d +. bx -. cx) -. a0 in
      let da = if da > pi then da -. 2. *. pi
               else if da < -.pi then da +. 2. *. pi else da in
      for si = 0 to segs do
        let t = a0 +. da *. float si /. float segs in
        let q = (cx +. rr *. cos t, cy +. rr *. sin t) in
        let keep = match !out with
          | [] -> true
          | (lx,ly) :: _ ->
            abs_float (lx -. fst q) +. abs_float (ly -. snd q) > w *. 1e-9 in
        if keep then (out := q :: !out; own := i :: !own)
      done
    end) p;
  let out = List.rev !out and own = List.rev !own in
  let out, own = match out, List.rev out with
    | _ :: _, (lx,ly) :: _ ->
      let (fx,fy) = List.hd out in
      if abs_float (fx-.lx) +. abs_float (fy-.ly) <= w *. 1e-9 then
        (List.rev (List.tl (List.rev out)),
         List.rev (List.tl (List.rev own)))
      else (out, own)
    | _ -> (out, own) in
  if crosses_outline out then None else Some (out, own)

(* upstream inset_dirs *)
let inset_dirs p limit_miters =
  let n = List.length p in
  let mean = mul (List.fold_left (fun acc (x,y) -> add acc (v3 x y 0.))
                    zero p) (1. /. float n) in
  List.mapi (fun i _ ->
    let ((bx,by),(u1x,u1y),(u2x,u2y),_,_) = corner2 p i in
    let den = 1. -. u1x*.u2x -. u1y*.u2y in
    if limit_miters && den < 0.1 then
      norm (sub mean (v3 bx by 0.))
    else v3 ((u1y-.u2y)/.den) ((u2x-.u1x)/.den) 0.) p

(* upstream rim_width *)
let rim_width p dirs w =
  let pa = Array.of_list p and da = Array.of_list dirs in
  let n = Array.length pa in
  let pt i = let (x,y) = pa.(i) in v3 x y 0. in
  let w = ref w and gap2 = ref infinity in
  for i = 0 to n - 1 do
    let j = (i+1) mod n in
    let a = pt i in
    let side = sub (pt j) a in
    let slen = len side in
    let t = norm side in
    let shrink = dot (sub da.(i) da.(j)) t in
    if shrink > 0. then w := min !w (0.9 *. slen /. shrink);
    let inward = v3 (-.t.y) t.x 0. in
    for k = 0 to n - 1 do
      if k <> i && k <> j && dot da.(k) inward < -0.1 then begin
        let r = sub (pt k) a in
        let cl = max 0. (min slen (dot r t)) in
        let gap = sub r (mul t cl) in
        gap2 := min !gap2 (len2 gap)
      end
    done
  done;
  min !w (0.45 *. sqrt !gap2)

(* upstream inset *)
let inset_pts p dirs d =
  List.map2 (fun (x,y) dir -> (x +. dir.x *. d, y +. dir.y *. d)) p dirs

(* upstream rim_rings *)
let rim_rings p z0 z1 w segs top bot cap =
  let n = List.length p in
  let w = min w ((z1-.z0) *. (if top && bot then 0.45 else 0.9)) in
  let dirs = inset_dirs p true in
  let w = if cap = [] then rim_width p dirs w else w in
  let end_ = if cap = [] then inset_pts p dirs w else cap in
  if crosses_outline end_ then None
  else begin
    let verts = ref [] and rings = ref 0 in
    let last = segs * 2 + 1 in
    for si = 0 to last do
      let up = si > segs in
      let t = float (if up then last - si else si) /. float segs in
      let a = t *. pi *. 0.5 in
      let active = if up then top else bot in
      let d, h =
        if not active then (0., 0.)
        else if segs = 1 then (w *. (1. -. t), w *. t)
        else (w *. (1. -. sin a), w *. (1. -. cos a)) in
      if active || si = 0 || si = last then begin
        let ring =
          if d = 0. then p
          else if d = w then end_
          else inset_pts p dirs d in
        List.iter (fun (x,y) ->
          verts := v3 x y (if up then z1 -. h else z0 +. h) :: !verts) ring;
        incr rings
      end
    done;
    let k = !rings in
    let faces = ref [] in
    for i = 0 to n - 1 do
      for r = 0 to k - 2 do
        let a = r*n + i and b = r*n + ((i+1) mod n) in
        faces := [a; b; b+n; a+n] :: !faces
      done
    done;
    faces := List.init n (fun i -> n-1-i) :: !faces;
    faces := List.init n (fun i -> (k-1)*n + i) :: !faces;
    Some { Mesh.verts = Array.of_list (List.rev !verts); faces = !faces }
  end

(* upstream extrude2d (mesh.rt): prism, single cap faces *)
let extrude2d pts z0 z1 =
  let z0, z1 = min z0 z1, max z0 z1 in
  let n = List.length pts in
  let ccw = Csg.area2 pts > 0. in
  let pts = if ccw then pts else List.rev pts in
  let verts = ref [] in
  List.iter (fun (x,y) ->
    verts := v3 x y z1 :: v3 x y z0 :: !verts) pts;
  let faces = ref [] in
  for i = 0 to n - 1 do
    let a = i*2 and b = ((i+1) mod n)*2 in
    faces := [a; b; b+1; a+1] :: !faces
  done;
  faces := List.init n (fun i -> (n-1-i)*2) :: !faces;
  faces := List.init n (fun i -> i*2+1) :: !faces;
  { Mesh.verts = Array.of_list (List.rev !verts); faces = !faces }

(* upstream z_foot: outline, hole prisms, z range of a z prism *)
let z_foot (m : Mesh.mesh) =
  match flat_sides m with
  | None -> None
  | Some (e, norms) ->
    let lo, hi = Mesh.bbox m in
    let zt = (hi.z -. lo.z) *. 1e-4 in
    let outer = ref [] and holes = ref Mesh.empty in
    let ok = ref (zt > 1e-12) in
    let seen = Array.make (Array.length e) false in
    for i = 0 to Array.length e - 1 do
      let l = ref [] in
      let h = ref i in
      while e.(!h).r0 >= 0 && not seen.(!h) do
        seen.(!h) <- true;
        let p = m.Mesh.verts.(e.(!h).r0) in
        let nz = norms.(e.(!h).r2).z in
        let up = abs_float (p.z -. hi.z) < zt in
        ok := !ok && (up || abs_float (p.z -. lo.z) < zt)
              && (abs_float nz < 0.02
                  || (abs_float nz > 0.99 && up = (nz > 0.)));
        if nz > 0.99 then l := (p.x, p.y) :: !l;
        h := e.(!h).r1
      done;
      let l = List.rev !l in
      if l <> [] then begin
        ok := !ok && List.length l > 2 && not (crosses_outline l);
        if Csg.area2 l > 0. then begin
          ok := !ok && !outer = [];
          outer := l
        end else
          holes := Mesh.append !holes
            (extrude2d l (lo.z +. lo.z -. hi.z) (hi.z +. hi.z -. lo.z))
      end
    done;
    if !ok && !outer <> [] then Some (!outer, !holes, lo.z, hi.z)
    else None

(* upstream sharp_rim_width *)
let sharp_rim_width (m : Mesh.mesh) pts z0 z1 w =
  let dirs = ref [] and ok = ref true in
  Array.iter (fun v ->
    if v.z <> z0 && v.z <> z1 then ok := false
    else begin
      let rec pos i = function
        | [] -> -1
        | (x,y) :: tl -> if x = v.x && y = v.y then i else pos (i+1) tl in
      let i = pos 0 pts in
      if i < 0 then ok := false
      else begin
        let (_,(a1,a2),(b1,b2),_,_) = corner2 pts i in
        let den = 1. -. a1*.b1 -. a2*.b2 in
        dirs := v3 ((a2-.b2)/.den) ((b1-.a1)/.den) 0. :: !dirs
      end
    end) m.Mesh.verts;
  if not !ok then None
  else begin
    let dirs = Array.of_list (List.rev !dirs) in
    (* horizontal cap triangles, ear diagonals via triangulate_loops *)
    let tris = ref [] in
    List.iter (fun f ->
      let vs = List.map (fun i -> m.Mesh.verts.(i)) f in
      if List.for_all (fun v -> v.z = (List.hd vs).z) vs
         && List.length f > 3 then begin
        let n = face_normal m f in
        match Csg.triangulate_loops [vs] n with
        | Some polys ->
          List.iter (fun poly ->
            let idx = List.map (fun p ->
              let r = ref (-1) in
              Array.iteri (fun i v -> if v = p then r := i) m.Mesh.verts;
              !r) poly in
            let rec fan = function
              | a :: b :: (c :: _ as tl) ->
                tris := (a,b,c) :: !tris; fan (a :: tl)
              | _ -> () in
            fan idx) polys
        | None -> ()
      end else begin
        let rec fan = function
          | a :: b :: (c :: _ as tl) ->
            tris := (a,b,c) :: !tris; fan (a :: tl)
          | _ -> () in
        fan f
      end) m.Mesh.faces;
    let w = ref w and bad = ref false in
    List.iter (fun (i,j,k) ->
      if not !bad then begin
        let vs = m.Mesh.verts in
        let p = sub vs.(j) vs.(i) and q = sub vs.(k) vs.(i) in
        if p.z = 0. && q.z = 0. then begin
          let u = sub dirs.(j) dirs.(i) and v = sub dirs.(k) dirs.(i) in
          let area = (cross p q).z in
          if area = 0. then bad := true
          else begin
            let a = (cross u v).z /. area in
            let b = ((cross p v).z +. (cross u q).z) /. area in
            let disc = b*.b -. 4. *. 0.95 *. a in
            if disc >= 0. then begin
              let d = sqrt disc in
              if b > 0. && a < 0. then
                w := min !w ((b +. d) /. (-2. *. a))
              else if d > b then
                w := min !w (2. *. 0.95 /. (d -. b))
            end
          end
        end
      end) !tris;
    if !bad then None else Some !w
  end

(* ---- upstream crossings (csg.rt pierces/enters/crossings) ---- *)
let pierces u v (p,q,r) eps =
  let n0 = cross (sub q p) (sub r p) in
  let l = len n0 in
  let n = mul n0 (1. /. l) in
  let d = dot (sub u p) n and f = dot (sub v p) n in
  if not (min d f < -.eps && max d f > eps) then false
  else begin
    let x = lerp u v (d /. (d -. f)) in
    let on a b =
      dot (cross (sub b a) (sub x a)) n > -.eps *. len (sub b a) in
    l > eps *. (len (sub q p) +. len (sub r p))
    && on p q && on q r && on r p
  end

let enters (a,b,c) t eps =
  pierces a b t eps || pierces b c t eps || pierces c a t eps

let crossings ts eps =
  let ts = Array.of_list ts in
  let boxes = Array.map (fun (a,b,c) ->
    (vmin a (vmin b c), vmax a (vmax b c))) ts in
  let ord = Array.init (Array.length ts) (fun i -> i) in
  Array.sort (fun i j -> compare (fst boxes.(i)).x (fst boxes.(j)).x) ord;
  let out = ref [] in
  for ai = 0 to Array.length ord - 1 do
    let i = ord.(ai) in
    let (l,h) = boxes.(i) in
    let bi = ref (ai+1) in
    while !bi < Array.length ord
          && (fst boxes.(ord.(!bi))).x <= h.x do
      let j = ord.(!bi) in
      let (k,g) = boxes.(j) in
      if Csg.boxes_overlap l h k g 0.
         && (enters ts.(i) ts.(j) eps || enters ts.(j) ts.(i) eps)
      then out := j :: i :: !out;
      incr bi
    done
  done;
  List.rev !out

(* upstream bevel_split: move corners, strips + patches;
   bad corners halved, up to 20 rounds, crossings checked. *)
let bevel_split (m : Mesh.mesh) w segs eps =
  match flat_sides m with
  | None -> None
  | Some (e, norms) ->
    let nh = Array.length e in
    let sharp = Array.make nh false in
    let part = Array.make (Array.length m.Mesh.verts) 0. in
    let pos = Array.make nh (zero, zero) in
    for h = 0 to nh - 1 do
      if e.(h).r0 >= 0 then begin
        pos.(h) <- (m.Mesh.verts.(e.(h).r0), zero);
        if dot norms.(e.(h).r2) norms.(e.(e.(h).r3).r2)
           < 0.866025402784 then begin
          sharp.(h) <- true; part.(e.(h).r0) <- 1.
        end
      end
    done;
    let next_sharp h =
      let c = ref (around e h) in
      while not sharp.(!c) do c := around e !c done; !c in
    let corner_in h c =
      let v = e.(h).r0 in
      let n1 = norms.(e.(around e h).r2) and n2 = norms.(e.(c).r2) in
      let n = ref n1 and flat = ref true in
      let k = ref (around e h) in
      while !k <> c do
        k := around e !k;
        let q = norms.(e.(!k).r2) in
        n := add !n q;
        flat := !flat && dot q n1 > 0.995
      done;
      let n = norm !n in
      if h = c then (m.Mesh.verts.(v), n)
      else begin
        let u1 = norm (along m e h) and u2 = norm (along m e c) in
        let s1, s2 = if !flat then (n,n) else (n1,n2) in
        let a = norm (cross u1 s1) and b = norm (cross s2 u2) in
        let q = add a b in
        let d, l =
          if !flat then begin
            let den = 1. +. dot a b in
            if den > 0.15 then (q, 1. /. den) else (norm q, 1.)
          end else begin
            let k = norm (cross n1 n2) in
            ((if dot k q < 0. then neg k else k),
             2. /. max (len (cross k u1) +. len (cross k u2)) 0.8)
          end in
        let d = mul d (min l (2.5 /. len d)) in
        let t = ref w in
        let k = ref h in
        let rec loop () =
          let u = along m e !k in
          let qq = dot d u in
          if qq > len u *. 1e-6 then
            t := min !t (dot u u /. qq *.
              if part.(e.(e.(!k).r3).r0) > 0. then 0.45 else 0.85);
          if !k <> c then (k := around e !k; loop ()) in
        loop ();
        (add m.Mesh.verts.(v) (mul d (!t *. part.(v))), n)
      end in
    let arc (a,na) (b,nb) =
      let g = dot na nb in
      let den = 1. -. g *. g in
      let q = mul (add a b) 0.5 in
      if den > 0.05 then begin
        let d = sub a q in
        let r = dot d na and s = -. dot d nb in
        let k = sqrt ((g +. 1.) *. 0.5) in
        (mul (add q (add (mul na ((r -. g*.s) /. den))
                          (mul nb ((s -. g*.r) /. den)))) k, k)
      end else (q, 1.) in
    let blend a b c x =
      let p = arc a b and q = arc b c and r = arc c a in
      let i = 2. *. x.x *. x.y and j = 2. *. x.y *. x.z
      and k = 2. *. x.z *. x.x in
      let s = add (add (mul (fst p) i) (mul (fst q) j))
        (add (mul (fst r) k)
          (add (mul (fst a) (x.x*.x.x))
            (add (mul (fst b) (x.y*.x.y)) (mul (fst c) (x.z*.x.z))))) in
      mul s (1. /. (snd p *. i +. snd q *. j +. snd r *. k +. dot x x)) in
    let out = ref None in
    let round = ref 0 in
    while !round < 20 && !out = None do
      incr round;
      for h = 0 to nh - 1 do
        if sharp.(h) then begin
          let c = next_sharp h in
          let p = corner_in h c in
          let k = ref h in
          let rec loop () =
            k := around e !k; pos.(!k) <- p;
            if !k <> c then loop () in
          loop ()
        end
      done;
      let bad = ref [] in
      let verts = ref [] and nv = ref 0 in
      let faces = ref [] in
      let addv p = verts := p :: !verts; incr nv; !nv - 1 in
      let close pts =
        faces := List.map addv pts :: !faces in
      let patch_at h s u =
        let k = next_sharp h in
        let l = next_sharp k in
        let t = segs - s - u in
        blend pos.(h) pos.(k) pos.(l)
          (v3 (float t) (float s) (float u)) in
      for h = 0 to nh - 1 do
        let r = e.(h) in
        if r.r0 >= 0 then begin
          let d = along m e h in
          let p = fst pos.(h) and q = fst pos.(r.r1) in
          if dot (sub q p) d < dot d d *. 0.05 then
            bad := p :: q :: !bad
        end;
        if sharp.(h) then begin
          let n = ref 1 and k = ref (next_sharp h) in
          while !k > h do incr n; k := next_sharp !k done;
          for s = 0 to segs - 1 do
            if h < r.r3 then
              close [patch_at h s 0; patch_at h (s+1) 0;
                     patch_at r.r3 (segs-s-1) 0; patch_at r.r3 (segs-s) 0];
            let u = ref 0 in
            while !k = h && !n = 3 && s + !u < segs do
              if s + !u + 1 < segs then
                close [patch_at h (s+1) !u; patch_at h s !u;
                       patch_at h s (!u+1); patch_at h (s+1) (!u+1)]
              else
                close [patch_at h (s+1) !u; patch_at h s !u;
                       patch_at h s (!u+1)];
              incr u
            done
          done;
          if !k = h && !n > 3 then begin
            let pts = ref [] in
            let kk = ref h in
            for s = 0 to !n * segs - 1 do
              pts := patch_at !kk (s mod segs) 0 :: !pts;
              if (s+1) mod segs = 0 then kk := next_sharp !kk
            done;
            close (List.rev !pts)
          end
        end
      done;
      if !bad = [] then begin
        (* upstream add_sides: loops of each flat side together *)
        let starts = Array.make (Array.length norms) [] in
        let seen = Array.make nh false in
        for h = 0 to nh - 1 do
          let k = ref h in
          while e.(!k).r0 >= 0 && not seen.(!k) do
            if !k = h then starts.(e.(h).r2) <- h :: starts.(e.(h).r2);
            seen.(!k) <- true; k := e.(!k).r1
          done
        done;
        Array.iteri (fun i ss ->
          if ss <> [] then begin
            let loops = List.map (fun s ->
              let loop_pts = ref [] in
              let k = ref s in
              let rec go () =
                loop_pts := fst pos.(!k) :: !loop_pts;
                k := e.(!k).r1;
                if !k <> s then go () in
              go (); List.rev !loop_pts) ss in
            match Csg.triangulate_loops loops norms.(i) with
            | Some polys -> List.iter close polys
            | None -> bad := List.concat loops @ !bad
          end) starts;
        if !bad = [] then begin
          let o = { Mesh.verts = Array.of_list (List.rev !verts);
                    faces = !faces } in
          let ts = Csg.mesh_tris o in
          let tsa = Array.of_list ts in
          List.iter (fun i ->
            let (a,b,c) = tsa.(i) in bad := a :: b :: c :: !bad)
            (crossings ts eps)
        end
      end;
      if !bad = [] then begin
        let o = Mesh.cleanup
          { Mesh.verts = Array.of_list (List.rev !verts);
            faces = !faces } in
        let r = Mesh.report m and q = Mesh.report o in
        if q.Mesh.watertight && q.Mesh.shells = r.Mesh.shells
           && q.Mesh.genus = r.Mesh.genus then out := Some o
        else bad := [zero]
      end;
      if !out = None && !bad <> [] then begin
        let hit = Array.make (Array.length part) false in
        List.iter (fun p ->
          let at = ref (-1) and l = ref 1e300 in
          for h = 0 to nh - 1 do
            if e.(h).r0 >= 0 then begin
              let d = len2 (sub (fst pos.(h)) p) in
              if d < !l then (l := d; at := h)
            end
          done;
          if !at >= 0 then begin
            let v = e.(!at).r0 in
            if not hit.(v) then begin
              hit.(v) <- true;
              part.(v) <- if part.(v) > 0.1 then part.(v) *. 0.5 else 0.
            end
          end) !bad
      end
    done;
    !out

(* upstream closed_shape (mesh.rt) *)
let closed_shape (m : Mesh.mesh) =
  let r = Mesh.report m in
  if r.Mesh.watertight then Some (r.Mesh.shells, r.Mesh.genus) else None

(* upstream boolean_near lives in csg.ml (csg.rt): local
   boolean of the faces near the tool, with sides, the
   thread_edges skip set and near_split's fan ray grid *)
let boolean_near = Csg.boolean_near

(* upstream lines_near *)
let lines_near (a,b) (p,q) s =
  let u = sub b a and v = sub q p and w = sub a p in
  let uu = len2 u and vv = len2 v and uv = dot u v in
  let part x y = if y > 0. then max 0. (min 1. (x /. y)) else 0. in
  let i = part (uv *. dot w v -. vv *. dot w u) (uu*.vv -. uv*.uv) in
  let j = part (dot (add w (mul u i)) v) vv in
  let i = part (dot (sub (mul v j) w) u) uu in
  len (sub (add w (mul u i)) (mul v j)) < s

(* upstream bevel, general path: sharp -> bevel_split;
   convex -> plane clip with limited widths; otherwise
   chain cutters (fill concave, cut convex) booleaned in
   batches, splitting batches that change closed shape. *)
let bevel (m : Mesh.mesh) sel w segs =
  if w = 0. then Some m
  else begin
    let lo, hi = Mesh.bbox m in
    let tol = 1e-5 *. len (sub hi lo) in
    let segs = max 1 segs in
    let es0 = select_edges m sel in
    (* upstream bevel returns the part unchanged when no edge
       is selected (lang.rt warns); dropping the mesh here
       sent smooth parts (sphere/torus) to the SDF surface
       net, with wrong F, volume and bbox *)
    if es0 = [] then Some m
    else begin
      let foot = z_foot m in
      let sharp_try =
        if sel <> "sharp" then None
        else begin
          let r = match foot with
            | Some (pts, _, z0, z1)
              when Array.length m.Mesh.verts = List.length pts * 2
                   && List.length m.Mesh.faces = List.length pts + 2
                   && List.for_all (fun (a,b,_,_) -> a.z = b.z) es0
                   && not (is_convex_solid m) ->
              (match sharp_rim_width m pts z0 z1 w with
               | Some d -> rim_rings pts z0 z1 d segs true true []
               | None -> None)
            | _ -> None in
          match r with
          | Some _ -> r
          | None -> bevel_split m w segs (tol *. 1e-4)
        end in
      match sharp_try with
      | Some o -> Some o
      | None -> begin
      let es = chain es0 tol in
      let sel, _ax, _prism, top, bot, ws =
        width_limit m sel es w tol in
      if is_convex_solid m then begin
        let polys = ref (List.map (fun f ->
          List.map (fun i -> m.Mesh.verts.(i)) f) m.Mesh.faces) in
        List.iter2 (fun (pa,pb,n1,n2) (w1,w2) ->
          List.iter (fun (n,pw) -> polys := clip_convex !polys n pw)
            (bevel_planes pa pb n1 n2 w1 w2 segs)) es ws;
        if segs = 1 then begin
          let ends = List.concat (List.map2 (fun (pa,pb,_,_) (w1,w2) ->
            let d = sub pb pa in
            let l = len d in
            if l > 1e-12 then
              [(pa, mul d (1. /. l), min w1 w2);
               (pb, mul d (-1. /. l), min w1 w2)]
            else []) es ws) in
          let used = Array.make (List.length ends) false in
          List.iteri (fun i (v,_,_) ->
            if not used.(i) then begin
              let dirs = ref [] and wk = ref w in
              List.iteri (fun j (u,d,wj) ->
                if not used.(j) && len (sub u v) <= tol then begin
                  used.(j) <- true; dirs := d :: !dirs;
                  wk := min !wk wj
                end) ends;
              match !dirs with
              | [d0;d1;d2] ->
                let at a b = add v (mul (add a b)
                  (!wk /. max (len (cross a b)) 1e-9)) in
                let p0 = at d0 d1 and p1 = at d1 d2 and p2 = at d2 d0 in
                let n = cross (sub p1 p0) (sub p2 p0) in
                if len n > 1e-14 then begin
                  let n = norm n in
                  let n = if dot n (sub v p0) < 0. then neg n else n in
                  polys := clip_convex !polys n (dot n p0)
                end
              | _ -> ()
            end) ends
        end;
        let verts = ref [] and nv = ref 0 in
        let faces = List.map (fun poly ->
          List.map (fun v -> verts := v :: !verts; incr nv; !nv - 1) poly)
          !polys in
        Some (Mesh.cleanup
          { Mesh.verts = Array.of_list (List.rev !verts); faces })
      end else begin
        (* upstream z-prism rebuild from its outline *)
        let prism_try = match foot with
          | Some (pts, holes, z0, z1)
            when sel <> "sharp"
                 && (holes.Mesh.faces = []
                     || ((top || bot) && sel <> "all")) ->
            let cut, own =
              if sel = "all" && segs = 1 then
                (match round_outline pts w 1 (-1.) with
                 | Some r -> r | None -> ([], []))
              else ([], []) in
            let cap =
              if cut = [] then []
              else begin
                let c = inset_pts pts (inset_dirs pts false)
                          (min w ((z1-.z0) *. 0.45)) in
                List.map (fun i -> List.nth c i) own
              end in
            let r =
              if sel = "vertical" then
                (match round_outline pts w segs (-1.) with
                 | Some (o, _) -> Some (extrude2d o z0 z1)
                 | None -> None)
              else if top && bot && sel = "all" then
                if cut = [] then None
                else rim_rings cut z0 z1 w 1 true true cap
              else if top || bot then
                rim_rings pts z0 z1 w segs top bot []
              else None in
            (match r with
             | Some o ->
               let o = if sel = "all" then Mesh.weld o (w *. 1e-9)
                       else o in
               let o = if holes.Mesh.faces <> [] then
                         Csg.boolean o holes Csg.Subtract else o in
               Some o
             | None -> None)
          | _ -> None in
        match prism_try with
        | Some o -> Some o
        | None -> begin
        (* non-convex: chain cutters + booleans *)
        let tris = Csg.mesh_tris m in
        let n = List.length es in
        let fills = List.map2 (fun (pa,pb,n1,n2) (w1,w2) ->
          Csg.ray_inside_tris tris
            (add (mul (add pa pb) 0.5)
               (mul (sub n1 n2) (min w1 w2 *. 0.01)))) es ws in
        let link = Array.make (2*n) max_int in
        for a = 0 to 2*n - 1 do
          let p = end_of es a in
          for b = 0 to 2*n - 1 do
            if b/2 <> a/2 && len (sub p (end_of es b)) <= tol then
              link.(a) <- if link.(a) = max_int then b else max_int - 1
          done
        done;
        for a = 0 to 2*n - 1 do
          let b = link.(a) in
          if b < 2*n && not (link.(b) = a
                              && not (List.nth fills (a/2))
                              && not (List.nth fills (b/2))
                              && bends_in es a b && bends_in es b a)
          then link.(a) <- max_int
        done;
        let hollow = select_edges m "concave" in
        let cutters = ref [] in
        let done_ = Array.make n false in
        for s = 0 to n - 1 do
          if not done_.(s) then begin
            let at = ref (2*s) and closed = ref false in
            while link.(!at) < 2*n && not !closed do
              at := link.(!at) lxor 1;
              closed := !at / 2 = s
            done;
            let ch = ref [] in
            while !at < 2*n && not done_.(!at / 2) do
              ch := (!at lxor 1) :: !ch;
              done_.(!at / 2) <- true;
              at := link.(!at lxor 1)
            done;
            let ch = List.rev !ch in
            let fill = List.nth fills s in
            (* upstream bevel run: fill narrows where its
               faces grow narrow, else run on past free end *)
            let runs end_ =
              let (_,_,n1,n2) = List.nth es (end_ / 2) in
              let p = end_of es end_ in
              let d = norm (sub p (end_of es (end_ lxor 1))) in
              let (u,v) = List.nth ws (end_ / 2) in
              let w = min u v in
              let c = sub p (mul (add n1 n2) (w *. 0.01)) in
              if fill then begin
                let (pa,pb,_,_) = List.nth es s in
                match cutter_profile pa pb n1 n2 u v segs true with
                | None -> 0.
                | Some (_, prof) ->
                  let prof = Array.of_list prof in
                  let sv = ref 0. and out = ref 0. in
                  while !sv < 10. do
                    let cc = sub c (mul d (w *. (!sv +. 0.25))) in
                    if Csg.ray_inside_tris tris (add cc prof.(0))
                       && Csg.ray_inside_tris tris
                            (add cc prof.(segs)) then begin
                      out := -. w *. !sv; sv := 10.
                    end else sv := !sv *. 2. +. 1.
                  done;
                  !out
              end else if !closed
                || not (List.exists (fun (a,b,_,_) ->
                          len (sub a p) <= tol
                          || len (sub b p) <= tol) hollow
                        && Csg.ray_inside_tris tris
                             (add c (mul d (w *. 0.5))))
              then max u v else 0. in
            let run = (runs (List.hd ch lxor 1),
                       runs (List.nth ch (List.length ch - 1))) in
            match chain_cutter es ws ch !closed segs fill run with
            | Some c ->
              let (pa,pb,_,_) = List.nth es s in
              let (w1,w2) = List.nth ws s in
              let pad = max tol 1e-5 in
              let (o,e,r) =
                if List.length ch > 1 then begin
                  let nv = Array.length c.Mesh.verts in
                  let o = mul (Array.fold_left add zero c.Mesh.verts)
                            (1. /. float nv) in
                  let r = Array.fold_left (fun acc v ->
                    max acc (len (sub v o) +. pad)) pad c.Mesh.verts in
                  (o, o, r)
                end else (pa, pb, max w1 w2 *. 3.) in
              cutters := (c, fill, (o,e), r) :: !cutters
            | None -> ()
          end
        done;
        if !cutters = [] then Some m
        else begin
          let cutters = Array.of_list (List.rev !cutters) in
          let pad = max tol 1e-5 in
          let out = ref m in
          let r0 = closed_shape m in
          let quick = ref (r0 <> None) in
          let tries = ref 4 in
          let finished = ref false in
          while not !finished do
            (* batches of cutters apart from each other; cuts
               grouped first, fills after, popped fills first *)
            let work = ref [] in
            List.iter (fun pass ->
              let first = List.length !work in
              for ii = Array.length cutters - 1 downto 0 do
                let (_,fill,line,r) = cutters.(ii) in
                if fill = pass then begin
                  let rec find idx = function
                    | [] -> None
                    | b :: tl ->
                      if idx >= first
                         && not (List.exists (fun j ->
                                   let (_,_,lj,rj) = cutters.(j) in
                                   lines_near line lj (r +. rj +. pad)) b)
                      then Some idx else find (idx+1) tl in
                  match find 0 !work with
                  | Some idx ->
                    work := List.mapi (fun k b ->
                      if k = idx then b @ [ii] else b) !work
                  | None -> work := !work @ [[ii]]
                end
              done) [false; true];
            let work = ref !work in
            while !work <> [] do
              let b = List.nth !work (List.length !work - 1) in
              work := List.filteri (fun i _ ->
                        i < List.length !work - 1) !work;
              let b = ref b in
              let fill = ((fun (_,f,_,_) -> f) cutters.(List.hd !b)) in
              let op = if fill then Csg.Union else Csg.Subtract in
              let skip = ref false in
              if !quick then begin
                let rest = ref [] in
                let rec chunks = function
                  | [] -> []
                  | l -> List.filteri (fun i _ -> i < 8) l
                         :: chunks (List.filteri (fun i _ -> i >= 8) l) in
                List.iter (fun some ->
                  let tool = List.fold_left (fun acc j ->
                    Mesh.append acc ((fun (c,_,_,_) -> c) cutters.(j)))
                    Mesh.empty some in
                  let tools = List.map (fun j ->
                    ((fun (c,_,_,_) -> c) cutters.(j))) some in
                  match boolean_near out tool tools op true true with
                  | Ok () -> ()
                  | Error _ ->
                    List.iter (fun j ->
                      let t = ((fun (c,_,_,_) -> c) cutters.(j)) in
                      match boolean_near out t [t] op true true with
                      | Error true -> rest := j :: !rest
                      | _ -> ()) some) (chunks !b);
                b := List.rev !rest;
                if !b = [] || !tries = 0 then skip := true
              end;
              if not !skip then begin
                let tool = List.fold_left (fun acc j ->
                  Mesh.append acc ((fun (c,_,_,_) -> c) cutters.(j)))
                  Mesh.empty !b in
                (* upstream: one try is enough where a batch
                   is split next, and once enough cutters
                   failed -- boolean_once (local boolean +
                   split_nonmanifold), no BSP retry, whose
                   merge_fragments(general=false) changed the
                   face count of accepted batches *)
                let next =
                  if r0 <> None
                     && (List.length !b > 1 || !tries = 0)
                  then Csg.split_nonmanifold
                         (Csg.boolean_local !out tool op)
                  else Csg.boolean !out tool op in
                if r0 = None || closed_shape next = r0 then
                  out := next
                else begin
                  if List.length !b = 1 then
                    tries := max 1 !tries - 1;
                  if List.length !b > 1 then begin
                    let half = List.length !b / 2 in
                    let x = List.filteri (fun i _ -> i < half) !b in
                    let y = List.filteri (fun i _ -> i >= half) !b in
                    work := !work @ [y; x]
                  end
                end
              end
            done;
            if !quick then out := Mesh.cleanup !out;
            if not !quick || closed_shape !out = r0 then
              finished := true
            else begin
              quick := false;
              out := m
            end
          done;
          Some !out
        end
        end
      end
      end
    end
  end

(* ---- upstream csg.rt pierced / untangle, ops.rt shell
   non-convex completion (pierced/untangle/no_wall), csg.rt
   bisect chain_region cap, csg.rt cap_openings for remesh.
   Provided here for blender_common to call; its current
   shell_mesh/bisect_mesh/remesh_mesh keep their labelled
   approximations until wired to these. ---- *)

let tri_pts (m : Mesh.mesh) =
  let vs, ts = Mesh.tri_mesh m in
  Array.of_list (List.map (fun (a, b, c) ->
    (vs.(a), vs.(b), vs.(c))) ts)

(* uniform grid over triangle boxes; oversized boxes go to a
   always-checked list *)
type tri_grid = {
  tg_tris : (v3 * v3 * v3) array;
  tg_lo : v3; tg_cell : float;
  tg_tbl : (int * int * int, int list) Hashtbl.t;
  tg_big : int list;
  tg_stamp : int array; tg_cur : int ref;
}

let tri_grid_new tris =
  let n = Array.length tris in
  let lo = ref zero and hi = ref zero in
  Array.iteri (fun i (a, b, c) ->
    let tlo = vmin a (vmin b c) and thi = vmax a (vmax b c) in
    if i = 0 then (lo := tlo; hi := thi)
    else (lo := vmin !lo tlo; hi := vmax !hi thi)) tris;
  let span = sub !hi !lo in
  let extent = max span.x (max span.y span.z) in
  let div = max 1 (min 64 (int_of_float
    (Float.cbrt (float (max 1 n))) * 2)) in
  let cell = if extent > 0. then extent /. float div else 1. in
  let tbl = Hashtbl.create 1024 and big = ref [] in
  let idx v0 v1 =
    (int_of_float (floor ((v0 -. v1) /. cell))) in
  Array.iteri (fun i (a, b, c) ->
    let tlo = vmin a (vmin b c) and thi = vmax a (vmax b c) in
    let x0 = idx tlo.x !lo.x and x1 = idx thi.x !lo.x in
    let y0 = idx tlo.y !lo.y and y1 = idx thi.y !lo.y in
    let z0 = idx tlo.z !lo.z and z1 = idx thi.z !lo.z in
    if (x1 - x0 + 1) * (y1 - y0 + 1) * (z1 - z0 + 1) > 512
    then big := i :: !big
    else
      for x = x0 to x1 do for y = y0 to y1 do for z = z0 to z1 do
        let k = (x, y, z) in
        Hashtbl.replace tbl k
          (i :: (try Hashtbl.find tbl k with Not_found -> []))
      done done done) tris;
  { tg_tris = tris; tg_lo = !lo; tg_cell = cell; tg_tbl = tbl;
    tg_big = !big; tg_stamp = Array.make n 0; tg_cur = ref 0 }

let tri_grid_query g lo hi f =
  incr g.tg_cur;
  let cur = !(g.tg_cur) in
  let visit i =
    if g.tg_stamp.(i) <> cur then begin
      g.tg_stamp.(i) <- cur; f i
    end in
  List.iter visit g.tg_big;
  let idx v0 v1 = int_of_float (floor ((v0 -. v1) /. g.tg_cell)) in
  let x0 = idx lo.x g.tg_lo.x and x1 = idx hi.x g.tg_lo.x in
  let y0 = idx lo.y g.tg_lo.y and y1 = idx hi.y g.tg_lo.y in
  let z0 = idx lo.z g.tg_lo.z and z1 = idx hi.z g.tg_lo.z in
  if (x1 - x0 + 1) * (y1 - y0 + 1) * (z1 - z0 + 1) > 8192 then
    Array.iteri (fun i _ -> visit i) g.tg_tris
  else
    for x = x0 to x1 do for y = y0 to y1 do for z = z0 to z1 do
      match Hashtbl.find_opt g.tg_tbl (x, y, z) with
      | Some lst -> List.iter visit lst
      | None -> ()
    done done done

(* upstream pierced: a transverse crossing of a mesh edge with
   a triangle; shared endpoints/coplanar edges are not *)
let pierced (m : Mesh.mesh) =
  let tris = tri_pts m in
  let g = tri_grid_new tris in
  let hit = ref false in
  Array.iter (fun (a, b, c) ->
    if not !hit then
      List.iter (fun (p, q) ->
        if not !hit then begin
          let d = sub q p in
          tri_grid_query g (vmin p q) (vmax p q) (fun id ->
            if not !hit then begin
              let (x, y, z) = tris.(id) in
              let n = cross (sub y x) (sub z x) in
              let denom = dot d n in
              if abs_float denom > 1e-10 *. len d *. len n then begin
                let t = dot (sub x p) n /. denom in
                if t > 1e-9 && t < 1. -. 1e-9
                   && Mesh.point_in_tri (add p (mul d t)) x y z n
                then hit := true
              end
            end)
        end) [ (a, b); (b, c); (c, a) ]) tris;
  !hit

(* upstream RayGrid::wound: more of the surface goes around
   the point the right way than inside out (signed laps > 0),
   not ray parity -- a piece inside a twice-wound fold is
   parity-inside but not solid, and keeping it left shell
   walls self-crossing (WT=NO). Laps over the grid's
   triangles; the cell pruning upstream does not change the
   count for points in the mesh box. *)
let ray_wound ray p0 =
  let oy, oz = ray.Csg.rg_off in
  let py = p0.y +. oy and pz = p0.z +. oz in
  let laps = ref 0 in
  for t = 0 to ray.Csg.rg_nt - 1 do
    let a = ray.Csg.rg_vs.(ray.Csg.rg_tidx.(3 * t)) in
    let b = ray.Csg.rg_vs.(ray.Csg.rg_tidx.(3 * t + 1)) in
    let c = ray.Csg.rg_vs.(ray.Csg.rg_tidx.(3 * t + 2)) in
    let d1 = (py -. b.y) *. (a.z -. b.z)
             -. (a.y -. b.y) *. (pz -. b.z) in
    let d2 = (py -. c.y) *. (b.z -. c.z)
             -. (b.y -. c.y) *. (pz -. c.z) in
    if d1 *. d2 >= 0. then begin
      let d3 = (py -. a.y) *. (c.z -. a.z)
               -. (c.y -. a.y) *. (pz -. a.z) in
      let neg = d1 < 0. || d2 < 0. || d3 < 0. in
      let pos = d1 > 0. || d2 > 0. || d3 > 0. in
      if not (neg && pos) then begin
        let n = cross (sub b a) (sub c a) in
        if abs_float n.x >= 1e-300 then begin
          let x = a.x -. (n.y *. (py -. a.y)
                          +. n.z *. (pz -. a.z)) /. n.x in
          if x > p0.x then
            laps := !laps + (if n.x > 0. then 1 else -1)
        end
      end
    end
  done;
  !laps > 0

(* upstream untangle: cut faces where they cross, keep pieces
   with solid behind and none in front (wound, above). *)
let untangle (m : Mesh.mesh) =
  let lo, hi = Mesh.bbox m in
  let size = max (len (sub hi lo)) 1e-12 in
  let eps = 1e-9 *. size in
  let seps = Csg.eps *. min 1. size in
  let vs, ts = Mesh.tri_mesh m in
  let t = { Mesh.verts = vs;
            faces = List.map (fun (a, b, c) -> [a; b; c]) ts } in
  let ps = Array.of_list (Csg.to_polys t) in
  let ray = Csg.ray_grid_new t lo hi in
  (* candidate crossing polys by box grid over poly boxes *)
  let boxes = Array.map (fun p -> p.Csg.bx) ps in
  let tris = Array.map (fun p ->
    match p.Csg.v with a :: b :: c :: _ -> (a, b, c)
    | _ -> (zero, zero, zero)) ps in
  let g = tri_grid_new tris in
  let out = ref [] in
  Array.iteri (fun i p ->
    let (plo, phi) = boxes.(i) in
    let pad = v3 eps eps eps in
    let crossing = ref [] in
    tri_grid_query g (sub plo pad) (add phi pad) (fun j ->
      if j <> i && Csg.may_cross p ps.(j) eps
      then crossing := ps.(j) :: !crossing);
    List.iter (fun f ->
      let c = Csg.centroid_poly f in
      let d = mul f.Csg.n (eps *. 10.) in
      if ray_wound ray (sub c d)
         && not (ray_wound ray (add c d))
      then out := f :: !out)
      (Csg.split_local p !crossing eps seps)) ps;
  Csg.from_polys (Csg.merge_fragments !out ps)

(* upstream no_wall helpers: visit / only_on *)
let only_on ps (m : Mesh.mesh) eps =
  if ps = [] then []
  else begin
    let tris = tri_pts m in
    let g = tri_grid_new tris in
    List.filter (fun p ->
      let found = ref false in
      let pad = v3 eps eps eps in
      tri_grid_query g (sub p pad) (add p pad) (fun id ->
        if not !found then begin
          let (a, b, c) = tris.(id) in
          if Gauge.point_tri_dist p a b c < eps then found := true
        end);
      !found) ps
  end

let no_wall (m : Mesh.mesh) (inner : Mesh.mesh)
    (out : Mesh.mesh) below eps =
  let set = Hashtbl.create 1024 in
  let new_ = ref [] in
  let visit (mm : Mesh.mesh) who below =
    let twice = ref 0 in
    Array.iter (fun p ->
      let k = (Int64.bits_of_float (p.x +. 0.),
               Int64.bits_of_float (p.y +. 0.),
               Int64.bits_of_float (p.z +. 0.)) in
      match Hashtbl.find_opt set k with
      | None ->
        Hashtbl.replace set k who;
        if p.z < below then new_ := p :: !new_
      | Some old ->
        if old = who then incr twice;
        Hashtbl.replace set k who) mm.Mesh.verts;
    !twice in
  let touching = visit m 1 (-1e300) in
  ignore (visit inner 2 (-1e300));
  let twice = visit out 3 below in
  let rest = only_on (only_on !new_ m eps) inner eps in
  rest <> [] || twice > touching

(* upstream cap_openings: close simple boundary loops with
   centroid fans opposite the existing edges, for remesh
   sampling. Returns (closed_ok, tris with caps appended). *)
let cap_openings (m : Mesh.mesh) tris =
  match Csg.boundary_loops m with
  | None -> (false, tris)
  | Some loops ->
    if List.exists (fun r -> List.length r < 3) loops
    then (false, tris)
    else begin
      let caps = ref [] in
      List.iter (fun ring ->
        let center = mul (List.fold_left add zero ring)
            (1. /. float (List.length ring)) in
        let prev = ref (List.hd (List.rev ring)) in
        List.iter (fun p ->
          caps := (center, p, !prev) :: !caps; prev := p) ring)
        loops;
      (true, tris @ List.rev !caps)
    end

let remesh_cap_openings (m : Mesh.mesh) = cap_openings m []

(* upstream csg.rt bisect: keep n.p <= w, cap from the cut
   edges run backwards around it; chain_region cancels
   opposite pairs and triangulates loops together, so a bore
   stays open. None when the cap fails on a watertight part. *)
let bisect (m : Mesh.mesh) n w =
  let lo, hi = Mesh.bbox m in
  let size = len (sub hi lo) in
  let eps = size *. 1e-9 in
  if not (Array.exists (fun v -> dot n v > w +. eps) m.Mesh.verts)
  then Some m
  else if not (Array.exists (fun v -> dot n v < w -. eps)
                 m.Mesh.verts)
  then Some Mesh.empty
  else begin
    let shift = len lo > size *. 256. in
    let local = Mesh.split_warped m in
    let local = if shift then Mesh.translate local (neg lo)
                else local in
    let w = if shift then w -. dot n lo else w in
    let plane = { Csg.pn = n; Csg.pw = w } in
    let back = ref [] and same = ref [] in
    let front = ref [] and opp = ref [] in
    List.iter (fun p ->
      Csg.split_eps eps plane p same opp front back)
      (Csg.to_polys local);
    (* upstream pour(same, back): back polys in split order,
       then the coplanar same-facing ones *)
    back := List.rev !back @ List.rev !same;
    let edges = ref [] and touches = ref [] in
    List.iter (fun p ->
      let a = Array.of_list p.Csg.v in
      let k = Array.length a in
      for i = 0 to k - 1 do
        let pa = a.(i) and pb = a.((i + 1) mod k) in
        if abs_float (dot n pa -. w) <= eps then begin
          touches := pa :: !touches;
          if abs_float (dot n pb -. w) <= eps then begin
            edges := (pb, pa) :: !edges;
            touches := lerp pa pb 0.5 :: !touches
          end
        end
      done) !back;
    edges := List.rev !edges; touches := List.rev !touches;
    let join = eps *. 0.25 in
    let fails = ref false in
    if !edges <> [] then begin
      match Csg.chain_region !edges n join with
      | Some cap ->
        List.iter (fun v ->
          if List.exists (fun q ->
                Csg.pt_in_convex q v n (-.eps)) !touches
          then fails := true;
          match Csg.poly_of_pts v with
          | Some p -> back := !back @ [ p ]
          | None -> ()) cap
      | None ->
        fails := (Mesh.report m).Mesh.watertight
    end;
    (* upstream from_polys(back, join, []) then fix_tjunctions
       at join, not cleanup at 1e-7 of the diag *)
    let out = Csg.from_polys_gen !back join [] in
    let out = Csg.thread_edges out join in
    let out = if shift then Mesh.translate out lo else out in
    if !fails
       || (not (Mesh.report out).Mesh.watertight
           && (Mesh.report m).Mesh.watertight)
    then None else Some out
  end

(* ---- upstream ops.rt shell, complete: convex erosion, else
   offset_raw + turned guard + pierced/untangle + boolean +
   no_wall ---- *)

let solve3 a r =
  let det = a.(0).(0) *. (a.(1).(1) *. a.(2).(2) -. a.(1).(2) *. a.(2).(1))
    -. a.(0).(1) *. (a.(1).(0) *. a.(2).(2) -. a.(1).(2) *. a.(2).(0))
    +. a.(0).(2) *. (a.(1).(0) *. a.(2).(1) -. a.(1).(1) *. a.(2).(0)) in
  if abs_float det < 1e-18 then None
  else
    let dx = r.(0) *. (a.(1).(1) *. a.(2).(2) -. a.(1).(2) *. a.(2).(1))
      -. a.(0).(1) *. (r.(1) *. a.(2).(2) -. a.(1).(2) *. r.(2))
      +. a.(0).(2) *. (r.(1) *. a.(2).(1) -. a.(1).(1) *. r.(2)) in
    let dy = a.(0).(0) *. (r.(1) *. a.(2).(2) -. a.(1).(2) *. r.(2))
      -. r.(0) *. (a.(1).(0) *. a.(2).(2) -. a.(1).(2) *. a.(2).(0))
      +. a.(0).(2) *. (a.(1).(0) *. r.(2) -. r.(1) *. a.(2).(0)) in
    let dz = a.(0).(0) *. (a.(1).(1) *. r.(2) -. r.(1) *. a.(2).(1))
      -. a.(0).(1) *. (a.(1).(0) *. r.(2) -. r.(1) *. a.(2).(0))
      +. r.(0) *. (a.(1).(0) *. a.(2).(1) -. a.(1).(1) *. a.(2).(0)) in
    Some (v3 (dx /. det) (dy /. det) (dz /. det))

let turned (m : Mesh.mesh) (o : Mesh.mesh) tol =
  if Mesh.volume m *. Mesh.volume o < 0. then 1.
  else begin
    let bad = ref 0. and all = ref 1e-300 in
    List.iter (fun f ->
      let n = Mesh.face_normal m f in
      match f with
      | [] -> ()
      | i0 :: rest ->
        let p = o.Mesh.verts.(i0) in
        let s = ref 0. in
        let rec go = function
          | a :: (b :: _ as tl) ->
            s := !s +. dot (cross (sub o.Mesh.verts.(a) p)
                              (sub o.Mesh.verts.(b) p)) n;
            go tl
          | _ -> () in
        go rest;
        all := !all +. abs_float !s;
        if !s < -. tol *. tol then bad := !bad -. !s) m.Mesh.faces;
    !bad /. !all
  end

let offset_raw (m : Mesh.mesh) t top tol =
  let n = Array.length m.Mesh.verts in
  let vn = Array.make n [] in
  List.iter (fun f ->
    let fnrm = Mesh.face_normal m f in
    List.iter (fun vi ->
      if not (List.exists (fun q -> dot q fnrm > 0.9999) vn.(vi))
      then vn.(vi) <- fnrm :: vn.(vi)) f) m.Mesh.faces;
  (* upstream appends normals/neighbours in face order; the
     corner walk below takes the last collinear neighbour, so
     order is semantics, not just rounding *)
  let vn = Array.map List.rev vn in
  let out_verts = Array.copy m.Mesh.verts in
  for i = 0 to n - 1 do
    let p = m.Mesh.verts.(i) and ns = vn.(i) in
    if ns <> [] then begin
      let avg = norm (List.fold_left add zero ns) in
      let reg = 1e-10 in
      let a = Array.make_matrix 3 3 0. and r = Array.make 3 0. in
      let guess = sub p (mul avg t) in
      List.iter (fun q ->
        let d = if q.z > 0.999 && abs_float (p.z -. top) < tol
                then dot q p +. t else dot q p -. t in
        let qa = [| q.x; q.y; q.z |] in
        for u = 0 to 2 do
          for v = 0 to 2 do
            a.(u).(v) <- a.(u).(v) +. qa.(u) *. qa.(v)
          done;
          r.(u) <- r.(u) +. qa.(u) *. d
        done) ns;
      let ga = [| guess.x; guess.y; guess.z |] in
      for u = 0 to 2 do
        a.(u).(u) <- a.(u).(u) +. reg;
        r.(u) <- r.(u) +. reg *. ga.(u)
      done;
      out_verts.(i) <- (match solve3 a r with
                        | Some q ->
                            let d = sub q p in
                            let lim = 4. *. abs_float t in
                            let l = len d in
                            if l > lim && l > 0. then
                              add p (mul d (lim /. l))
                            else q
                        | None -> guess)
    end
  done;
  let adj = Array.make n [] in
  List.iter (fun f ->
    let fa = Array.of_list f and k = List.length f in
    for j = 0 to k - 1 do
      let a = fa.(j) and b = fa.((j + 1) mod k) in
      adj.(a) <- b :: adj.(a);
      adj.(b) <- a :: adj.(b)
    done) m.Mesh.faces;
  let adj = Array.map List.rev adj in
  let moved = ref [] in
  for i = 0 to n - 1 do
    match vn.(i) with
    | [n0; n1] ->
      let e = norm (cross n0 n1) in
      let corner d =
        let cur = ref i and steps = ref 0 and result = ref None in
        while !result = None && !steps < n do
          incr steps;
          let pc = m.Mesh.verts.(!cur) in
          let nxt = ref (-1) in
          List.iter (fun b ->
            if dot (norm (sub m.Mesh.verts.(b) pc)) d
               > 1. -. 1e-9 then nxt := b) adj.(!cur);
          if !nxt < 0 then result := Some (-1)
          else begin
            let nb = vn.(!nxt) in
            if List.length nb <> 2
               || List.exists (fun q -> dot q n0 < 0.9999
                                        && dot q n1 < 0.9999) nb
            then result := Some !nxt
            else cur := !nxt
          end
        done;
        (match !result with Some k when k >= 0 -> Some k
         | _ -> None) in
      (match corner (neg e), corner e with
       | Some ca, Some cb ->
         let pa = m.Mesh.verts.(ca) in
         let ab = sub m.Mesh.verts.(cb) pa in
         let l2 = len2 ab in
         if l2 > 1e-24 then begin
           let s = dot (sub m.Mesh.verts.(i) pa) ab /. l2 in
           let qa = out_verts.(ca) in
           moved := (i, add qa
                       (mul (sub out_verts.(cb) qa) s)) :: !moved
         end
       | _ -> ())
    | _ -> ()
  done;
  List.iter (fun (vi, q) -> out_verts.(vi) <- q) !moved;
  { m with Mesh.verts = out_verts }

let offset_inward (m : Mesh.mesh) t =
  let out = offset_raw m t 0. (-1.) in
  let (lo, hi) = Mesh.bbox out in
  let tol = 1e-6 *. max 1. (len (sub hi lo)) in
  let ok = turned m out tol < 0.02 in
  (Mesh.weld out tol, ok)

let face_planes (m : Mesh.mesh) =
  let planes = ref [] in
  List.iter (fun f ->
    match f with
    | [] -> ()
    | i0 :: _ ->
      let n = Mesh.face_normal m f in
      let w = dot n m.Mesh.verts.(i0) in
      if not (List.exists (fun (pn, pw) ->
                dot pn n > 1. -. 1e-9
                && abs_float (pw -. w) < 1e-7) !planes)
      then planes := (n, w) :: !planes) m.Mesh.faces;
  List.rev !planes

let convex_planes (m : Mesh.mesh) =
  let planes = face_planes m in
  let (lo, hi) = Mesh.bbox m in
  let tol = 1e-7 *. max 1. (len (sub hi lo)) in
  if List.for_all (fun (n, w) ->
        Array.for_all (fun p -> dot n p -. w <= tol) m.Mesh.verts)
       planes
  then Some planes else None

let erode_convex (m : Mesh.mesh) planes t open_top =
  let (lo, hi) = Mesh.bbox m in
  let d = len (sub hi lo) +. t *. 4. +. 1. in
  let center = mul (add lo hi) 0.5 in
  let big = Mesh.make_box 1. 1. 1. in
  let big = { big with Mesh.verts = Array.map (fun p ->
    add center (mul p (d *. 2.))) big.Mesh.verts } in
  let polys = ref (List.map (List.map (fun i -> big.Mesh.verts.(i)))
                     big.Mesh.faces) in
  let tol = 1e-6 *. max 1. (len (sub hi lo)) in
  List.iter (fun (n, w) ->
    if not (open_top && n.z > 0.999
            && abs_float (w -. hi.z) < tol)
       && !polys <> [] then
      polys := clip_convex !polys n (w -. t)) planes;
  let verts = ref [] and nv = ref 0 and faces = ref [] in
  List.iter (fun p ->
    let f = List.map (fun v ->
      verts := v :: !verts; incr nv; !nv - 1) p in
    faces := f :: !faces) !polys;
  Mesh.cleanup { Mesh.verts = Array.of_list (List.rev !verts);
                 faces = List.rev !faces }

let shell (m0 : Mesh.mesh) t open_top =
  (* upstream 1.3.2: no face planes, erode would return box *)
  if m0.Mesh.faces = [] then Some m0
  else
  let m = Mesh.split_warped m0 in
  match convex_planes m with
  | Some planes ->
    let inner = erode_convex m planes t open_top in
    if inner.Mesh.faces = [] then None
    else Some (Csg.boolean m inner Csg.Subtract)
  | None ->
    let (lo, hi) = Mesh.bbox m in
    let diag = len (sub hi lo) in
    let tol = 1e-6 *. max diag 1. in
    let inner = offset_raw m t hi.z
        (if open_top then tol else -1.) in
    if turned m inner tol > 0.02 then None
    else begin
      let below = ref 1e300 in
      let verts = Array.copy inner.Mesh.verts in
      if open_top then
        Array.iteri (fun i p ->
          if hi.z -. p.z < 0.045 *. diag then
            below := min !below (p.z -. tol);
          if abs_float (p.z -. hi.z) < tol
             && verts.(i).z < hi.z +. 0.5 *. t then begin
            verts.(i) <- { verts.(i) with
                           z = hi.z +. t +. 0.1 *. diag };
            below := -1e300
          end) m.Mesh.verts;
      let inner = { inner with Mesh.verts = verts } in
      let (ilo, ihi) = Mesh.bbox inner in
      let inner = Mesh.weld inner
          (1e-6 *. max 1. (len (sub ihi ilo))) in
      let inner = if pierced inner then untangle inner else inner in
      let direct () =
        Mesh.append m
          { inner with Mesh.faces =
              List.map List.rev inner.Mesh.faces } in
      let out =
        if List.length m.Mesh.faces > 3000 then direct ()
        else Csg.boolean m inner Csg.Subtract in
      if no_wall m inner out !below (1e-6 *. diag)
      then None
      else begin
        (* Upstream shell returns the boolean as-is. Local
           merge can leave a consecutive duplicate vertex in a
           merged face (U-shell WT); strip only that. A full
           cleanup welds/thread-edges the whole shell and
           changes the exit face count, so it is only the
           fallback when the result would not close. *)
        let strip f =
          let rec go acc = function
            | [] -> List.rev acc
            | x :: tl ->
              go (match acc with y :: _ when y = x -> acc
                  | _ -> x :: acc) tl in
          match go [] f with
          | x :: _ as g when List.length g > 1
                             && List.nth g (List.length g - 1) = x ->
            List.filteri (fun i _ -> i < List.length g - 1) g
          | g -> g in
        let out = { out with Mesh.faces =
          List.filter (fun f -> List.length f >= 3)
            (List.map strip out.Mesh.faces) } in
        if (Mesh.report out).Mesh.watertight
           || not (Mesh.report m).Mesh.watertight
        then Some out
        else begin
          let cleaned = Mesh.cleanup out in
          Some (if (Mesh.report cleaned).Mesh.watertight
                then cleaned else direct ())
        end
      end
    end

(* ---- upstream ops.rt subsurf / deform / deform_curve,
   mend.rt roughen (render.rt value-noise fbm), ops.rt
   remesh, blend.rt smooth ops. These lived as copies inside
   blender_common; the canonical copies belong here with the
   rest of ops.rt so the caller can wire to them (interface:
   same arguments blender_common's copies take, remesh
   returns upstream's (mesh, warnings) / error string).
   Exit face counts are upstream's: subsurf quads per corner,
   deform n x n triangle grids, remesh surface-net quads. ---- *)

let clampf x lo hi = max lo (min hi x)
let axis_comp p = function 0 -> p.x | 1 -> p.y | _ -> p.z
let put_axis p a x =
  if a = 0 then { p with x } else if a = 1 then { p with y = x }
  else { p with z = x }

(* upstream catmull_clark: edges whose faces meet at more
   than crease degrees (none if 0) stay sharp *)
let catmull_clark (m : Mesh.mesh) crease =
  let nv = Array.length m.Mesh.verts in
  let ct = if crease > 0. then cos (crease *. pi /. 180.) else -2. in
  let list = face_sides m in
  let ekeys = ref [] and efaces = ref [] in
  let i = ref 0 in
  while !i < Array.length list do
    let (a, b, f0) = list.(!i) in
    if !i + 1 < Array.length list
       && (let (a2, b2, _) = list.(!i + 1) in a2 = a && b2 = b)
    then begin
      ekeys := (a, b) :: !ekeys;
      efaces := (f0, (let (_, _, f1) = list.(!i + 1) in f1))
                :: !efaces;
      i := !i + 2
    end else begin
      ekeys := (a, b) :: !ekeys;
      efaces := (f0, -1) :: !efaces;
      incr i
    end
  done;
  let ekeys = Array.of_list (List.rev !ekeys) in
  let efaces = Array.of_list (List.rev !efaces) in
  let faces_arr = Array.of_list m.Mesh.faces in
  let fpts = Array.map (fun f ->
    mul (List.fold_left (fun acc i -> add acc m.Mesh.verts.(i))
           zero f) (1. /. float (List.length f))) faces_arr in
  let epts = Array.mapi (fun e (a, b) ->
    let (f0, f1) = efaces.(e) in
    let pa = m.Mesh.verts.(a) and pb = m.Mesh.verts.(b) in
    if f1 < 0
       || (crease > 0.
           && dot (Mesh.face_normal m faces_arr.(f0))
                (Mesh.face_normal m faces_arr.(f1)) < ct)
    then begin
      efaces.(e) <- (f0, -1);
      mul (add pa pb) 0.5
    end else
      mul (add (add pa pb) (add fpts.(f0) fpts.(f1))) 0.25)
    ekeys in
  let fsum = Array.make nv zero and fcount = Array.make nv 0 in
  List.iteri (fun fi f ->
    List.iter (fun i ->
      fsum.(i) <- add fsum.(i) fpts.(fi);
      fcount.(i) <- fcount.(i) + 1) f) m.Mesh.faces;
  let esum = Array.make nv zero and ecount = Array.make nv 0 in
  let bsum = Array.make nv zero and boundary = Array.make nv 0 in
  Array.iteri (fun e (a, b) ->
    let mid = mul (add m.Mesh.verts.(a) m.Mesh.verts.(b)) 0.5 in
    esum.(a) <- add esum.(a) mid;
    esum.(b) <- add esum.(b) mid;
    ecount.(a) <- ecount.(a) + 1;
    ecount.(b) <- ecount.(b) + 1;
    if snd efaces.(e) < 0 then
      List.iter (fun v ->
        boundary.(v) <- boundary.(v) + 1;
        bsum.(v) <- add bsum.(v) mid) [a; b]) ekeys;
  let verts = ref [] and nv2 = ref 0 in
  let add_vert p = verts := p :: !verts; incr nv2; !nv2 - 1 in
  for i = 0 to nv - 1 do
    let p = m.Mesh.verts.(i) in
    let n = float fcount.(i) and k = boundary.(i) in
    ignore (add_vert
      (if fcount.(i) = 0 || k > 2 || (k > 0 && crease <= 0.)
       then p
       else if k = 2 then add (mul bsum.(i) 0.25) (mul p 0.5)
       else if k = 1 then mul (add bsum.(i) p) 0.5
       else
         let fa = mul fsum.(i) (1. /. n) in
         let r = mul esum.(i) (1. /. float ecount.(i)) in
         mul (add (add fa (mul r 2.)) (mul p (n -. 3.)))
           (1. /. n)))
  done;
  let fbase = !nv2 in
  Array.iter (fun p -> ignore (add_vert p)) fpts;
  let ebase = !nv2 in
  Array.iter (fun p -> ignore (add_vert p)) epts;
  let find_edge a b =
    let key = (min a b, max a b) in
    let lo = ref 0 and hi = ref (Array.length ekeys) in
    while !lo < !hi do
      let mid = (!lo + !hi) / 2 in
      if ekeys.(mid) < key then lo := mid + 1 else hi := mid
    done;
    !lo in
  let faces = ref [] in
  List.iteri (fun fi f ->
    let fa = Array.of_list f in
    let k = Array.length fa in
    for j = 0 to k - 1 do
      let prev = fa.((j + k - 1) mod k) and cur = fa.(j)
      and next = fa.((j + 1) mod k) in
      faces := [cur; ebase + find_edge cur next; fbase + fi;
                ebase + find_edge prev cur] :: !faces
    done) m.Mesh.faces;
  { Mesh.verts = Array.of_list (List.rev !verts);
    faces = List.rev !faces }

let subsurf (m : Mesh.mesh) levels crease =
  let cur = ref m in
  for _ = 1 to levels do cur := catmull_clark !cur crease done;
  !cur

(* upstream deform_grid: every triangle cut into n x n,
   shared vertices welded *)
let deform_grid tv ts n tol =
  let verts = ref [] and nv = ref 0 and faces = ref [] in
  let add_vert p = verts := p :: !verts; incr nv; !nv - 1 in
  let grid a b c i j =
    add a (add (mul (sub b a) (float i /. float n))
               (mul (sub c a) (float j /. float n))) in
  List.iter (fun (ta, tb, tc) ->
    let a = tv.(ta) and b = tv.(tb) and c = tv.(tc) in
    let ids = Array.make ((n + 1) * (n + 1)) (-1) in
    let id i j =
      let k = i * (n + 1) + j in
      if ids.(k) < 0 then ids.(k) <- add_vert (grid a b c i j);
      ids.(k) in
    for i = 0 to n - 1 do
      for j = 0 to n - 1 - i do
        let p = id i j and q = id (i + 1) j and r = id i (j + 1) in
        faces := [p; q; r] :: !faces;
        if j + i + 1 < n then
          faces := [q; id (i + 1) (j + 1); r] :: !faces
      done
    done) ts;
  Mesh.weld { Mesh.verts = Array.of_list (List.rev !verts);
              faces = List.rev !faces } tol

let longest_edge tv ts =
  List.fold_left (fun acc (a, b, c) ->
    max acc (max (len (sub tv.(b) tv.(a)))
               (max (len (sub tv.(c) tv.(b)))
                  (len (sub tv.(a) tv.(c)))))) 0. ts

let deform_steps ntri longest len st =
  let n = ref 1 and longest = ref longest in
  while !n < 16
        && !longest > max (len /. float st) 1e-4 *. 1.15
        && ntri * !n * !n * 4 <= 40000 do
    n := !n * 2;
    longest := !longest *. 0.5
  done;
  !n

(* upstream deform: md 0 bend, 1 twist, 2 taper, 4 lattice *)
let deform (m : Mesh.mesh) md ax ang k steps c8 =
  let (tv, ts) = Mesh.tri_mesh m in
  let (lo, hi) = Mesh.bbox m in
  let sz = sub hi lo in
  let ax = if md = 4 then 2 else ax mod 3 in
  let l0 = axis_comp lo ax and alen = axis_comp sz ax in
  let st = if md = 4 then 6
    else if steps > 0 then max steps 2
    else if md = 2 then 12
    else int_of_float (clampf (ceil (abs_float ang /. 2.)) 16. 64.) in
  let o =
    if md = 4 then begin
      let n = deform_steps (List.length ts) (longest_edge tv ts)
                alen st in
      deform_grid tv ts n (1e-9 *. (len lo +. len hi +. 1.))
    end else begin
      (* Faces are cut across the axis only: slice every
         triangle by the band planes perpendicular to the
         axis, so a long part twisted about a short axis
         does not explode into a grid. *)
      let verts = ref [] and nv = ref 0 and faces = ref [] in
      let add_vert p = verts := p :: !verts; incr nv; !nv - 1 in
      let clip poly plane keep_above =
        let inside p =
          let d = axis_comp p ax -. plane in
          if keep_above then d >= -1e-12 else d <= 1e-12 in
        let cross p q =
          let dp = axis_comp p ax -. plane in
          let dq = axis_comp q ax -. plane in
          let t = if dp = dq then 0. else dp /. (dp -. dq) in
          lerp p q t in
        match poly with
        | [] -> []
        | first :: _ ->
            let out = ref [] in
            let rec go prev = function
              | [] -> ()
              | cur :: rest ->
                  (match inside prev, inside cur with
                   | true, true -> out := cur :: !out
                   | true, false -> out := cross prev cur :: !out
                   | false, true ->
                       out := cur :: cross prev cur :: !out
                   | false, false -> ());
                  go cur rest in
            go first (List.tl poly @ [first]);
            List.rev !out in
      List.iter (fun (ta, tb, tc) ->
        let tri = [tv.(ta); tv.(tb); tv.(tc)] in
        for j = 0 to st - 1 do
          let b0 = l0 +. alen *. float j /. float st in
          let b1 = l0 +. alen *. float (j + 1) /. float st in
          let poly = clip (clip tri b0 true) b1 false in
          match poly with
          | p0 :: rest when List.length rest >= 2 ->
              let i0 = add_vert p0 in
              let rec fan prev = function
                | [] -> ()
                | q :: tl ->
                    let iq = add_vert q in
                    faces := [i0; prev; iq] :: !faces;
                    fan iq tl in
              fan (add_vert (List.hd rest)) (List.tl rest)
          | _ -> ()
        done) ts;
      Mesh.weld { Mesh.verts = Array.of_list (List.rev !verts);
                  faces = List.rev !faces }
        (1e-9 *. (len lo +. len hi +. 1.))
    end in
  let c = lerp lo hi 0.5 in
  let span = max alen 1e-6 in
  let g = ang *. pi /. 180. in
  let ia = (ax + 1) mod 3 and ja = (ax + 2) mod 3
  and bx = if ax = 2 then 0 else 2 in
  let verts = Array.map (fun p ->
    let r = sub p c in
    let u = (axis_comp p ax -. l0) /. span in
    if md = 0 then
      if abs_float g <= 1e-5 then p
      else
        let rad = span /. g in
        let th = axis_comp r ax /. rad
        and q = rad -. axis_comp r bx in
        put_axis
          (put_axis p ax (axis_comp c ax +. q *. sin th))
          bx (axis_comp c bx +. rad -. q *. cos th)
    else if md < 3 then
      let (s, cs, sc) =
        if md = 1 then (sin (g *. (u -. 0.5)),
                        cos (g *. (u -. 0.5)), 1.)
        else (0., 1., max (1. +. clampf k (-0.95) 4. *. u) 0.05) in
      let x = axis_comp r ia and y = axis_comp r ja in
      put_axis
        (put_axis p ia (axis_comp c ia +. (x *. cs -. y *. s) *. sc))
        ja (axis_comp c ja +. (x *. s +. y *. cs) *. sc)
    else
      let h a = clampf (axis_comp r a
                        /. max (axis_comp sz a) 1e-6 +. 0.5) 0. 1. in
      let e a =
        lerp (lerp c8.(a) c8.(a + 1) (h 0))
             (lerp c8.(a + 2) c8.(a + 3) (h 0)) (h 1) in
      lerp (e 0) (e 4) (h 2)) o.Mesh.verts in
  Mesh.orient { o with Mesh.verts = verts }

(* upstream deform_curve *)
let deform_curve (m : Mesh.mesh) path ax steps =
  let cln = ref [] and last = ref zero in
  List.iter (fun q ->
    if !cln = [] || len (sub q !last) > 1e-12 then begin
      cln := q :: !cln; last := q
    end) path;
  let cln = Array.of_list (List.rev !cln) in
  let np = Array.length cln in
  if np < 2 then Error "deform: curve path needs at least 2 points"
  else begin
    let (tv, ts) = Mesh.tri_mesh m in
    let (lo, hi) = Mesh.bbox m in
    let sz = sub hi lo in
    let ax = ax mod 3 in
    let l0 = axis_comp lo ax and alen = axis_comp sz ax in
    let st = if steps > 0 then max steps 2
      else if np < 8 then 8 else if np > 24 then 24 else np in
    let n = deform_steps (List.length ts) (longest_edge tv ts)
              alen st in
    let o = deform_grid tv ts n (1e-9 *. (len sz +. 1.)) in
    let cum = Array.make np 0. in
    for i = 1 to np - 1 do
      cum.(i) <- cum.(i - 1) +. len (sub cln.(i) cln.(i - 1))
    done;
    let total = cum.(np - 1) in
    if total < 1e-6 then Error "deform: curve path has zero length"
    else begin
      let turn v a b =
        let axis = cross a b in
        let s = len axis and c = dot a b in
        if s < 1e-12 then v
        else
          let axis = mul axis (1. /. s) in
          let ang = atan2 s c in
          add (add (mul v (cos ang))
                   (mul (cross axis v) (sin ang)))
            (mul axis (dot axis v *. (1. -. cos ang))) in
      let frames = Array.make np (zero, zero) in
      let t0 = norm (sub cln.(1) cln.(0)) in
      let cur_n = ref (norm (cross t0
        (if abs_float t0.z < 0.9 then v3 0. 0. 1.
         else v3 0. 1. 0.))) in
      let cur_b = ref (norm (cross t0 !cur_n)) in
      frames.(0) <- (!cur_n, !cur_b);
      let prev_t = ref t0 in
      for i = 1 to np - 1 do
        let next_t = norm (sub
          cln.(if i + 1 = np then np - 1 else i + 1)
          cln.(if i + 1 = np then np - 2 else i - 1)) in
        cur_n := turn !cur_n !prev_t next_t;
        cur_b := norm (cross next_t !cur_n);
        prev_t := next_t;
        frames.(i) <- (!cur_n, !cur_b)
      done;
      let c = lerp lo hi 0.5 in
      let span_t = max alen 1e-6 in
      let (b1, b2) = match ax with
        | 0 -> (v3 0. 1. 0., v3 0. 0. 1.)
        | 1 -> (v3 1. 0. 0., v3 0. 0. 1.)
        | _ -> (v3 1. 0. 0., v3 0. 1. 0.) in
      let verts = Array.map (fun p ->
        let rel = sub p c in
        let u = (axis_comp p ax -. l0) /. span_t in
        let lx = dot rel b1 and ly = dot rel b2 in
        let target = clampf u 0. 1. *. total in
        let idx = ref 0 in
        while !idx + 2 < np && cum.(!idx + 1) < target do
          incr idx
        done;
        let seg = max (cum.(!idx + 1) -. cum.(!idx)) 1e-9 in
        let frac = clampf ((target -. cum.(!idx)) /. seg) 0. 1. in
        let pp = lerp cln.(!idx) cln.(!idx + 1) frac in
        let (n0, bb0) = frames.(!idx)
        and (n1, bb1) = frames.(!idx + 1) in
        let nn = norm (lerp n0 n1 frac) in
        let nb = norm (lerp bb0 bb1 frac) in
        add pp (add (mul nn lx) (mul nb ly))) o.Mesh.verts in
      Ok (Mesh.orient { o with Mesh.verts = verts })
    end
  end

(* render.rt hash3 / value_noise / fbm, mend.rt noise/roughen:
   deform("noise") displacement is by*(2*fbm-1) along the
   vertex normal, fbm octaves q = 2.03q + (1.7,9.2,3.1) *)
let hash3 x y z =
  let open Int64 in
  let h = logxor (logxor (mul x 73856093L) (mul y 19349663L))
            (mul z 83492791L) in
  let h = logxor h (shift_right_logical h 33) in
  let h = mul h 0xff51afd7ed558ccdL in
  let h = logxor h (shift_right_logical h 33) in
  let h = mul h 0xc4ceb9fe1a85ec53L in
  let h = logxor h (shift_right_logical h 33) in
  float_of_int (to_int (logand h 0xFFFFFFL)) /. 16777216.

let value_noise p =
  let xi = floor p.x and yi = floor p.y and zi = floor p.z in
  let tx = p.x -. xi and ty = p.y -. yi and tz = p.z -. zi in
  let smooth t = t *. t *. (3. -. 2. *. t) in
  let fx = smooth tx and fy = smooth ty and fz = smooth tz in
  let x = Int64.of_float xi and y = Int64.of_float yi
  and z = Int64.of_float zi in
  let c000 = hash3 x y z in
  let c100 = hash3 (Int64.add x 1L) y z in
  let c010 = hash3 x (Int64.add y 1L) z in
  let c110 = hash3 (Int64.add x 1L) (Int64.add y 1L) z in
  let c001 = hash3 x y (Int64.add z 1L) in
  let c101 = hash3 (Int64.add x 1L) y (Int64.add z 1L) in
  let c011 = hash3 x (Int64.add y 1L) (Int64.add z 1L) in
  let c111 = hash3 (Int64.add x 1L) (Int64.add y 1L)
               (Int64.add z 1L) in
  let k1 = c100 -. c000 and k2 = c010 -. c000
  and k3 = c001 -. c000 in
  let k4 = c110 -. c010 -. k1 and k5 = c011 -. c001 -. k2 in
  let k6 = c101 -. c001 -. k1 in
  let k7 = c111 -. c011 -. c101 +. c001 -. k4 in
  c000 +. k1 *. fx +. k2 *. fy +. k3 *. fz +. k4 *. fx *. fy
  +. k5 *. fy *. fz +. k6 *. fz *. fx +. k7 *. fx *. fy *. fz

let fbm p oct =
  let s = ref 0. and a = ref 0.5 and q = ref p in
  for _ = 1 to oct do
    s := !s +. !a *. value_noise !q;
    q := add (mul !q 2.03) (v3 1.7 9.2 3.1);
    a := !a *. 0.5
  done;
  !s *. (1. /. (1. -. 2. *. !a))

let noise p seed octaves =
  fbm (add p (mul (v3 17.17 31.31 7.77) seed)) octaves

let roughen (m : Mesh.mesh) by scale seed octaves n =
  let (tv, ts) = Mesh.tri_mesh m in
  let (lo, hi) = Mesh.bbox m in
  let o =
    if n > 0 then begin
      let long = longest_edge tv ts in
      let k = ceil (long *. float n
                    /. max (len (sub hi lo)) 1e-300) in
      let most = sqrt (200000. /. float (List.length ts)) in
      deform_grid tv ts
        (int_of_float (clampf k 1. (max most 1.)))
        (len (sub hi lo) *. 1e-9)
    end else m in
  let normals = Array.make (Array.length o.Mesh.verts) zero in
  List.iter (fun f ->
    let d = Mesh.face_normal o f in
    List.iter (fun v -> normals.(v) <- add normals.(v) d) f)
    o.Mesh.faces;
  { o with Mesh.verts = Array.mapi (fun i p ->
      add p (mul (norm normals.(i))
               (by *. (noise (mul p scale) seed octaves
                       *. 2. -. 1.)))) o.Mesh.verts }

(* upstream remesh: surface nets in voxel coordinates, cap
   the longest axis at 128 samples, volume recovery along
   local normals when the sweep was simple and closed *)
let remesh (m : Mesh.mesh) size =
  let (lo, hi) = Mesh.bbox m in
  let span = sub hi lo in
  let diag = len span in
  if not (Float.is_finite size) || size < 0. then
    Error "remesh: voxel_size must be finite and nonnegative"
  else if not (Float.is_finite diag) || diag <= 0.
          || m.Mesh.faces = [] then
    Error "remesh: needs a nonempty part"
  else begin
    let max_comp = max span.x (max span.y span.z) in
    let h = if size = 0. then diag /. 28.
            else max size (max_comp /. 128.) in
    if not (Float.is_finite (1. /. h)) || h > diag then
      Error "remesh: voxel size out of range"
    else begin
      let count d =
        max 1 (int_of_float (floor (d /. h +. 0.499999999))) + 4 in
      let dims = [| count span.x; count span.y; count span.z |] in
      let step = [| 1; dims.(0); dims.(0) * dims.(1) |] in
      let n = step.(2) * dims.(2) in
      let votes = Array.make n 0 and dist = Array.make n 1. in
      let center = add lo (mul span 0.5) in
      let origin = mul
          (sub (Blend.grid_point dims.(0) dims.(1) dims.(2))
             (v3 1. 1. 1.)) 0.5 in
      let shift = add origin (v3 1.13e-8 2.79e-8 3.71e-8) in
      let grid p =
        add (mul (sub (sub p lo) (mul span 0.5)) (1. /. h)) shift in
      let raw_tris = Array.to_list (Blend.tri_list m) in
      let (closed, raw_tris) =
        if (Mesh.report m).Mesh.watertight then (true, raw_tris)
        else cap_openings m raw_tris in
      let tris = Array.of_list
          (List.map (fun (a, b, c) -> (grid a, grid b, grid c))
             raw_tris) in
      let simple = ref true in
      for a = 0 to 2 do
        if not (Blend.voxel_sweep tris dims step a votes dist)
        then simple := false
      done;
      if not (Blend.separate_cells step votes dist) then
        Error "remesh: ambiguous cells, try a smaller voxel_size"
      else begin
        let sampled =
          Array.for_all (fun (_, b, _) ->
            let rec go i =
              if i >= 125 then false
              else begin
                let q = sub
                    (add b (Blend.grid_point (i mod 5)
                              (i / 5 mod 5) (i / 25)))
                    (v3 1.5 1.5 1.5) in
                let sat x = max 0 (int_of_float x) in
                let at = sat q.x + sat q.y * step.(1)
                         + sat q.z * step.(2) in
                (at < Array.length votes && votes.(at) > 1)
                || go (i + 1)
              end in
            go 0) tris in
        let thin = ref (closed && not sampled) in
        let out = Blend.surface_net dims step votes dist 0.2 in
        if out.Mesh.faces = []
           || not (Mesh.report out).Mesh.watertight then
          Error ("remesh: no closed surface at this voxel size, "
                 ^ "try a smaller voxel_size")
        else begin
          let out = { out with Mesh.verts =
            Array.map (fun p -> sub p shift) out.Mesh.verts } in
          let out =
            if !simple && closed then begin
              let target = abs_float (Array.fold_left
                (fun acc (a, b, c) ->
                  acc +. dot (sub a shift)
                           (cross (sub b shift) (sub c shift)))
                0. tris) /. 6. in
              let normals =
                Array.make (Array.length out.Mesh.verts) zero in
              List.iter (fun f ->
                let unit = Mesh.face_normal out f in
                List.iter (fun i ->
                  normals.(i) <- add normals.(i) unit) f)
                out.Mesh.faces;
              let verts = ref out.Mesh.verts in
              let budget = ref 0.45 and iter = ref 0 in
              while !iter < 4 && !budget > 1e-7 do
                let cur = { out with Mesh.verts = !verts } in
                let (vs, ts) = Mesh.tri_mesh cur in
                let volume = Mesh.tri_volume vs ts in
                if !iter = 0 && volume > target *. 2. then
                  thin := true;
                let delta = clampf
                    ((target -. volume) /. Mesh.tri_area vs ts)
                    (-. !budget) !budget in
                if abs_float delta < 1e-7 then budget := 0.
                else begin
                  verts := Array.mapi (fun i p ->
                    add p (mul (norm normals.(i)) delta)) !verts;
                  budget := !budget -. abs_float delta;
                  incr iter
                end
              done;
              { out with Mesh.verts = !verts }
            end else out in
          let warn = ref [] in
          if size > 0. && size < h then
            warn := "remesh: voxel_size is too fine, 1/128 of \
                     the part is used" :: !warn;
          if !thin then
            warn := "remesh: what is thinner than a voxel is \
                     lost or swollen" :: !warn;
          (* P1-4: drop fragment shells + internal cavity
             shells the surface net produced; genus is
             reported in the warning, not hidden *)
          let out = { out with Mesh.verts = Array.map
                  (fun p -> add (mul p h) center) out.Mesh.verts } in
          let (out, cleanup_report) = Implicit.cleanup out in
          if cleanup_report <> "" then
            warn := cleanup_report :: !warn;
          Ok (out, List.rev !warn)
        end
      end
    end
  end

(* blend.rt smooth_add / smooth_cut / smooth_intersect *)
let smooth_add a b k voxel_size = Blend.blend a b 0 k voxel_size
let smooth_cut a b k voxel_size = Blend.blend a b 1 k voxel_size
let smooth_intersect a b k voxel_size =
  Blend.blend a b 2 k voxel_size
