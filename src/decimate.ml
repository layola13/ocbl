(* decimate.ml — counterpart of upstream bob src/decimate.rt.
   Mesh simplification by edge collapse, cheapest first, with the
   quadric error of Garland and Heckbert (SIGGRAPH 1997).
   Copied: quadric accumulation (face planes weighted by area, plus
   boundary/sharp edge planes), optimal-point solve by Cramer's rule
   with endpoint preference, link condition, normal-flip guard,
   keep-mode distance limit and volume-loss revert.
   Not yet copied: the spatial-grid triangle-crossing test in fits(). *)

open Math

type quadric = float array (* 11: xx xy xz yy yz zz nxd nyd nzd dd w *)

let qadd q r = for i = 0 to 10 do q.(i) <- q.(i) +. r.(i) done

let qeval q p =
  let b = v3 q.(6) q.(7) q.(8) in
  let g = add (v3 (q.(0)*.p.x +. q.(1)*.p.y +. q.(2)*.p.z)
                  (q.(1)*.p.x +. q.(3)*.p.y +. q.(4)*.p.z)
                  (q.(2)*.p.x +. q.(4)*.p.y +. q.(5)*.p.z)) b in
  (g, max (dot (add g b) p +. q.(9)) 0.)

type work = {
  ps : v3 array;
  from : (int * float) list array;
  (* upstream from: first corner each comes from, nearer end *)
  src : int array;
  qs : quadric array;
  mutable fans : int list array;
  ts : (int * int * int) array;
  lo : v3;
  size : float;
  lim : float;
  keep : bool;
  mutable far : bool;
}

let has (a,b,c) v = a = v || b = v || c = v

let near w u v =
  let fan = ref [] and ring = ref [] in
  let go x =
    List.iter (fun i ->
      let t = w.ts.(i) in
      if has t x && (x = u || not (has t u)) then begin
        fan := i :: !fan;
        let (a,b,c) = t in ring := a :: b :: c :: !ring
      end) w.fans.(x) in
  go u; if v <> u then go v;
  (List.rev !fan, List.sort_uniq compare !ring)

let moved w x u v p = if x = u || x = v then p else w.ps.(x)

let tri_at w i u v p =
  let (a,b,c) = w.ts.(i) in
  (moved w a u v p, moved w b u v p, moved w c u v p)

let normal w i u v p =
  let (a,b,c) = tri_at w i u v p in
  let e = sub b a and f = sub c a in
  let n = cross e f in
  let long = len2 e +. len2 f in
  if len n <= 1e-5 *. long +. 1e-6 *. w.size *. sqrt long
  then zero else norm n

let offer w q p out =
  let e = snd (qeval q (sub p w.lo)) in
  if e +. w.size *. w.size *. q.(10) *. 1e-14 < fst !out then out := (e, p)

let best w u v =
  let a = w.ps.(u) and b = w.ps.(v) in
  let q = Array.copy w.qs.(u) in qadd q w.qs.(v);
  let len2v = len2 (sub b a) in
  let half = lerp a b 0.5 in
  let g = fst (qeval q (sub half w.lo)) in
  let x = v3 q.(0) q.(1) q.(2) and y = v3 q.(1) q.(3) q.(4)
  and z = v3 q.(2) q.(4) q.(5) in
  let yz = cross y z in
  let d = mul (add (add (mul yz g.x) (mul (cross z x) g.y))
                   (mul (cross x y) g.z)) (1. /. dot x yz) in
  let d = if len2 d <= len2v then d else zero in
  let out = ref (1e300, a) in
  offer w q a out; offer w q b out; offer w q (sub half d) out;
  (fst !out +. len2v *. q.(10) *. 1e-8, snd !out)

let fits w u v p fan =
  List.for_all (fun i ->
    let t = w.ts.(i) in
    let a = normal w i (-1) (-1) p in
    has t u && has t v || len2 a = 0. || dot a (normal w i u v p) >= 0.25) fan

let count w u v = let (f,r) = near w u v in (List.length f, List.length r, f)

let collapse w u v c =
  let (cost, p) = best w u v in
  let far = cost > w.lim *. (w.qs.(u).(10) +. w.qs.(v).(10)) in
  if cost <> c || (far && w.keep) then 0
  else begin
    let (fu, lu, _) = count w u u in
    let (fv, lv, _) = count w v v in
    let (f, l, fan) = count w u v in
    let n = fu + fv - f in
    if n = 0 || n > 2 || (n = 2 && lu <> fu + 1 && lv <> fv + 1)
       || f < 3 * n - 1 || lu + lv <> l + n + 2
       || not (fits w u v p fan) then 0
    else begin
      w.far <- w.far || far;
      if len2 (sub p w.ps.(v)) < len2 (sub p w.ps.(u)) then
        w.from.(u) <- w.from.(v);
      (* Retain interpolation for per-vertex UVs and already transformed parts. *)
      let d = sub w.ps.(v) w.ps.(u) in
      let t = if len2 d <= 0. then 0.
        else max 0. (min 1.
               (dot (sub p w.ps.(u)) d /. len2 d)) in
      let blend l k = List.map (fun (i, x) -> (i, x *. k)) l in
      w.from.(u) <- blend w.from.(u) (1. -. t)
                    @ blend w.from.(v) t;
      if len2 (sub p w.ps.(v)) < len2 (sub p w.ps.(u))
      then w.src.(u) <- w.src.(v);
      w.ps.(u) <- p;
      qadd w.qs.(u) w.qs.(v);
      w.fans.(u) <- [];
      List.iter (fun i ->
        let (a,b,c) = w.ts.(i) in
        let t = if has (a,b,c) u && has (a,b,c) v then (v,v,v)
          else ((if a = v then u else a), (if b = v then u else b),
                (if c = v then u else c)) in
        w.ts.(i) <- t;
        w.fans.(u) <- i :: w.fans.(u)) fan;
      n
    end
  end

let hold w v n wt =
  let d = -. dot n (sub w.ps.(v) w.lo) in
  let m = mul n wt in
  qadd w.qs.(v) [| m.x*.n.x; m.x*.n.y; m.x*.n.z; m.y*.n.y; m.y*.n.z;
                   m.z*.n.z; m.x*.d; m.y*.d; m.z*.d; wt*.d*.d;
                   wt *. len2 n |]

let weigh w u =
  let (fan, _) = near w u u in
  List.iter (fun i ->
    let (a,b,c) = w.ts.(i) in
    List.iter (fun x ->
      if x <> u then begin
        let d = sub w.ps.(x) w.ps.(u) in
        let n = normal w i (-1) (-1) d in
        let (p,q,r) = tri_at w i (-1) (-1) d in
        hold w u n (len (cross (sub q p) (sub r p)));
        let sum = ref zero and hard = ref 1e8 in
        List.iter (fun k ->
          if has w.ts.(k) x then begin
            sum := add !sum (normal w k (-1) (-1) d);
            hard := !hard *. 1e-4
          end) fan;
        if len2 !sum < 3.4 then hold w u (cross d n) !hard
      end) [a;b;c]) fan

let index w =
  w.fans <- Array.make (Array.length w.ps) [];
  Array.iteri (fun i (a,b,c) ->
    if a <> b && b <> c && c <> a then begin
      w.fans.(a) <- i :: w.fans.(a);
      w.fans.(b) <- i :: w.fans.(b);
      w.fans.(c) <- i :: w.fans.(c)
    end) w.ts

let alive w =
  Array.fold_left (fun acc (a,b,c) ->
    if a <> b && b <> c && c <> a then acc + 1 else acc) 0 w.ts

let run w goal =
  index w;
  for i = 0 to Array.length w.ps - 1 do weigh w i done;
  let left = ref (alive w) and start = ref 0 in
  while !left > goal && !left <> !start do
    start := !left;
    let es = ref [] in
    for u = 0 to Array.length w.ps - 1 do
      let (_, ring) = near w u u in
      List.iter (fun x ->
        if x > u then es := (fst (best w u x), u, x) :: !es) ring
    done;
    let es = List.sort (fun (a,_,_) (b,_,_) -> compare a b) !es in
    let n = ref 0 in
    List.iter (fun (c,u,v) ->
      if !left > goal && not (!left < !start && !n > List.length es / 4)
      then begin left := !left - collapse w u v c; incr n end) es;
    index w
  done;
  !left > goal

(* decimate m ratio faces: (mesh, stuck, lost, from, src).
   NaN ratio and faces: keep mode, half, shape must stay. *)
let decimate (m : Mesh.mesh) ratio faces =
  let keep = Float.is_nan ratio && Float.is_nan faces in
  let ratio = if Float.is_nan ratio then 0.5 else ratio in
  let (lo, hi) = Mesh.bbox m in
  let size = len (sub hi lo) in
  if not (ratio > 0. && ratio <= 1.
          && (Float.is_nan faces || (faces >= 0. && Float.is_finite faces))
          && size > 0. && Float.is_finite size)
  then failwith "decimate: needs a part and 0 < ratio <= 1 or faces=N";
  let (ps, ts) = Mesh.tri_mesh m in
  let goal =
    if Float.is_nan faces
    then int_of_float (Float.round (max ratio 0.05 *. float (List.length ts)))
    else int_of_float faces in
  let goal = max goal 4 in
  let w = { ps = Array.copy ps;
            from = Array.init (Array.length ps) (fun i -> [(i, 1.)]);
            src = Array.init (Array.length ps) (fun i -> i);
            qs = Array.init (Array.length ps) (fun _ -> Array.make 11 0.);
            fans = [||];
            ts = Array.of_list ts;
            lo; size;
            lim = size *. size *. (if keep then 1e-5 else 1e-4);
            keep; far = false } in
  let n = Array.length w.ts in
  let stuck = ref (n > goal && run w goal) in
  let lost = ref false in
  let from = ref w.from and src = ref w.src in
  let out =
    if alive w < n then begin
      let faces' = ref [] in
      Array.iter (fun (a,b,c) ->
        if a <> b && b <> c && c <> a then faces' := [a;b;c] :: !faces') w.ts;
      let m' = { Mesh.verts = w.ps; faces = List.rev !faces' } in
      (* drop unused verts, remap from *)
      let used = Array.make (Array.length w.ps) false in
      List.iter (List.iter (fun i -> used.(i) <- true)) m'.faces;
      let remap = Array.make (Array.length w.ps) (-1) in
      let verts = ref [] and fr = ref [] and sr = ref [] and nv = ref 0 in
      Array.iteri (fun i p ->
        if used.(i) then begin
          remap.(i) <- !nv; incr nv;
          verts := p :: !verts; fr := w.from.(i) :: !fr;
          sr := w.src.(i) :: !sr
        end) w.ps;
      from := Array.of_list (List.rev !fr);
      src := Array.of_list (List.rev !sr);
      let m' = { Mesh.verts = Array.of_list (List.rev !verts);
                 faces = List.map (List.map (fun i -> remap.(i))) m'.faces } in
      lost := w.far
        || (abs_float (Mesh.volume m' -. Mesh.volume m)
            > 0.05 *. abs_float (Mesh.volume m)
            && (Mesh.report m).Mesh.watertight);
      if !lost && keep then begin
        stuck := true; lost := false;
        from := Array.init (Array.length m.verts) (fun i -> [(i, 1.)]);
        src := Array.init (Array.length m.verts) (fun i -> i);
        m
      end else m'
    end else m in
  (out, !stuck, !lost, !from, !src)
