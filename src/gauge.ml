(* gauge.ml — 1:1 counterpart of upstream bob src/gauge.rt (84 lines).
   How far two parts are from each other, as they are and while one
   of them moves. clearance/point_tri_dist copied from upstream
   lang.rt (grid pruning replaced by brute force, same result). *)

open Math

(* How near the segments p to q and r to s come between their ends,
   or a lot. *)
let between p q r s =
  let d = sub q p and e = sub s r and w = sub p r in
  let dd = len2 d and ee = len2 e and de = dot d e in
  let m = dd *. ee -. de *. de in
  let t = (de *. dot e w -. ee *. dot d w) /. m in
  let u = (dd *. dot e w -. de *. dot d w) /. m in
  if m > dd *. ee *. 1e-12 && t > 0. && t < 1. && u > 0. && u < 1.
  then len (sub (add w (mul d t)) (mul e u))
  else 1e300

(* How near the edges of two triangles come between their ends. *)
let rims (a,b,c) (d,e,f) =
  let t = [|a;b;c|] and u = [|d;e;f|] in
  let best = ref 1e300 in
  for i = 0 to 2 do
    for j = 0 to 2 do
      best := min !best
        (between t.(i) t.((i+1) mod 3) u.(j) u.((j+1) mod 3))
    done
  done;
  !best

(* upstream lang.rt point_tri_dist (Ericson closest point) *)
let point_tri_dist p a b c =
  let ab = sub b a and ac = sub c a and ap = sub p a in
  let d1 = dot ab ap and d2 = dot ac ap in
  if d1 <= 0. && d2 <= 0. then len ap
  else begin
    let bp = sub p b in
    let d3 = dot ab bp and d4 = dot ac bp in
    if d3 >= 0. && d4 <= d3 then len bp
    else begin
      let vc = d1 *. d4 -. d3 *. d2 in
      if vc <= 0. && d1 >= 0. && d3 <= 0. then
        len (sub p (add a (mul ab (d1 /. (d1 -. d3)))))
      else begin
        let cp = sub p c in
        let d5 = dot ab cp and d6 = dot ac cp in
        if d6 >= 0. && d5 <= d6 then len cp
        else begin
          let vb = d5 *. d2 -. d1 *. d6 in
          if vb <= 0. && d2 >= 0. && d6 <= 0. then
            len (sub p (add a (mul ac (d2 /. (d2 -. d6)))))
          else begin
            let va = d3 *. d6 -. d5 *. d4 in
            if va <= 0. && d4 -. d3 >= 0. && d5 -. d6 >= 0. then
              len (sub p (add b (mul (sub c b)
                ((d4 -. d3) /. ((d4 -. d3) +. (d5 -. d6))))))
            else begin
              let denom = 1. /. (va +. vb +. vc) in
              len (sub p (add (add a (mul ab (vb *. denom)))
                             (mul ac (vc *. denom))))
            end
          end
        end
      end
    end
  end

let tris_of (vs, ts) =
  List.map (fun (a,b,c) -> (vs.(a), vs.(b), vs.(c))) ts

(* upstream lang.rt clearance: vertex-to-triangle both ways plus
   edge-to-edge rims; cap/enough as upstream. *)
let clearance a b cap enough =
  let best = ref cap in
  let ta = tris_of a and tb = tris_of b in
  let verts (vs, _) = vs in
  (* BVH over triangle bboxes: brute vertex x tri was the
     post_warnings almost-touch cost on <=8-part scenes
     (coat/legs/boots prefix +0.32s wall).  Node-bbox distance
     <= tri-bbox distance, so pruning at >= best is exact:
     same minima, same point_tri_dist calls that can win. *)
  let pass p tq =
    let tq = Array.of_list tq in
    let n = Array.length tq in
    if n > 0 then begin
      let lo = Array.make n zero and hi = Array.make n zero in
      let cen = Array.make n zero in
      Array.iteri (fun i (x, y, z) ->
        lo.(i) <- v3 (min x.x (min y.x z.x))
                      (min x.y (min y.y z.y))
                      (min x.z (min y.z z.z));
        hi.(i) <- v3 (max x.x (max y.x z.x))
                      (max x.y (max y.y z.y))
                      (max x.z (max y.z z.z));
        cen.(i) <- v3 ((x.x +. y.x +. z.x) /. 3.)
                       ((x.y +. y.y +. z.y) /. 3.)
                       ((x.z +. y.z +. z.z) /. 3.)) tq;
      let ord = Array.init n (fun i -> i) in
      (* nodes: (lo, hi, left, right, start, count); count>0 leaf.
         Preallocated: leaves of <=8 => < n/4+1 leaves, < 2x nodes *)
      let nodes = Array.make (n / 2 + 16) (zero, zero, -1, -1, 0, 0) in
      let nnodes = ref 0 in
      let rec build s e =
        let slot = !nnodes in
        incr nnodes;
        let l = ref lo.(ord.(s)) and h = ref hi.(ord.(s)) in
        let cl = ref cen.(ord.(s)) and ch = ref cen.(ord.(s)) in
        for i = s + 1 to e - 1 do
          l := vmin !l lo.(ord.(i)); h := vmax !h hi.(ord.(i));
          cl := vmin !cl cen.(ord.(i));
          ch := vmax !ch cen.(ord.(i))
        done;
        if e - s <= 8 then
          nodes.(slot) <- (!l, !h, -1, -1, s, e - s)
        else begin
          let dx = !ch.x -. !cl.x and dy = !ch.y -. !cl.y
          and dz = !ch.z -. !cl.z in
          let axis = if dx >= dy && dx >= dz then 0
                     else if dy >= dz then 1 else 2 in
          let coord i = match axis with
            | 0 -> cen.(i).x | 1 -> cen.(i).y | _ -> cen.(i).z in
          let sub = Array.sub ord s (e - s) in
          Array.sort (fun i j -> compare (coord i) (coord j)) sub;
          Array.blit sub 0 ord s (e - s);
          let m = (s + e) / 2 in
          let left = build s m in
          let right = build m e in
          nodes.(slot) <- (!l, !h, left, right, 0, 0)
        end;
        slot in
      let root = build 0 n in
      let stack = Array.make 64 0 in
      Array.iter (fun v ->
        let sp = ref 1 in
        stack.(0) <- root;
        while !sp > 0 do
          decr sp;
          let (l, h, left, right, s, cnt) = nodes.(stack.(!sp)) in
          let dx = max 0. (max (l.x -. v.x) (v.x -. h.x))
          and dy = max 0. (max (l.y -. v.y) (v.y -. h.y))
          and dz = max 0. (max (l.z -. v.z) (v.z -. h.z)) in
          if dx*.dx +. dy*.dy +. dz*.dz < !best *. !best then
            if cnt > 0 then
              for i = s to s + cnt - 1 do
                let ti = ord.(i) in
                let (x, y, z) = tq.(ti) in
                let l = lo.(ti) and h = hi.(ti) in
                let dx = max 0. (max (l.x -. v.x) (v.x -. h.x))
                and dy = max 0. (max (l.y -. v.y) (v.y -. h.y))
                and dz = max 0. (max (l.z -. v.z) (v.z -. h.z)) in
                if dx*.dx +. dy*.dy +. dz*.dz < !best *. !best
                then best := min !best (point_tri_dist v x y z)
              done
            else begin
              stack.(!sp) <- left; incr sp;
              stack.(!sp) <- right; incr sp
            end
        done;
        if !best <= enough then raise Exit) (verts p)
    end in
  (try
     pass a tb;
     pass b ta;
     if enough = 0. then begin
       (* rims with tri-bbox prune: segment distance >= bbox
          separation, so >= best cannot win *)
       let bb t =
         let (x, y, z) = t in
         (v3 (min x.x (min y.x z.x)) (min x.y (min y.y z.y))
             (min x.z (min y.z z.z)),
          v3 (max x.x (max y.x z.x)) (max x.y (max y.y z.y))
             (max x.z (max y.z z.z))) in
       let ta = List.map (fun t -> (t, bb t)) ta in
       let tb = List.map (fun t -> (t, bb t)) tb in
       List.iter (fun (t, (al, ah)) ->
         List.iter (fun (u, (bl, bh)) ->
           let dx = max 0. (max (al.x -. bh.x) (bl.x -. ah.x))
           and dy = max 0. (max (al.y -. bh.y) (bl.y -. ah.y))
           and dz = max 0. (max (al.z -. bh.z) (bl.z -. ah.z)) in
           if dx*.dx +. dy*.dy +. dz*.dz < !best *. !best
           then best := min !best (rims t u)) tb) ta
     end
   with Exit -> ());
  !best

(* The least distance between two parts: 0 where they touch, a
   millionth below it where they share room. *)
let gap (a : Mesh.mesh) (b : Mesh.mesh) =
  let (al, ah) = Mesh.bbox a and (bl, bh) = Mesh.bbox b in
  let overlap =
    if Csg.boxes_overlap al ah bl bh 0. then begin
      let both = Csg.boolean a b Csg.Intersect in
      let least = min (len (sub ah al)) (len (sub bh bl)) in
      Mesh.volume both > least *. least *. least *. 1e-12
    end else false in
  if overlap then -1e-6
  else clearance (Mesh.tri_mesh a) (Mesh.tri_mesh b) 1e300 0.

(* The least gap between b and a while [to_] moves the corners of a,
   in [steps] steps up to [end_] and, with [more], that much farther
   both ways; and where it was. First place that is no gap ends it. *)
let gap_on_way (a : Mesh.mesh) (b : Mesh.mesh) end_ steps more to_ =
  let more = if end_ < 0. then -.more else more in
  let best = ref (1e300, 0.) in
  let i = ref 0 in
  let stop = ref false in
  while !i < steps + 3 && not !stop do
    let t =
      if !i = 0 then -.more
      else if !i > steps + 1 then end_ +. more
      else end_ *. float_of_int (!i - 1) /. float_of_int steps in
    let m = { a with Mesh.verts = Array.map (fun p -> to_ p t) a.Mesh.verts } in
    let d = gap m b in
    if d < fst !best then best := (d, t);
    if d <= 0. then stop := true;
    incr i
  done;
  !best
