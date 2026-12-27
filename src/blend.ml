(* blend.ml — counterpart of upstream bob src/blend.rt (256 lines).
   smooth_add, smooth_cut and smooth_intersect: two parts become
   one with a round where they meet. Both are distance fields on
   a grid: how far each sample is from the nearest triangle,
   counted below 0 inside. The polynomial smooth minimum of the
   two (Quilez) is the new part's field, and remesh's Surface
   Net makes the mesh. Each of its points then moves to where
   the planes that the samples around it see meet, as in dual
   contouring, so that edges stay sharp.
   Dependencies copied in below from their upstream homes:
   point_tri_dist (lang.rt), voxel_sweep / separate_cells /
   grid_point / surface_net (ops.rt). *)

open Math

let clamp x lo hi = max lo (min hi x)
let axes = [| v3 1. 0. 0.; v3 0. 1. 0.; v3 0. 0. 1. |]
let comp p = function 0 -> p.x | 1 -> p.y | _ -> p.z
let max_comp p = max p.x (max p.y p.z)
let splat s = v3 s s s

(* lang.rt point_tri_dist *)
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
              len (sub p (add a (add (mul ab (vb *. denom))
                                     (mul ac (vc *. denom)))))
            end
          end
        end
      end
    end
  end

let tri_list (m : Mesh.mesh) =
  let vs, ts = Mesh.tri_mesh m in
  Array.of_list (List.map (fun (a, b, c) -> (vs.(a), vs.(b), vs.(c))) ts)

(* ops.rt voxel_sweep *)
let voxel_sweep tris dims step axis votes dist =
  let simple = ref true in
  let u = (axis + 1) mod 3 and v = (axis + 2) mod 3 in
  let du = step.(u) and dv = step.(v) and dw = step.(axis) in
  let delta = Array.make (Array.length votes) 0 in
  let project p = v3 (comp p u) (comp p v) (comp p axis) in
  Array.iter (fun (a, b, c) ->
    let a = project a and b = project b and c = project c in
    let ab = sub b a and ac = sub c a in
    let det = ab.x *. ac.y -. ab.y *. ac.x in
    if abs_float det >= 1e-15 then begin
      let lo = vmin a (vmin b c) and hi = vmax a (vmax b c) in
      let j = ref (int_of_float (ceil lo.y)) in
      while !j <= int_of_float hi.y do
        let i = ref (int_of_float (ceil lo.x)) in
        while !i <= int_of_float hi.x do
          let x = float !i -. a.x and y = float !j -. a.y in
          let s = (x *. ac.y -. y *. ac.x) /. det in
          let t = (y *. ab.x -. x *. ab.y) /. det in
          if s >= 0. && t >= 0. && s +. t <= 1. then begin
            let w = a.z +. s *. ab.z +. t *. ac.z in
            let k = int_of_float (floor w) in
            let p = !i * du + !j * dv + k * dw in
            let q = p + dw in
            let d = w -. float k in
            if p >= 0 && q < Array.length dist then begin
              dist.(p) <- min dist.(p) d;
              dist.(q) <- min dist.(q) (1. -. d);
              delta.(q) <- delta.(q) + (if det < 0. then 1 else -1)
            end
          end;
          incr i
        done;
        incr j
      done
    end) tris;
  for j = 0 to dims.(v) - 1 do
    for i = 0 to dims.(u) - 1 do
      let p = ref (i * du + j * dv) in
      let winding = ref 0 in
      for k = 0 to dims.(axis) - 1 do
        winding := !winding + delta.(!p);
        if !winding > 1 || !winding < -1 then simple := false;
        if !winding <> 0 && k > 0 && k + 1 < dims.(axis) then
          votes.(!p) <- votes.(!p) + 1;
        p := !p + dw
      done;
      if !winding <> 0 then simple := false
    done
  done;
  !simple

let uniform_cell p step votes =
  let high = p + step.(0) + step.(1) + step.(2) in
  let on = votes.(p) >= 2 in
  List.for_all (fun d ->
    (votes.(p + d) >= 2) = on && (votes.(high - d) >= 2) = on)
    [0; step.(0); step.(1); step.(2)]

(* ops.rt separate_cells *)
let separate_cells step votes dist =
  let n = Array.length votes in
  let end_ = n - step.(0) - step.(1) - step.(2) in
  let rec pass k =
    if k >= 8 then false
    else begin
      let changed = ref false in
      for p = 0 to end_ - 1 do
        if not (uniform_cell p step votes) then begin
          for kk = 0 to 2 do
            let a = p + step.(kk) in
            let b = p + step.((kk + 1) mod 3) in
            let c = a + step.((kk + 1) mod 3) in
            let on = votes.(p) >= 2 in
            if on = (votes.(c) >= 2) && on <> (votes.(a) >= 2)
               && on <> (votes.(b) >= 2) then begin
              let (i, j) = if on then (a, b) else (p, c) in
              votes.(if dist.(i) < dist.(j) then i else j) <- 3;
              changed := true
            end
          done;
          let high = p + step.(0) + step.(1) + step.(2) in
          let cnt = ref 0 and nearest = ref p and best = ref 2. in
          let same = ref true in
          List.iter (fun d ->
            if !same then begin
              let a = p + d and b = high - d in
              if (votes.(a) >= 2) <> (votes.(b) >= 2) then same := false
              else if votes.(a) >= 2 then incr cnt
              else List.iter (fun t ->
                if dist.(t) < !best then (best := dist.(t); nearest := t))
                [a; b]
            end) [0; step.(0); step.(1); step.(2)];
          if !same && (!cnt = 1 || !cnt = 3) then begin
            votes.(!nearest) <- 3;
            changed := true
          end
        end
      done;
      if not !changed then true else pass (k + 1)
    end in
  pass 0

let grid_point x y z = v3 (float x) (float y) (float z)

(* ops.rt surface_net *)
let surface_net dims step votes dist rim : Mesh.mesh =
  let verts = ref [] and nv = ref 0 and faces = ref [] in
  let add_vert p = verts := p :: !verts; incr nv; !nv - 1 in
  let window = step.(2) * 2 in
  let ids = Array.make window 0 in
  let n = Array.length votes in
  let end_ = n - step.(0) - step.(1) - step.(2) in
  for p = 0 to end_ - 1 do
    if not (uniform_cell p step votes) then begin
      let x = p mod dims.(0) in
      let y = p / dims.(0) mod dims.(1) in
      let z = p / step.(2) in
      let sum = ref zero and cnt = ref 0 in
      let id = !nv in
      for edge = 0 to 11 do
        let axis = edge / 4 and corner = edge mod 4 in
        let b = (axis + 1) mod 3 and c = (axis + 2) mod 3 in
        let db = step.(b) and dc = step.(c) in
        let off = [|0; db; dc; db + dc|].(corner) in
        let i = p + off and j = p + off + step.(axis) in
        let inside = votes.(i) >= 2 in
        if inside <> (votes.(j) >= 2) then begin
          let t = clamp (dist.(i) /. (dist.(i) +. dist.(j)))
                    rim (1. -. rim) in
          let pt = ref (mul axes.(axis) t) in
          if corner = 1 || corner = 3 then pt := add !pt axes.(b);
          if corner >= 2 then pt := add !pt axes.(c);
          sum := add !sum !pt;
          incr cnt;
          if corner = 0 then begin
            let idx q = ids.(((q mod window) + window) mod window) in
            let r = idx (p - db - dc) and s = idx (p - dc)
            and t2 = idx (p - db) in
            faces := (if inside then [r; s; id; t2]
                      else [t2; id; s; r]) :: !faces
          end
        end
      done;
      ids.(p mod window) <-
        add_vert (add (grid_point x y z) (mul !sum (1. /. float !cnt)))
    end
  done;
  { Mesh.verts = Array.of_list (List.rev !verts); faces = List.rev !faces }

(* blend.rt *)
let sample p step =
  int_of_float p.x + int_of_float p.y * step.(1)
  + int_of_float p.z * step.(2)

let place i step =
  let z = i / step.(2) in
  let i = i - z * step.(2) in
  let y = i / step.(1) in
  grid_point (i - y * step.(1)) y z

type field = {
  fdist : float array;
  near : int array;
  ts : (v3 * v3 * v3) array;
}

let seen f i s p =
  let d = ref f.fdist.(i) in
  let j = f.near.(i) in
  if j >= 0 && j < Array.length f.ts then begin
    let (a, b, c) = f.ts.(j) in
    let n = cross (sub b a) (sub c a) in
    let over = dot n (sub p a) *. dot n (sub s a) < 0. in
    let below = !d < 0. in
    d := point_tri_dist p a b c;
    if below <> over then d := -. !d
  end;
  !d

let slope f i s =
  let g = ref zero in
  for j = 0 to 2 do
    let e = axes.(j) in
    g := add !g (mul e ((seen f i s (add s (mul e 1e-4))
                         -. f.fdist.(i)) *. 1e4))
  done;
  !g

let field (m : Mesh.mesh) o h dims step dist =
  let n = step.(2) * dims.(2) in
  let m = { m with Mesh.verts =
    Array.map (fun p -> mul (sub p o) (1. /. h)) m.Mesh.verts } in
  let ts = tri_list m in
  let votes = Array.make n 0 and cuts = Array.make n 1. in
  for a = 0 to 2 do ignore (voxel_sweep ts dims step a votes cuts) done;
  let near = Array.make n (-1) in
  let queue = ref [] in
  Array.iteri (fun j (a, b, c) ->
    let ps = [a; b; c; mul (add a (add b c)) (1. /. 3.)] in
    List.iter (fun p -> queue := (sample p step, j) :: !queue) ps) ts;
  while !queue <> [] do
    let more = ref [] in
    List.iter (fun (i, j) ->
      if i >= 0 && i < n then begin
        let (a, b, c) = ts.(j) in
        let d = point_tri_dist (place i step) a b c in
        if d < dist.(i) -. 1e-9 then begin
          dist.(i) <- d;
          near.(i) <- j;
          for k = 0 to 5 do
            let s = step.(k / 2) in
            let q = if k mod 2 = 0 then i + s else i - s in
            if q >= 0 && q < n && near.(q) <> j && dist.(q) > d -. 1.
            then more := (q, j) :: !more
          done
        end
      end) !queue;
    queue := !more
  done;
  for i = 0 to n - 1 do
    if votes.(i) > 1 then dist.(i) <- -. dist.(i)
  done;
  { fdist = dist; near; ts }

let blended op k p q =
  let p = if op = 0 then p else -.p in
  let q = if op = 2 then -.q else q in
  let g = max (k -. abs_float (p -. q)) 0. /. (k *. 2.) in
  let d = min p q -. g *. g *. k in
  let (u, v) = if p < q then (1. -. g, g) else (g, 1. -. g) in
  ((if op = 0 then d else -.d), u, (if op = 1 then -.v else v))

let way_out op k x y s t =
  let (d, u, v) = blended op k (x +. dot s.(0) t) (y +. dot s.(1) t) in
  let g = add (mul s.(0) u) (mul s.(1) v) in
  mul g (-.d /. max (len2 g) 0.01)

(* a joined with b (op 0), without b (1) or where both are (2),
   rounded where they meet by about r, from samples size apart
   (0: by itself). *)
let blend (a : Mesh.mesh) (b : Mesh.mesh) op r size =
  if not (r > 0. && Float.is_finite r && size >= 0.
          && Float.is_finite size)
     || a.Mesh.faces = [] || b.Mesh.faces = []
  then Error "smooth: needs two parts, a radius above 0 and a voxel_size from 0 on"
  else begin
    let (lo, hi) = Mesh.bbox a in
    let (lo, hi) =
      if op = 0 then
        let (bl, bh) = Mesh.bbox b in (vmin lo bl, vmax hi bh)
      else (lo, hi) in
    let far = r *. (if op = 0 then 0.5 else 2.) in
    let long = max_comp (sub hi lo) +. far *. 2. in
    let h = if size > 0. then max size (long /. 128.)
            else clamp (r *. 0.4) (long /. 60.) (long /. 25.) in
    let k = r *. 2. /. h in
    let pad = splat (far +. h *. 2.) in
    let lo = sub lo pad and hi = add hi pad in
    let b =
      if op > 0 then begin
        let p = add lo (splat h) and q = sub hi (splat h) in
        let l = List.init 4 (fun i ->
          ((if i = 1 || i = 2 then q.x else p.x),
           (if i > 1 then q.y else p.y))) in
        Csg.boolean b (Mesh.extrude l p.z q.z) Csg.Intersect
      end else b in
    let count d = int_of_float (ceil (d /. h)) + 3 in
    let s = sub hi lo in
    let dims = [|count s.x; count s.y; count s.z|] in
    let step = [|1; dims.(0); dims.(0) * dims.(1)|] in
    let o = sub lo (mul (v3 0.713 0.727 0.739) h) in
    let n = step.(2) * dims.(2) in
    let fa = field a o h dims step (Array.make n (k +. 2.)) in
    let most = Array.make n (k +. 2.) in
    for i = 0 to n - 1 do
      if not (abs_float fa.fdist.(i) < most.(i)) then most.(i) <- 2.
    done;
    let fb = field b o h dims step most in
    let votes = Array.make n 0 and dist = Array.make n 0. in
    let slopes = Array.make n [|zero; zero; zero|] in
    for i = 0 to n - 1 do
      let x = fa.fdist.(i) and y = fb.fdist.(i) in
      let (d, _, _) = blended op k x y in
      votes.(i) <- (if d < 0. then 3 else 0);
      dist.(i) <- max (abs_float d) 1e-9;
      if abs_float d < 1.3 then begin
        let s = place i step in
        let c = [|slope fa i s; slope fb i s; zero|] in
        for _ = 0 to 1 do
          c.(2) <- add c.(2) (way_out op k x y c c.(2))
        done;
        slopes.(i) <- c
      end
    done;
    let ok = separate_cells step votes dist in
    let out = surface_net dims step votes dist 0.01 in
    let verts = Array.map (fun v ->
      let c = sample v step in
      let from = place c step in
      let p = ref v and pull = ref 0.8 in
      for i = 0 to 95 do
        let x = i land 1 and y = i lsr 1 land 1 and z = i lsr 2 land 1 in
        let idx = c + x + y * step.(1) + z * step.(2) in
        if idx >= 0 && idx < n then begin
          let cc = slopes.(idx) in
          let s = add from (grid_point x y z) in
          p := add !p (mul (way_out op k fa.fdist.(idx) fb.fdist.(idx)
                              cc (sub !p s))
                         (!pull /. (1. +. 4. *. len2 (sub (sub v s) cc.(2)))));
          pull := !pull *. 0.98
        end
      done;
      add o (mul (vmin (vmax !p (add from (splat 0.01)))
                       (add from (splat 0.99))) h)) out.Mesh.verts in
    let out = { out with Mesh.verts = verts } in
    if not ok || out.Mesh.faces = []
       || not (Mesh.report out).Mesh.watertight
    then Error "smooth: nothing is left, or too thin for this voxel_size"
    else Ok out
  end
