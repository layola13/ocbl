(* mesh.ml — counterpart of upstream bob src/mesh.rt (2610 lines).
   Copied so far, following upstream: Mesh {verts; faces} polygon
   mesh, make_box, revolve (make_cyl/make_cone), make_sphere,
   make_icosphere, sweep/tube/skin/thicken(sheet)/loft_z/loft,
   tri_volume,
   tri_area, report (boundary/nonmanifold/watertight/genus/shells
   by edge pairing + Euler characteristic), extent/bbox, weld. *)

open Math

type mesh = { verts : v3 array; faces : int list list }

let empty = { verts = [||]; faces = [] }

let of_lists verts faces =
  { verts = Array.of_list verts; faces }

(* Flat face index/offset arrays (the eval-kernel input shape),
   cached by physical identity of the faces list: join() of
   tens of thousands of instances registers the flat form it
   already computed while gathering, and report / twice /
   splits / open_at then share it instead of re-walking the
   face lists per check.  Faces lists are immutable, so the
   cache cannot go stale; ephemeron keys let dead meshes go. *)
module FlatCache = Ephemeron.K1.Make (struct
  type t = int list list
  let equal = ( == )
  (* Hashtbl.hash deep-traverses the whole face list (100k+
     faces on joined meshes) on every lookup; identity-equal
     keys only need a cheap stable bucket: head face + second *)
  let hash = function
    | [] -> 0
    | f :: rest ->
        Hashtbl.hash f
        lxor (match rest with g :: _ -> Hashtbl.hash g * 31 | [] -> 0)
end)
let flat_cache : (int array * int array) FlatCache.t =
  FlatCache.create 64
let register_flat faces flat = FlatCache.replace flat_cache faces flat
(* face count without walking a 100k+ face list when the flat
   form is already registered (join/report/checks path) *)
let face_count m =
  match FlatCache.find_opt flat_cache m.faces with
  | Some (_, foff) -> Array.length foff - 1
  | None -> List.length m.faces
let flat_faces m =
  match FlatCache.find_opt flat_cache m.faces with
  | Some flat -> flat
  | None ->
      let nf = List.length m.faces in
      let foff = Array.make (nf + 1) 0 in
      let total = ref 0 and fi = ref 0 in
      List.iter (fun f ->
        foff.(!fi) <- !total;
        total := !total + List.length f;
        incr fi) m.faces;
      foff.(nf) <- !total;
      let fidx = Array.make !total 0 in
      let at = ref 0 in
      List.iter (fun f ->
        List.iter (fun i -> fidx.(!at) <- i; incr at) f) m.faces;
      let flat = (fidx, foff) in
      if nf >= 256 then register_flat m.faces flat;
      flat

(* Flat exit: materialise faces list once from corner/offset
   arrays and register the flat form (nf >= 256, as
   flat_faces) so downstream checks reuse it instead of
   re-walking the lists.  fo may be longer than nf+1 and fc
   may have spare capacity past pos; registered arrays are
   exact slices. *)
let mesh_of_flat_arr verts fc fo nf pos =
  let faces = ref [] in
  for fi = nf - 1 downto 0 do
    let face = ref [] in
    for j = fo.(fi + 1) - 1 downto fo.(fi) do
      face := fc.(j) :: !face
    done;
    faces := !face :: !faces
  done;
  let faces = !faces in
  if nf >= 256 then
    register_flat faces
      ((if Array.length fc = pos then fc else Array.sub fc 0 pos),
       (if Array.length fo = nf + 1 then fo
        else Array.sub fo 0 (nf + 1)));
  { verts; faces }

(* Bucket chains keyed by exact int cell triple, flat entry
   arrays instead of Hashtbl tuple keys + cons lists.
   Entries are prepended, so an exact cell's entries scan in
   reverse insertion order, as the list form did; other
   cells sharing a bucket are filtered by the caller (or,
   in weld_up, scanned on purpose, upstream-style). *)
type cell_grid = {
  cg_head : int array; cg_mask : int;
  cg_kx : int array; cg_ky : int array; cg_kz : int array;
  cg_id : int array; cg_next : int array; mutable cg_n : int;
}
(* cap_mult 2 where bucket collisions are part of the
   semantics (weld_up, upstream); 1 where exact-cell
   filtering makes collisions invisible (weld/fix) *)
let cell_grid_create_cap n cap_mult =
  let cap = ref 64 in
  while !cap < n * cap_mult do cap := !cap * 2 done;
  let ecap = max 1 n in
  { cg_head = Array.make !cap (-1); cg_mask = !cap - 1;
    cg_kx = Array.make ecap 0; cg_ky = Array.make ecap 0;
    cg_kz = Array.make ecap 0; cg_id = Array.make ecap 0;
    cg_next = Array.make ecap (-1); cg_n = 0 }
let cell_grid_create n = cell_grid_create_cap n 1
(* upstream PGrid::hash constants in native int: only the
   low mask bits are read (see csg.ml pgrid_hash), identical
   buckets, no boxed Int64 *)
let cell_grid_hash g kx ky kz =
  let h = kx * 0x1E3779B97F4A7C15 in
  let h = h lxor (ky * 0x02B2AE3D27D4EB4F) in
  let h = h lxor (kz * 0x165667B19E3779F9) in
  let h = h lxor (h lsr 29) in
  h land g.cg_mask
let cell_grid_insert g kx ky kz id =
  let e = g.cg_n in
  let at = cell_grid_hash g kx ky kz in
  g.cg_kx.(e) <- kx; g.cg_ky.(e) <- ky; g.cg_kz.(e) <- kz;
  g.cg_id.(e) <- id;
  g.cg_next.(e) <- g.cg_head.(at);
  g.cg_head.(at) <- e;
  g.cg_n <- e + 1

(* faces_stats cache: report_faces+twice+bbox shared by
   checks/post_warnings/scene report.  Keyed by mesh identity
   with vertex-record samples validated, since Rig.bend
   mutates verts in place (replacing the records). *)
module StatsCache = Ephemeron.K1.Make (struct
  type t = mesh
  let equal = ( == )
  (* cheap bucket (see FlatCache): verts length + head face,
     never a deep hash over verts/faces *)
  let hash (m : mesh) =
    (Array.length m.verts) * 1000003
    lxor (match m.faces with f :: _ -> Hashtbl.hash f | [] -> 0)
end)
let stats_cache :
  (v3 * v3 * v3 * float array * int array) StatsCache.t =
  StatsCache.create 64
let stats m =
  let nv = Array.length m.verts in
  let sample i = if nv = 0 then zero else m.verts.(i) in
  let s0 = sample 0 and s1 = sample (nv / 2)
  and s2 = sample (max 0 (nv - 1)) in
  match StatsCache.find_opt stats_cache m with
  | Some (a, b, c, out_f, out_i)
    when a == s0 && b == s1 && c == s2 -> (out_f, out_i)
  | _ ->
      let (fidx, foff) = flat_faces m in
      let out_f = Array.make 9 0. and out_i = Array.make 8 0 in
      Eval_kernel.faces_stats m.verts fidx foff out_f out_i;
      if Array.length foff >= 257 then
        StatsCache.replace stats_cache m (s0, s1, s2, out_f, out_i);
      (out_f, out_i)

let bbox m =
  (* reuse the faces_stats bbox when already cached (checks /
     scene_parts ask bbox right after report on joined meshes
     with 100k+ verts); never trigger a stats computation *)
  let nv = Array.length m.verts in
  let sample i = if nv = 0 then zero else m.verts.(i) in
  match StatsCache.find_opt stats_cache m with
  | Some (a, b, c, out_f, _)
    when a == sample 0 && b == sample (nv / 2)
         && c == sample (max 0 (nv - 1)) ->
      (v3 out_f.(1) out_f.(2) out_f.(3),
       v3 out_f.(4) out_f.(5) out_f.(6))
  | _ ->
      let out = Array.make 6 0. in
      Eval_kernel.bbox m.verts out;
      (v3 out.(0) out.(1) out.(2), v3 out.(3) out.(4) out.(5))

(* upstream face_normal: Newell's method, normalized *)
let face_normal m f =
  let a = Array.of_list f in
  let k = Array.length a in
  let n = ref zero in
  for i = 0 to k - 1 do
    let p = m.verts.(a.(i)) and q = m.verts.(a.((i + 1) mod k)) in
    n := { x = !n.x +. (p.y -. q.y) *. (p.z +. q.z);
           y = !n.y +. (p.z -. q.z) *. (p.x +. q.x);
           z = !n.z +. (p.x -. q.x) *. (p.y +. q.y) }
  done;
  norm !n

(* upstream convexity_in: (convex, has collinear vertices) *)
let convexity_in m f n =
  let a = Array.of_list f in
  let k = Array.length a in
  if k < 2 then (true, k = 1)
  else begin
    let collinear = ref false in
    let b = ref m.verts.(a.(1)) in
    let e2 = ref (sub !b m.verts.(a.(0))) in
    let l2 = ref (len !e2) in
    let result = ref (true, false) in
    let i = ref 0 in
    while !i < k && fst !result do
      let e1 = !e2 and l1 = !l2 in
      let c = m.verts.(a.((!i + 2) mod k)) in
      e2 := sub c !b;
      l2 := len !e2;
      b := c;
      let cr = dot (cross e1 !e2) n in
      let scale = l1 *. !l2 in
      if cr < -.1e-9 *. scale then result := (false, !collinear)
      else begin
        if cr <= 1e-9 *. scale then collinear := true;
        incr i
      end
    done;
    if fst !result then (true, !collinear) else !result
  end

let convexity m f = convexity_in m f (face_normal m f)

(* upstream bends / quad_split: warped_quad of quad f, or flat
   (3) for one convex and planar with no corner on a side *)
let flat_split = 3

let bends a b n l = dot (cross a b) n <= 1e-9 *. l

let quad_split m f =
  (* scalar form of the same arithmetic: report() runs this
     over every quad of joined meshes with 100k+ faces *)
  match f with
  | [i0; i1; i2; i3] ->
    let p0 = m.verts.(i0) and p1 = m.verts.(i1)
    and p2 = m.verts.(i2) and p3 = m.verts.(i3) in
    let nx = ((p0.y -. p1.y) *. (p0.z +. p1.z)
              +. (p1.y -. p2.y) *. (p1.z +. p2.z))
             +. (p2.y -. p3.y) *. (p2.z +. p3.z)
             +. (p3.y -. p0.y) *. (p3.z +. p0.z)
    and ny = ((p0.z -. p1.z) *. (p0.x +. p1.x)
              +. (p1.z -. p2.z) *. (p1.x +. p2.x))
             +. (p2.z -. p3.z) *. (p2.x +. p3.x)
             +. (p3.z -. p0.z) *. (p3.x +. p0.x)
    and nz = ((p0.x -. p1.x) *. (p0.y +. p1.y)
              +. (p1.x -. p2.x) *. (p1.y +. p2.y))
             +. (p2.x -. p3.x) *. (p2.y +. p3.y)
             +. (p3.x -. p0.x) *. (p3.y +. p0.y) in
    let nl = sqrt (nx*.nx +. ny*.ny +. nz*.nz) in
    let (nx, ny, nz) =
      if nl < 1e-300 then (0., 0., 0.)
      else let inv = 1. /. nl in (nx*.inv, ny*.inv, nz*.inv) in
    let e0x = p1.x-.p0.x and e0y = p1.y-.p0.y and e0z = p1.z-.p0.z
    and e1x = p2.x-.p1.x and e1y = p2.y-.p1.y and e1z = p2.z-.p1.z
    and e2x = p3.x-.p2.x and e2y = p3.y-.p2.y and e2z = p3.z-.p2.z
    and e3x = p0.x-.p3.x and e3y = p0.y-.p3.y and e3z = p0.z-.p3.z in
    let l0 = sqrt (e0x*.e0x +. e0y*.e0y +. e0z*.e0z)
    and l1 = sqrt (e1x*.e1x +. e1y*.e1y +. e1z*.e1z)
    and l2 = sqrt (e2x*.e2x +. e2y*.e2y +. e2z*.e2z)
    and l3 = sqrt (e3x*.e3x +. e3y*.e3y +. e3z*.e3z) in
    let bends ax ay az bx by bz l =
      (ay*.bz -. az*.by) *. nx +. (az*.bx -. ax*.bz) *. ny
      +. (ax*.by -. ay*.bx) *. nz <= 1e-9 *. l in
    if bends e0x e0y e0z e1x e1y e1z (l0 *. l1)
       || bends e1x e1y e1z e2x e2y e2z (l1 *. l2)
       || bends e2x e2y e2z e3x e3y e3z (l2 *. l3)
       || bends e3x e3y e3z e0x e0y e0z (l3 *. l0)
    then 0
    else begin
      let d02x = p2.x-.p0.x and d02y = p2.y-.p0.y
      and d02z = p2.z-.p0.z
      and d13x = p3.x-.p1.x and d13y = p3.y-.p1.y
      and d13z = p3.z-.p1.z in
      let e = sqrt (d02x*.d02x +. d02y*.d02y +. d02z*.d02z)
              +. sqrt (d13x*.d13x +. d13y*.d13y +. d13z*.d13z) in
      let cx = d02y *. (p3.z-.p0.z) -. d02z *. (p3.y-.p0.y)
      and cy = d02z *. (p3.x-.p0.x) -. d02x *. (p3.z-.p0.z)
      and cz = d02x *. (p3.y-.p0.y) -. d02y *. (p3.x-.p0.x) in
      if abs_float (e0x*.cx +. e0y*.cy +. e0z*.cz)
         <= 1e-6 *. e *. e *. e
      then flat_split
      else if d13x*.d13x +. d13y*.d13y +. d13z*.d13z
              < d02x*.d02x +. d02y*.d02y +. d02z*.d02z
      then 2 else 1
    end
  | _ -> 0

(* upstream quad_halves: two triangles of quad f split from
   corner w - 1 *)
let quad_halves f w =
  let a = Array.of_list f in
  let s = w - 1 in
  let c j = a.((s + j) mod 4) in
  ((c 0, c 1, c 2), (c 0, c 2, c 3))

let diag_key f w =
  let a = Array.of_list f in
  let x = a.(w - 1) and y = a.(w + 1) in
  if x < y then (x, y) else (y, x)

(* upstream splits: each face's quad_split, 0 for non-quads.
   A warped quad takes its other diagonal where the one it
   would take is already a diagonal of another face (a convex
   face's fan, or an earlier warped quad), so that edge does
   not carry four triangles. *)
(* Membership by hash set, not upstream's sorted Vec + binary
   search / linear seen: same answers, but the old List.mem over
   the fan diagonals was quadratic in face count (tree_real's
   150k-face grass parts). Keys pack into one int; the hash
   mixes high bits down, since the packed low word alone
   clusters badly in OCaml's default int hash. *)
module IntTbl = Hashtbl.Make (struct
  type t = int
  let equal = ( = )
  let hash k = (k * 0x2545F491) lsr 23
end)
let splits m =
  let faces = Array.of_list m.faces in
  let nf = Array.length faces in
  let ws =
    if nf >= 256 then begin
      (* batch quad_split in the eval kernel *)
      let (fidx, foff) = flat_faces m in
      let ws = Array.make nf 0 in
      Eval_kernel.quad_splits m.verts fidx foff ws;
      ws
    end else
      Array.init nf (fun i ->
        let f = faces.(i) in
        if List.length f = 4 then quad_split m f else 0) in
  let key_of f w =
    let x, y = diag_key f w in (x lsl 32) lor y in
  let counts = IntTbl.create 1024 in
  let any = ref false in
  for i = 0 to nf - 1 do
    let w = ws.(i) in
    if w = 1 || w = 2 then begin
      any := true;
      let k = key_of faces.(i) w in
      IntTbl.replace counts k
        (1 + (try IntTbl.find counts k with Not_found -> 0))
    end
  done;
  if !any then begin
    (* the fans' diagonals *)
    let fan = IntTbl.create 1024 in
    for i = 0 to nf - 1 do
      let f = faces.(i) in
      if ws.(i) = flat_split
         || (List.length f > 4 && convexity m f = (true, false))
      then begin
        let a = Array.of_list f in
        for j = 2 to Array.length a - 2 do
          IntTbl.replace fan
            ((min a.(0) a.(j) lsl 32) lor max a.(0) a.(j)) ()
        done
      end
    done;
    let seen = IntTbl.create 64 in
    for i = 0 to nf - 1 do
      let w = ws.(i) in
      if w = 1 || w = 2 then begin
        let k = key_of faces.(i) w in
        if IntTbl.mem fan k || IntTbl.mem seen k
        then ws.(i) <- (if w = 1 then 2 else 1)
        else if (try IntTbl.find counts k with Not_found -> 0) >= 2
        then IntTbl.replace seen k ()
      end
    done
  end;
  ws

(* upstream split_warped: warped quads become the two triangles
   tri_mesh makes; other faces keep their order after them *)
let split_warped m =
  let ws = splits m in
  let faces = Array.of_list m.faces in
  let kept = ref [] and tris = ref [] in
  for i = Array.length faces - 1 downto 0 do
    let w = ws.(i) in
    if w = 1 || w = 2 then begin
      let (a, b, c), (d, e, f) = quad_halves faces.(i) w in
      tris := [a; b; c] :: [d; e; f] :: !tris
    end else kept := faces.(i) :: !kept
  done;
  { m with faces = !kept @ !tris }

(* upstream point_in_tri *)
let point_in_tri p a b c n =
  let left u v = dot (cross (sub v u) (sub p u)) n >= 0. in
  left c a && left a b && left b c

(* upstream clip_ears (tol = 0 path; the upstream grid lookup
   for many corners is an optimization, brute-force scan here
   picks a blocker the same way for re-marking purposes).
   Clips ears of outline ps around normal n until three
   corners are left or none is an ear; returns those left,
   triangles (corner indices) consed onto out. *)
let clip_ears ps n least out =
  let k = Array.length ps in
  let prev = Array.init k (fun i -> (i + k - 1) mod k) in
  let next = Array.init k (fun i -> (i + 1) mod k) in
  let todo = Array.make k true in
  let blocked = Array.make k (-1) in
  let left = ref k in
  (* upstream Ears::found bookkeeping: corners blocked by i *)
  let waiting = Array.make k [] in
  (* todo as a min-heap (upstream Ears bitset): pick is the
     lowest marked corner, as the old linear scan gave *)
  let heap = ref (Array.make (max 16 k) 0) and hn = ref 0 in
  let push i =
    if !hn = Array.length !heap then begin
      let bigger = Array.make (!hn * 2) 0 in
      Array.blit !heap 0 bigger 0 !hn; heap := bigger
    end;
    let at = ref !hn in incr hn;
    while !at > 0 && (!heap).((!at - 1) / 2) > i do
      (!heap).(!at) <- (!heap).((!at - 1) / 2);
      at := (!at - 1) / 2
    done;
    (!heap).(!at) <- i in
  for i = 0 to k - 1 do push i done;
  let mark i = if not todo.(i) then (todo.(i) <- true; push i) in
  let pick () =
    let r = ref None in
    while !r = None && !hn > 0 do
      let top = (!heap).(0) in
      decr hn;
      if !hn > 0 then begin
        let v = (!heap).(!hn) and at = ref 0 in
        let go = ref true in
        while !go do
          let l = !at * 2 + 1 in
          if l >= !hn then go := false
          else begin
            let c = if l + 1 < !hn && (!heap).(l + 1) < (!heap).(l)
                    then l + 1 else l in
            if (!heap).(c) < v then begin
              (!heap).(!at) <- (!heap).(c); at := c
            end else go := false
          end
        done;
        (!heap).(!at) <- v
      end;
      if todo.(top) then (todo.(top) <- false; r := Some top)
    done;
    !r in
  (* extent / pad, as upstream *)
  let lo_n = ref 1e300 and hi_n = ref (-.1e300) in
  Array.iter (fun p ->
    let d = dot p n in
    lo_n := min !lo_n d; hi_n := max !hi_n d) ps;
  let blo = ref ps.(0) and bhi = ref ps.(0) in
  Array.iter (fun p -> blo := vmin !blo p; bhi := vmax !bhi p) ps;
  let size = vmax (sub !bhi !blo) (v3 1e-9 1e-9 1e-9) in
  let pad = 1e-6 *. (size.x +. size.y +. size.z)
            +. (!hi_n -. !lo_n) /. len n in
  while !left > 3 do
    match pick () with
    | None -> left := 3 (* break: no ear; rest() below *)
    | Some ib ->
      let ia = prev.(ib) and ic = next.(ib) in
      let a = ps.(ia) and b = ps.(ib) and c = ps.(ic) in
      let area = dot (cross (sub b a)
                       (sub c (if least > 0. then b else a))) n in
      let q = ref ib in
      if area > least then begin
        let wide = area > 1e-6 *. len n
                   *. max (len2 (sub a b))
                        (max (len2 (sub b c)) (len2 (sub c a))) in
        let lo = vmin (vmin a b) c and hi = vmax (vmax a b) c in
        let lo = sub lo (v3 pad pad pad)
        and hi = add hi (v3 pad pad pad) in
        let holds i =
          let p = ps.(i) in
          (not wide
           || (p.x >= lo.x && p.y >= lo.y && p.z >= lo.z
               && p.x <= hi.x && p.y <= hi.y && p.z <= hi.z))
          && next.(i) >= 0
          && p <> a && p <> b && p <> c
          && point_in_tri p a b c n in
        q := blocked.(ib);
        if !q < 0 || not (holds !q) then begin
          q := -1;
          let i = ref next.(ic) in
          while !i <> ia && !q < 0 do
            if holds !i then q := !i;
            i := next.(!i)
          done
        end
      end;
      if !q < 0 then out := (ia, ib, ic) :: !out;
      (* Ears::found *)
      blocked.(ib) <- !q;
      if !q = ib then ()
      else if !q >= 0 then waiting.(!q) <- ib :: waiting.(!q)
      else begin
        next.(ia) <- ic;
        prev.(ic) <- ia;
        next.(ib) <- -1;
        decr left;
        mark ia; mark ic;
        List.iter (fun j ->
          if blocked.(j) = ib && next.(j) >= 0 then mark j)
          waiting.(ib)
      end
  done;
  (* rest: corners left, in order *)
  let rest = ref [] in
  for i = k - 1 downto 0 do
    if next.(i) >= 0 then rest := i :: !rest
  done;
  !rest

(* upstream ear_clip *)
let ear_clip_gen round m f out =
  let a = Array.of_list f in
  let ps = Array.map (fun i ->
    let p = m.verts.(i) in
    if round then
      let f32 x = Int32.float_of_bits (Int32.bits_of_float x) in
      v3 (f32 p.x) (f32 p.y) (f32 p.z)
    else p) a in
  let local = ref [] in
  let r = clip_ears ps (face_normal m f) 1e-14 local in
  (* any corners left past three have no ear: they become a fan *)
  let ra = Array.of_list r in
  for j = 1 to Array.length ra - 2 do
    local := (ra.(0), ra.(j), ra.(j + 1)) :: !local
  done;
  List.iter (fun (x, y, z) ->
    out := (a.(x), a.(y), a.(z)) :: !out) (List.rev !local)
let ear_clip m f out = ear_clip_gen false m f out

(* upstream tri_mesh (triangulate, stl = false): convex faces
   fan from corner 0; convex faces with collinear (T-junction)
   vertices fan from an added centroid so no triangle is
   degenerate; warped/flat quads take their split diagonal;
   concave faces ear-clip. *)
let triangulate ?(lean = false) m =
  let ws = splits m in
  let extra = ref [] in
  let nv = ref (Array.length m.verts) in
  let out = ref [] in
  List.iteri (fun fi f ->
    let w = ws.(fi) in
    let k = List.length f in
    if k < 3 then ()
    else if k = 3 then
      (match f with [a; b; c] -> out := (a, b, c) :: !out | _ -> ())
    else if w = 1 || w = 2 || w = flat_split then begin
      let (t1, t2) = quad_halves f (if w = flat_split then 1 else w) in
      out := t1 :: !out;
      out := t2 :: !out
    end else begin
      let n = face_normal m f in
      let (convex, collinear) = convexity_in m f n in
      if convex && lean then begin
        let a = Array.of_list f in
        let rec halve i j =
          let k = (i + j) / 2 in
          if k > i then begin
            out := (a.(i), a.(k), a.(j)) :: !out;
            halve k j;
            halve i k
          end in
        halve 0 (k - 1)
      end else if convex && not collinear then begin
        let a = Array.of_list f in
        for i = 1 to k - 2 do
          out := (a.(0), a.(i), a.(i + 1)) :: !out
        done
      end else if convex then begin
        let c = List.fold_left (fun acc i -> add acc m.verts.(i))
                  zero f in
        let c = mul c (1. /. float k) in
        extra := c :: !extra;
        let ci = !nv in
        incr nv;
        let a = Array.of_list f in
        for i = 0 to k - 1 do
          out := (ci, a.(i), a.((i + 1) mod k)) :: !out
        done
      end else
        ear_clip m f out
    end) m.faces;
  (* verts: originals first, centroids appended in face order *)
  let verts = Array.make !nv zero in
  Array.blit m.verts 0 verts 0 (Array.length m.verts);
  let at = ref (Array.length m.verts) in
  List.iter (fun c -> verts.(!at) <- c; incr at) (List.rev !extra);
  (verts, List.rev !out)

let tri_mesh m = triangulate m

(* upstream triangulate(stl=true): ears judged at float32
   precision, so a cap triangle never winds the wrong way
   once the STL rounds its corners *)
let tri_mesh_stl m =
  let ws = splits m in
  let out = ref [] in
  List.iteri (fun fi f ->
    let w = ws.(fi) in
    let k = List.length f in
    if k < 3 then ()
    else if k = 3 then
      (match f with [a; b; c] -> out := (a, b, c) :: !out | _ -> ())
    else if w = 1 || w = 2 then begin
      let (t1, t2) = quad_halves f w in
      out := t1 :: !out;
      out := t2 :: !out
    end else
      ear_clip_gen true m f out) m.faces;
  (m.verts, List.rev !out)

let tri_volume vs ts =
  (* upstream 1.3.2: tetrahedra about a vertex of the mesh,
     cross of two local edges; world coords can dwarf solid *)
  let o = if Array.length vs > 0 then vs.(0) else zero in
  List.fold_left (fun acc (a, b, c) ->
    acc +. dot (sub vs.(a) o)
      (cross (sub vs.(b) vs.(a)) (sub vs.(c) vs.(a)))) 0. ts /. 6.

let tri_area vs ts =
  List.fold_left (fun acc (a, b, c) ->
    acc +. len (cross (sub vs.(b) vs.(a)) (sub vs.(c) vs.(a))) *. 0.5) 0. ts

let volume m = let vs, ts = tri_mesh m in tri_volume vs ts
let area m = let vs, ts = tri_mesh m in tri_area vs ts

let orient m =
  if volume m < 0. then { m with faces = List.map List.rev m.faces } else m

(* upstream make_box: 8 corners, 6 quads, same winding *)
let make_box sx sy sz =
  let hx = sx *. 0.5 and hy = sy *. 0.5 and hz = sz *. 0.5 in
  let verts = Array.init 8 (fun i ->
    v3 (if i land 1 <> 0 then hx else -.hx)
       (if i land 2 <> 0 then hy else -.hy)
       (if i land 4 <> 0 then hz else -.hz)) in
  { verts;
    faces = [ [0;2;3;1]; [4;5;7;6]; [0;1;5;4];
              [2;6;7;3]; [0;4;6;2]; [1;3;7;5] ] }

(* upstream revolve: profile (r,z) bottom to top around Z,
   r=0 poles, closed profile = ring, caps otherwise, orient *)
let revolve profile segs phase =
  let prof = Array.of_list profile in
  let n0 = Array.length prof in
  if n0 < 2 || segs < 3 then empty
  else begin
    let closed = n0 > 3 && prof.(0) = prof.(n0 - 1) in
    let n = if closed then n0 - 1 else n0 in
    let verts = ref [] and nv = ref 0 in
    let add_vert p = verts := p :: !verts; incr nv; !nv - 1 in
    let ring_start = Array.make n 0 in
    for i = 0 to n - 1 do
      let r, z = prof.(i) in
      if abs_float r < 1e-12 then
        ring_start.(i) <- -(add_vert (v3 0. 0. z)) - 1
      else begin
        ring_start.(i) <- !nv;
        for j = 0 to segs - 1 do
          let a = phase +. 2. *. pi *. float j /. float segs in
          ignore (add_vert (v3 (r *. cos a) (r *. sin a) z))
        done
      end
    done;
    let faces = ref [] in
    let i = ref 0 in
    while !i + 1 < n || (closed && !i < n) do
      let a = ring_start.(!i) and b = ring_start.((!i + 1) mod n) in
      for j = 0 to segs - 1 do
        let jn = (j + 1) mod segs in
        if a < 0 && b < 0 then ()
        else if a < 0 then
          faces := [ -a - 1; b + jn; b + j ] :: !faces
        else if b < 0 then
          faces := [ a + j; a + jn; -b - 1 ] :: !faces
        else
          faces := [ a + j; a + jn; b + jn; b + j ] :: !faces
      done;
      incr i
    done;
    if ring_start.(0) >= 0 && not closed then begin
      let f = ref [] in
      for j = segs - 1 downto 0 do f := (ring_start.(0) + j) :: !f done;
      faces := List.rev !f :: !faces
    end;
    if ring_start.(n - 1) >= 0 && not closed then begin
      let f = ref [] in
      for j = 0 to segs - 1 do f := (ring_start.(n - 1) + j) :: !f done;
      faces := List.rev !f :: !faces
    end;
    orient { verts = Array.of_list (List.rev !verts);
             faces = List.rev !faces }
  end

let make_cyl r h segs = revolve [ (r, -.h *. 0.5); (r, h *. 0.5) ] segs 0.
(* mesh.rt make_thread: shaft 0..h, rings+1 rings of segs
   points, radius trapezoid over pitch, faded at both ends,
   quads split on the shorter diagonal, flat caps *)
let make_thread r0 r1 pitch h segs rings =
  let clamp x = max 0. (min 1. x) in
  let verts = Array.init ((rings + 1) * segs) (fun idx ->
    let i = idx / segs and j = idx mod segs in
    let z = float i /. float rings *. h in
    let fade = clamp (min z (h -. z) /. (pitch *. 0.35)) in
    let f = float j /. float segs in
    let a = 2. *. Float.pi *. f in
    let ph0 = z /. pitch -. f in
    let ph = ph0 -. floor ph0 in
    let w = clamp (min (ph -. 0.12) (0.88 -. ph) /. 0.32) in
    let r = r0 +. (r1 -. r0) *. w *. fade in
    v3 (r *. cos a) (r *. sin a) z) in
  let faces = ref [] in
  for i = 0 to rings - 1 do
    for j = 0 to segs - 1 do
      let a = i * segs and b = (i + 1) * segs in
      let k = (j + 1) mod segs in
      let q = [| a + j; a + k; b + k; b + j |] in
      let d02 = len2 (sub verts.(q.(0)) verts.(q.(2))) in
      let d13 = len2 (sub verts.(q.(1)) verts.(q.(3))) in
      let s = if d02 <= d13 then 0 else 1 in
      faces := [q.(s); q.(s+1); q.(s+2)]
               :: [q.(s); q.(s+2); q.((s+3) mod 4)] :: !faces
    done
  done;
  let top = rings * segs in
  let lo = List.init segs (fun j -> segs - 1 - j) in
  let hi = List.init segs (fun j -> top + j) in
  { verts; faces = List.rev !faces @ [lo; hi] }
let make_cone r0 r1 h segs =
  revolve [ (r0, -.h *. 0.5); (r1, h *. 0.5) ] segs 0.

let translate m d =
  { m with verts =
      Eval_kernel.transform m.verts 0 [| d.x; d.y; d.z |] }

let append a b =
  let off = Array.length a.verts in
  let faces = ref [] in
  List.iter (fun f -> faces := f :: !faces) a.faces;
  List.iter (fun f ->
    faces := List.map (fun i -> i + off) f :: !faces) b.faces;
  { verts = Array.append a.verts b.verts;
    faces = List.rev !faces }

(* One-pass append of many meshes: the fold of append copies the
   accumulated verts and face spine per part (quadratic).  Same
   verts/faces order and indices as the fold; flat form built
   alongside and registered for downstream checks. *)
let append_many parts =
  let nv = ref 0 and nf = ref 0 and nc = ref 0 in
  List.iter (fun m ->
    nv := !nv + Array.length m.verts;
    List.iter (fun f ->
      incr nf; nc := !nc + List.length f) m.faces) parts;
  let verts = Array.make !nv zero in
  let faces = ref [] in
  (* flat form filled directly into arrays: the list form
     consed one cell per corner plus two reversals *)
  let fidx = Array.make !nc 0 and foff = Array.make (!nf + 1) 0 in
  let fi = ref 0 and ci = ref 0 and off = ref 0 in
  List.iter (fun m ->
    Array.blit m.verts 0 verts !off (Array.length m.verts);
    List.iter (fun f ->
      let f' = if !off = 0 then f
               else List.map (fun i -> i + !off) f in
      faces := f' :: !faces;
      foff.(!fi) <- !ci; incr fi;
      List.iter (fun i -> fidx.(!ci) <- i; incr ci) f') m.faces;
    off := !off + Array.length m.verts) parts;
  foff.(!nf) <- !ci;
  let faces = List.rev !faces in
  if !nf >= 256 then register_flat faces (fidx, foff);
  { verts; faces }

(* upstream weld: merge verts within eps (spatial hash),
   drop degenerate faces *)
let weld m eps =
  let cell = if eps > 0. then eps else 1e-7 in
  let n = Array.length m.verts in
  let grid = cell_grid_create n in
  let verts = Array.make (max 1 n) zero and nv = ref 0 in
  let remap = Array.make n 0 in
  let eps2 = eps *. eps in
  for i = 0 to n - 1 do
    let p = m.verts.(i) in
    let kx = int_of_float (floor (p.x /. cell))
    and ky = int_of_float (floor (p.y /. cell))
    and kz = int_of_float (floor (p.z /. cell)) in
    let found = ref (-1) in
    for dx = -1 to 1 do for dy = -1 to 1 do for dz = -1 to 1 do
      if !found < 0 then begin
        let cx = kx + dx and cy = ky + dy and cz = kz + dz in
        let e = ref grid.cg_head.(cell_grid_hash grid cx cy cz) in
        while !e >= 0 && !found < 0 do
          if grid.cg_kx.(!e) = cx && grid.cg_ky.(!e) = cy
             && grid.cg_kz.(!e) = cz then begin
            let id = grid.cg_id.(!e) in
            let q = verts.(id) in
            let ddx = p.x -. q.x and ddy = p.y -. q.y
            and ddz = p.z -. q.z in
            if ddx *. ddx +. ddy *. ddy +. ddz *. ddz <= eps2
            then found := id
          end;
          e := grid.cg_next.(!e)
        done
      end
    done done done;
    if !found >= 0 then remap.(i) <- !found
    else begin
      let id = !nv in incr nv; verts.(id) <- p;
      cell_grid_insert grid kx ky kz id;
      remap.(i) <- id
    end
  done;
  (* faces flat: dedup consecutive, drop a trailing repeat
     of the first corner once, drop degenerates; order kept *)
  let fidx, foff = flat_faces m in
  let nf = Array.length foff - 1 in
  let out = Array.make foff.(nf) 0 in
  let out_fo = Array.make (nf + 1) 0 in
  let pos = ref 0 and nf_out = ref 0 in
  for fi = 0 to nf - 1 do
    let start = !pos and last = ref (-1) in
    for j = foff.(fi) to foff.(fi + 1) - 1 do
      let r = remap.(fidx.(j)) in
      if r <> !last then begin
        out.(!pos) <- r; incr pos; last := r
      end
    done;
    if !pos - start >= 3 && out.(!pos - 1) = out.(start)
    then decr pos;
    if !pos - start >= 3 then begin
      out_fo.(!nf_out) <- start; incr nf_out
    end else pos := start
  done;
  out_fo.(!nf_out) <- !pos;
  mesh_of_flat_arr (Array.sub verts 0 !nv) out out_fo !nf_out !pos

(* upstream split_nonmanifold: a vertex where shells only
   touch (pinch point / shared edge) is duplicated per
   face fan, so each shell is manifold on its own *)
let split_nonmanifold (m : mesh) =
  let faces = Array.of_list m.faces in
  let nf = Array.length faces in
  if nf = 0 then m
  else begin
    let edges = Hashtbl.create 1024 in
    Array.iteri (fun fi f ->
      let a = Array.of_list f in
      let n = Array.length a in
      for i = 0 to n - 1 do
        let u = a.(i) and v = a.((i + 1) mod n) in
        let k = if u < v then (u, v) else (v, u) in
        let old = match Hashtbl.find_opt edges k with
          | Some l -> l | None -> [] in
        Hashtbl.replace edges k (fi :: old)
      done) faces;
    (* corner ids: face fi, corner ci -> new vertex *)
    let corner_id = Array.make nf [||] in
    let ids = Hashtbl.create 1024 in
    let verts = ref [] and nv = ref 0 in
    let vid v fan =
      match Hashtbl.find_opt ids (v, fan) with
      | Some i -> i
      | None ->
        let i = !nv in incr nv;
        Hashtbl.replace ids (v, fan) i;
        verts := m.verts.(v) :: !verts; i in
    (* incident corners per vertex *)
    let incident = Array.make (Array.length m.verts) [] in
    Array.iteri (fun fi f ->
      corner_id.(fi) <- Array.make (List.length f) (-1);
      List.iteri (fun ci v ->
        if v >= 0 && v < Array.length incident then
          incident.(v) <- (fi, ci) :: incident.(v)) f) faces;
    Array.iteri (fun v corners ->
      (* union corners of faces sharing an edge at v that
         has exactly two faces *)
      let parent = Hashtbl.create 16 in
      let rec find x =
        match Hashtbl.find_opt parent x with
        | None -> x
        | Some p -> let r = find p in
                    Hashtbl.replace parent x r; r in
      List.iter (fun (fi, _) ->
        let a = Array.of_list faces.(fi) in
        let n = Array.length a in
        for i = 0 to n - 1 do
          if a.(i) = v then begin
            List.iter (fun u ->
              let k = if u < v then (u, v) else (v, u) in
              match Hashtbl.find_opt edges k with
              | Some [f1; f2] ->
                let (r1, r2) = (find f1, find f2) in
                if r1 <> r2 then Hashtbl.replace parent r1 r2
              | _ -> ())
              [a.((i + 1) mod n); a.((i + n - 1) mod n)]
          end
        done) corners;
      List.iter (fun (fi, ci) ->
        corner_id.(fi).(ci) <- vid v (find fi)) corners)
      incident;
    let faces =
      List.mapi (fun fi f ->
        List.mapi (fun ci v ->
          if corner_id.(fi).(ci) >= 0 then corner_id.(fi).(ci)
          else vid v fi) f) m.faces in
    { verts = Array.of_list (List.rev !verts); faces }
  end

type report = {
  verts : int; faces : int; tris : int;
  boundary : int; nonmanifold : int; watertight : bool;
  volume : float; area : float; genus : int; shells : int;
}

(* upstream report: edge pairing counts, Euler genus *)
(* upstream sort_keys: radix sort of packed edge keys *)
let sort_keys a = Eval_kernel.sort_keys a

(* Triangulation as flat index array, cached per mesh:
   report, Export.shade and GLB total_tris share one
   triangulation instead of rebuilding tri tuple lists. *)
module TriCache = Ephemeron.K1.Make (struct
  type t = mesh
  let equal = ( == )
  (* cheap bucket (see FlatCache): verts length + head face,
     never a deep hash over verts/faces *)
  let hash (m : mesh) =
    (Array.length m.verts) * 1000003
    lxor (match m.faces with f :: _ -> Hashtbl.hash f | [] -> 0)
end)
let tri_cache :
  (v3 * v3 * v3 * v3 array * int array) TriCache.t =
  TriCache.create 64
let rec tri_idx (m : mesh) =
  let nv = Array.length m.verts in
  let sample i = if nv = 0 then zero else m.verts.(i) in
  let s0 = sample 0 and s1 = sample (nv / 2)
  and s2 = sample (max 0 (nv - 1)) in
  match TriCache.find_opt tri_cache m with
  | Some (a, b, c, vs, tidx)
    when a == s0 && b == s1 && c == s2 -> (vs, tidx)
  | _ ->
      let (vs, tidx) = tri_idx_uncached m in
      if Array.length tidx >= 768 then
        TriCache.replace tri_cache m (s0, s1, s2, vs, tidx);
      (vs, tidx)
and tri_idx_uncached (m : mesh) =
  (* Direct tidx fill in tri_mesh order (hence float
     accumulation order unchanged), no intermediate tri tuple
     list: report runs over joined meshes with 100k+ faces.
     Faces needing ear_clip / centroid fans fall back to the
     tri_mesh list path, exactly as before. *)
  let ws = splits m in
  let (fidx, foff) = flat_faces m in
  let nf = Array.length foff - 1 in
  let faces_arr = lazy (Array.of_list m.faces) in
  let ntris = ref 0 and fallback = ref false in
  for fi = 0 to nf - 1 do
    let k = foff.(fi + 1) - foff.(fi) in
    if k < 3 then ()
    else if k = 3 then incr ntris
    else if ws.(fi) = 1 || ws.(fi) = 2 || ws.(fi) = flat_split
    then ntris := !ntris + 2
    else begin
      let f = (Lazy.force faces_arr).(fi) in
      let n = face_normal m f in
      let (convex, collinear) = convexity_in m f n in
      if convex && not collinear then ntris := !ntris + k - 2
      else fallback := true
    end
  done;
  let (vs, tidx) =
    if !fallback then begin
      let vs, ts = tri_mesh m in
      let tidx = Array.make (3 * List.length ts) 0 in
      let at = ref 0 in
      List.iter (fun (a, b, c) ->
        tidx.(!at) <- a; tidx.(!at + 1) <- b; tidx.(!at + 2) <- c;
        at := !at + 3) ts;
      (vs, tidx)
    end else begin
      let tidx = Array.make (3 * !ntris) 0 in
      let at = ref 0 in
      let push a b c =
        tidx.(!at) <- a; tidx.(!at + 1) <- b; tidx.(!at + 2) <- c;
        at := !at + 3 in
      for fi = 0 to nf - 1 do
        let s = foff.(fi) in
        let k = foff.(fi + 1) - s in
        if k < 3 then ()
        else if k = 3 then
          push fidx.(s) fidx.(s + 1) fidx.(s + 2)
        else if ws.(fi) = 1 || ws.(fi) = 2
                || ws.(fi) = flat_split then begin
          let w = if ws.(fi) = flat_split then 1 else ws.(fi) in
          let c j = fidx.(s + (w - 1 + j) mod 4) in
          push (c 0) (c 1) (c 2);
          push (c 0) (c 2) (c 3)
        end else
          for i = 1 to k - 2 do
            push fidx.(s) fidx.(s + i) fidx.(s + i + 1)
          done
      done;
      (m.verts, tidx)
    end in
  (vs, tidx)

let rec report (m : mesh) =
  let nf0 = face_count m in
  if nf0 >= 256 then begin
    let (out_f, out_i) = stats m in
    if out_i.(7) <> 0 then begin
      let tris = out_i.(0) and boundary = out_i.(1)
      and nonman = out_i.(2) and n_edges = out_i.(3)
      and shells = out_i.(4) and nv = out_i.(5) in
      let chi = nv - n_edges + tris in
      { verts = Array.length m.verts; faces = nf0;
        tris; boundary; nonmanifold = nonman;
        watertight = boundary = 0 && nonman = 0 && tris > 0;
        volume = out_f.(7); area = out_f.(8);
        genus = (2 * shells - chi) / 2; shells }
    end else report_slow m
  end else report_slow m
and report_slow (m : mesh) =
  let (vs, tidx) = tri_idx m in
  let ntris = Array.length tidx / 3 in
  let nf = face_count m in
  let out_f = Array.make 2 0. and out_i = Array.make 5 0 in
  Eval_kernel.report_tris vs tidx out_f out_i;
  let boundary = out_i.(0) and nonman = out_i.(1)
  and n_edges = out_i.(2) and shells = out_i.(3)
  and nv = out_i.(4) in
  let chi = nv - n_edges + ntris in
  { verts = Array.length m.verts; faces = nf;
    tris = ntris; boundary;
    nonmanifold = nonman;
    watertight = boundary = 0 && nonman = 0 && ntris > 0;
    volume = out_f.(0); area = out_f.(1);
    genus = (2 * shells - chi) / 2; shells }

(* upstream fix_tjunctions/thread_edges: insert every vertex
   lying on the interior of a face edge into that edge *)
let fix_tjunctions (m : mesh) eps =
  let vs = m.verts in
  let n = Array.length vs in
  let lo, hi = bbox m in
  let diag = len (sub hi lo) in
  (* cell ~ diag/sqrt(n): diag/16 put thousands of verts in
     each cell of a 220k bust and every edge scanned them
     (cleanup 20s); fine cells keep candidates per edge ~O(1) *)
  let divisions =
    max 16. (min 512. (sqrt (float_of_int (max 1 n)))) in
  let cell = max eps (diag /. divisions) in
  let grid = cell_grid_create n in
  for i = 0 to n - 1 do
    let p = vs.(i) in
    cell_grid_insert grid
      (int_of_float (floor ((p.x -. lo.x) /. cell)))
      (int_of_float (floor ((p.y -. lo.y) /. cell)))
      (int_of_float (floor ((p.z -. lo.z) /. cell))) i
  done;
  (* flat rebuild: hits per directed edge in flat buffers,
     scanned in the old cell/list order; ties in t keep the
     reversed-collection order of the old stable sort *)
  let fidx, foff = flat_faces m in
  let nf = Array.length foff - 1 in
  let out = ref (Array.make (max 16 foff.(nf)) 0) and pos = ref 0 in
  let push v =
    if !pos = Array.length !out then begin
      let nb = Array.make (2 * !pos) 0 in
      Array.blit !out 0 nb 0 !pos; out := nb
    end;
    !out.(!pos) <- v; incr pos in
  let out_fo = Array.make (nf + 1) 0 in
  let ht = ref (Array.make 16 0.) and hv = ref (Array.make 16 0)
  and hn = ref 0 in
  for fi = 0 to nf - 1 do
    out_fo.(fi) <- !pos;
    let s = foff.(fi) and e = foff.(fi + 1) in
    for j = s to e - 1 do
      let a = fidx.(j) in
      let b = fidx.(if j + 1 < e then j + 1 else s) in
      push a;
      let pa = vs.(a) and pb = vs.(b) in
      let dx = pb.x -. pa.x and dy = pb.y -. pa.y
      and dz = pb.z -. pa.z in
      let l2 = dx *. dx +. dy *. dy +. dz *. dz in
      if l2 >= 1e-300 then begin
        hn := 0;
        let kx0 = int_of_float
          (floor ((min pa.x pb.x -. eps -. lo.x) /. cell)) in
        let ky0 = int_of_float
          (floor ((min pa.y pb.y -. eps -. lo.y) /. cell)) in
        let kz0 = int_of_float
          (floor ((min pa.z pb.z -. eps -. lo.z) /. cell)) in
        let kx1 = int_of_float
          (floor ((max pa.x pb.x +. eps -. lo.x) /. cell)) in
        let ky1 = int_of_float
          (floor ((max pa.y pb.y +. eps -. lo.y) /. cell)) in
        let kz1 = int_of_float
          (floor ((max pa.z pb.z +. eps -. lo.z) /. cell)) in
        let scan_cell kx ky kz =
          let en = ref grid.cg_head.(cell_grid_hash grid kx ky kz) in
          while !en >= 0 do
            if grid.cg_kx.(!en) = kx && grid.cg_ky.(!en) = ky
               && grid.cg_kz.(!en) = kz then begin
              let i = grid.cg_id.(!en) in
              if i <> a && i <> b then begin
                let p = vs.(i) in
                let t = ((p.x -. pa.x) *. dx +. (p.y -. pa.y) *. dy
                         +. (p.z -. pa.z) *. dz) /. l2 in
                if t > 1e-9 && t < 1. -. 1e-9 then begin
                  let qx = p.x -. (pa.x +. dx *. t) in
                  let qy = p.y -. (pa.y +. dy *. t) in
                  let qz = p.z -. (pa.z +. dz *. t) in
                  if qx *. qx +. qy *. qy +. qz *. qz
                     <= eps *. eps then begin
                    if !hn = Array.length !ht then begin
                      let nb = Array.make (2 * !hn) 0. in
                      Array.blit !ht 0 nb 0 !hn; ht := nb;
                      let nb = Array.make (2 * !hn) 0 in
                      Array.blit !hv 0 nb 0 !hn; hv := nb
                    end;
                    !ht.(!hn) <- t; !hv.(!hn) <- i; incr hn
                  end
                end
              end
            end;
            en := grid.cg_next.(!en)
          done in
        let ncells = (kx1 - kx0 + 1) * (ky1 - ky0 + 1)
                     * (kz1 - kz0 + 1) in
        if ncells <= 16384 then begin
          for kx = kx0 to kx1 do
          for ky = ky0 to ky1 do
          for kz = kz0 to kz1 do scan_cell kx ky kz done done done
        end else begin
          (* long edge: walk the segment, not its bbox volume *)
          let seen = Hashtbl.create 1024 in
          let steps = max 1 (int_of_float
            (ceil (sqrt l2 /. (cell *. 0.5)))) in
          for si = 0 to steps do
            let t = float_of_int si /. float_of_int steps in
            let cx = int_of_float (floor
              ((pa.x +. dx *. t -. lo.x) /. cell))
            and cy = int_of_float (floor
              ((pa.y +. dy *. t -. lo.y) /. cell))
            and cz = int_of_float (floor
              ((pa.z +. dz *. t -. lo.z) /. cell)) in
            for ox = -1 to 1 do for oy = -1 to 1 do
            for oz = -1 to 1 do
              let key = (cx + ox, cy + oy, cz + oz) in
              if not (Hashtbl.mem seen key) then begin
                Hashtbl.add seen key ();
                scan_cell (cx + ox) (cy + oy) (cz + oz)
              end
            done done done
          done
        end;
        if !hn = 1 then push !hv.(0)
        else if !hn > 1 then begin
          let idx = Array.init !hn (fun i -> i) in
          Array.stable_sort (fun i j ->
            let cmp = compare !ht.(i) !ht.(j) in
            if cmp <> 0 then cmp else compare j i) idx;
          for t = 0 to !hn - 1 do push !hv.(idx.(t)) done
        end
      end
    done
  done;
  out_fo.(nf) <- !pos;
  mesh_of_flat_arr vs !out out_fo nf !pos

(* upstream cleanup: weld then fix_tjunctions, eps=1e-7*diag *)
let cleanup m =
  let lo, hi = bbox m in
  let diag = len (sub hi lo) in
  if diag <= 0. then m
  else
    let eps = 1e-7 *. diag in
    fix_tjunctions (weld m eps) eps

(* extrude 2D profile (x,y) z0..z1; caps fan around centroid *)
let extrude pts z0 z1 =
  let n = List.length pts in
  if n < 3 then empty
  else begin
    let cx = List.fold_left (fun a (x,_) -> a+.x) 0. pts /. float n in
    let cy = List.fold_left (fun a (_,y) -> a+.y) 0. pts /. float n in
    let verts = ref [] and nv = ref 0 in
    let addv v = verts := v :: !verts; incr nv; !nv - 1 in
    let bot = List.map (fun (x,y) -> addv (v3 x y z0)) pts in
    let top = List.map (fun (x,y) -> addv (v3 x y z1)) pts in
    ignore (cx, cy);
    let ba = Array.of_list bot and ta = Array.of_list top in
    let faces = ref [List.rev bot; top] in
    for i = 0 to n - 1 do
      let j = (i + 1) mod n in
      faces := [ba.(i); ba.(j); ta.(j); ta.(i)] :: !faces
    done;
    let m = { verts = Array.of_list (List.rev !verts); faces = !faces } in
    orient m
  end

(* upstream mesh.rt make_torus: direct (segs, rings) grid,
   vertex/face order matters to boolean fragment merging *)
let make_torus big small segs rings =
  let verts = Array.init (segs * rings) (fun k ->
    let i = k / rings and j = k mod rings in
    let u = 2. *. Float.pi *. float i /. float segs in
    let v = 2. *. Float.pi *. float j /. float rings in
    let rr = big +. small *. cos v in
    v3 (rr *. cos u) (rr *. sin u) (small *. sin v)) in
  let faces = ref [] in
  for i = segs - 1 downto 0 do
    for j = rings - 1 downto 0 do
      let a = i * rings + j in
      let b = ((i + 1) mod segs) * rings + j in
      let c = ((i + 1) mod segs) * rings + ((j + 1) mod rings) in
      let d = i * rings + ((j + 1) mod rings) in
      faces := [a; b; c; d] :: !faces
    done
  done;
  orient { verts; faces = !faces }

let make_pipe ro ri h segs =
  revolve [(ri, -.h/.2.); (ro, -.h/.2.); (ro, h/.2.); (ri, h/.2.);
           (ri, -.h/.2.)] segs 0.

let make_polygon n r h =
  let pts = List.init n (fun i ->
    let t = 2. *. Float.pi *. float i /. float n in
    (r *. cos t, r *. sin t)) in
  extrude pts (-.h/.2.) (h/.2.)

(* ---- upstream mesh.rt generators: make_sphere, make_icosphere,
   circle/spread/turn, sweep (parallel transport / up / top /
   cap / scale spread / twist / closed), tube, skin, thicken
   (sheet), loft_ring/align_ring/loft_z, loft.  Copied from
   bob-upstream/src/mesh.rt (+ math.rt perp/deg/norm, lang.rt
   primitive wiring noted below); only the representation
   changes (lists/arrays for Vec, int for u32/usize).

   Wiring for blender_common (lang.rt primitive/loft_prim/
   sheet_prim are the reference; mesh fns return [empty] where
   upstream returns an empty Mesh and lang then errors):
   - sphere: make_sphere r segs rings, segs default 32 (4..4096),
     rings default default_rings segs (3..2048), r default 0.5.
   - icosphere: make_icosphere r (min 6 subdiv), subdiv
     default 1, r default 0.5.  (No orient upstream.)
   - tube: tube_gen path radii segs closed cap scales.
     radii = [r] for a single r (default 0.08) or the radii
     list as given; segs default 12 (6..4096), closed default
     false, cap flat=0 / round=1 / round_tip=2.  scales is
     lang's scales(): scale_end=/taper= e -> [1.; e], else
     scales=/scale= numbers default [1.]; validate finite,
     >= 0, 0 only at an end (only used when radii is [r]).
     Empty faces -> "tube: path needs at least 2 distinct
     points (3 if closed)".
   - sweep: sweep path profile scales twist closed true top cap
     (up=true always from lang; top = up= vec3 or zero).
     profile is (x,y) pairs, twist in degrees, scales as
     above, closed/cap as tube.  Empty faces -> lang's sweep
     error (profile/path/up= wording by closed).
   - loft, Bob form [[(x,y,z),...],...]: loft_gen rings closed
     (closed default false; a 1-point section is a tip).
     Sculta form [(z,[(x,y),...]),...] sorted by z (a repeated
     z empties that section): loft_z_prim zs segs t align,
     segs default 24 (8..128, only consulted when section
     lengths differ), t default 0, align default true;
     exact=true additionally requires equal section lengths
     (caller checks).  Empty faces -> lang's loft error.
   - sheet: sheet rows t wrap_u, t default 0.02, wrap_u
     default false (upstream has no wrap_v); empty faces or
     t <= 1e-6 -> lang's sheet error.
   Compat: tube pts radii segs = tube_gen with closed=false,
   cap=0, scales=[1.] (radii spread evenly over the path, so
   a per-point radii list still lands exactly on its points);
   loft rings = loft_gen rings false. *)

(* upstream math.rt norm/norm_in: z when too short (Math.norm
   here returns zero instead, so the copies below use this) *)
let norm_up a =
  let l = len a in
  if l > 1e-300 then mul a (1. /. l) else v3 0. 0. 1.

(* upstream math.rt perp / deg / clamp *)
let perp n =
  if abs_float n.x < 0.9 then norm_up (cross n (v3 1. 0. 0.))
  else norm_up (cross n (v3 0. 1. 0.))

let deg a = a *. pi /. 180.

let clampf a lo hi = max lo (min hi a)

(* upstream Mesh::orient: fan volume from corner 0 (the older
   [orient] above goes through tri_mesh; the copies below use
   this one, as upstream does) *)
let orient_fan (m : mesh) =
  let o = if Array.length m.verts > 0 then m.verts.(0) else zero in
  let v = ref 0. in
  List.iter (fun f ->
    match f with
    | a :: rest ->
      let rec fan = function
        | b :: (c :: _ as tl) ->
          v := !v +. dot (sub m.verts.(a) o)
            (cross (sub m.verts.(b) m.verts.(a))
               (sub m.verts.(c) m.verts.(a)));
          fan tl
        | _ -> () in
      fan rest
    | [] -> ()) m.faces;
  if !v < 0. then { m with faces = List.map List.rev m.faces } else m

(* upstream PGrid::for_weld + join + weld: merge verts within
   eps (the candidate whose 4-eps cell comes first, then the
   oldest, wins), drop degenerate faces.  Bucket collisions
   included, as upstream's near() scans the whole bucket. *)
let weld_up (m : mesh) eps =
  let n = Array.length m.verts in
  let h = if eps *. 64. > 0. then eps *. 64. else 1. in
  (* bucket chains in flat arrays; hash/buckets identical to
     the Int64 form (native-int constants, low mask bits),
     bucket scan order = reverse insertion, collisions
     included as upstream *)
  let grid = cell_grid_create_cap n 2 in
  let verts = Array.make (max 1 n) zero and nv = ref 0 in
  let remap = Array.make n 0 in
  let eps2 = eps *. eps in
  let cell4 = eps *. 4. in
  for i = 0 to n - 1 do
    let p = m.verts.(i) in
    let o = eps *. 24. in
    let axis x =
      let q = (x +. (o -. eps)) /. h in
      let lo = floor q in
      let k = int_of_float lo in
      (k, if q -. lo < 0.9 then k
          else int_of_float (floor ((x +. (o +. eps)) /. h))) in
    let (x0, x1) = axis p.x and (y0, y1) = axis p.y
    and (z0, z1) = axis p.z in
    let one = x0 = x1 && y0 = y1 && z0 = z1 in
    let found = ref (-1) in
    let fcx = ref 0 and fcy = ref 0 and fcz = ref 0 in
    let near kx ky kz =
      let e = ref grid.cg_head.(cell_grid_hash grid kx ky kz) in
      while !e >= 0 do
        let id = grid.cg_id.(!e) in
        e := grid.cg_next.(!e);
        let q = verts.(id) in
        let dx = q.x -. p.x and dy = q.y -. p.y
        and dz = q.z -. p.z in
        if dx *. dx +. dy *. dy +. dz *. dz <= eps2 then begin
          let cx = int_of_float (floor (q.x /. cell4)) in
          let cy = int_of_float (floor (q.y /. cell4)) in
          let cz = int_of_float (floor (q.z /. cell4)) in
          if !found < 0 || cx < !fcx
             || (cx = !fcx && (cy < !fcy
                 || (cy = !fcy && (cz < !fcz
                     || (cz = !fcz && id < !found))))) then begin
            found := id; fcx := cx; fcy := cy; fcz := cz
          end
        end
      done in
    near x0 y0 z0;
    if not one then
      for i = 1 to 7 do
        let cx = if i land 1 = 0 then x0 else x1 in
        let cy = if i land 2 = 0 then y0 else y1 in
        let cz = if i land 4 = 0 then z0 else z1 in
        if (i land 1 = 0 || x0 <> x1)
           && (i land 2 = 0 || y0 <> y1)
           && (i land 4 = 0 || z0 <> z1)
        then near cx cy cz
      done;
    if !found < 0 then begin
      let id = !nv in
      verts.(id) <- p; incr nv;
      if one then cell_grid_insert grid x0 y0 z0 id
      else cell_grid_insert grid
        (int_of_float (floor ((p.x +. o) /. h)))
        (int_of_float (floor ((p.y +. o) /. h)))
        (int_of_float (floor ((p.z +. o) /. h))) id;
      remap.(i) <- id
    end else remap.(i) <- !found
  done;
  let fidx, foff = flat_faces m in
  let nf = Array.length foff - 1 in
  let out = Array.make foff.(nf) 0 in
  let out_fo = Array.make (nf + 1) 0 in
  let pos = ref 0 and nf_out = ref 0 in
  for fi = 0 to nf - 1 do
    let start = !pos and last = ref (-1) in
    for j = foff.(fi) to foff.(fi + 1) - 1 do
      let r = remap.(fidx.(j)) in
      if r <> !last then begin
        out.(!pos) <- r; incr pos; last := r
      end
    done;
    if !pos - start >= 3 && out.(!pos - 1) = out.(start)
    then decr pos;
    if !pos - start >= 3 then begin
      out_fo.(!nf_out) <- start; incr nf_out
    end else pos := start
  done;
  out_fo.(!nf_out) <- !pos;
  mesh_of_flat_arr (Array.sub verts 0 !nv) out out_fo !nf_out !pos

(* upstream make_sphere: revolve a semicircle profile *)
let make_sphere r segs rings =
  let prof = List.init (rings + 1) (fun i ->
    let t = -.pi *. 0.5 +. pi *. float i /. float rings in
    let rr = if i = 0 || i = rings then 0. else r *. cos t in
    (rr, r *. sin t)) in
  revolve prof segs 0.

(* upstream lang.rt default_rings *)
let default_rings segs = max 12 (segs / 2)

(* upstream make_icosphere: icosahedron corners/tris from the
   packed strings, subdivided at edge midpoints (created in
   first-seen edge order), projected to radius r *)
let make_icosphere r subdiv =
  let t = (1. +. sqrt 5.) /. 2. in
  let cs = "142342102302214234210230421423021023" in
  let f k = match k with
    | '0' -> -.t | '4' -> t | _ -> float (Char.code k - 50) in
  let verts = ref [] and nv = ref 0 in
  for i = 0 to 11 do
    verts := v3 (f cs.[3 * i]) (f cs.[3 * i + 1]) (f cs.[3 * i + 2])
             :: !verts;
    incr nv
  done;
  let verts = ref (Array.of_list (List.rev !verts)) in
  let ts = "alfafbabhahkaklbfjflelkckhghbidjedecdcgdgidijejfcelgckighjib" in
  let tris = ref (List.init 20 (fun i ->
    (Char.code ts.[3 * i] - 97, Char.code ts.[3 * i + 1] - 97,
     Char.code ts.[3 * i + 2] - 97))) in
  for _s = 1 to subdiv do
    let cache = Hashtbl.create 1024 in
    let extra = ref [] in
    let mid a b =
      let lo, hi = if a < b then (a, b) else (b, a) in
      match Hashtbl.find_opt cache (lo, hi) with
      | Some id -> id
      | None ->
        let p = mul (add (!verts).(lo) (!verts).(hi)) 0.5 in
        let id = !nv in
        incr nv; extra := p :: !extra;
        Hashtbl.replace cache (lo, hi) id;
        id in
    let nt = ref [] in
    List.iter (fun (a, b, c) ->
      let m0 = mid a b and m1 = mid b c and m2 = mid c a in
      nt := (m0, m1, m2) :: (c, m2, m1) :: (b, m1, m0)
            :: (a, m0, m2) :: !nt) !tris;
    verts := Array.append !verts (Array.of_list (List.rev !extra));
    tris := List.rev !nt
  done;
  { verts = Array.map (fun p -> mul (norm_up p) r) !verts;
    faces = List.map (fun (a, b, c) -> [a; b; c]) !tris }

(* upstream circle: n points CCW from +x *)
let circle r n =
  List.init n (fun j ->
    let a = 2. *. pi *. float j /. float n in
    (r *. cos a, r *. sin a))

(* upstream spread: values spread evenly start to end *)
let spread v f =
  let v = Array.of_list v in
  let n = Array.length v in
  if n < 2 then (if n = 1 then v.(0) else 1.)
  else begin
    let x = clampf f 0. 1. *. float (n - 1) in
    let i = min (int_of_float x) (n - 2) in
    v.(i) +. (v.(i + 1) -. v.(i)) *. (x -. float i)
  end

(* upstream turn: v turned by the rotation taking a to b *)
let turn v a b =
  let ax = cross a b in
  let s = len ax in
  if s <= 1e-9 then v
  else begin
    let k = mul ax (1. /. s) in
    let g = atan2 s (clampf (dot a b) (-1.) 1.) in
    norm_up (add (add (mul v (cos g)) (mul (cross k v) (sin g)))
                 (mul k (dot k v *. (1. -. cos g))))
  end

(* upstream skin: join equal-length loops, flat caps or closed *)
let skin rings closed =
  let rings = Array.of_list (List.map Array.of_list rings) in
  let n = Array.length rings in
  let k = if n > 0 then Array.length rings.(0) else 0 in
  if n < 2 || k < 3
     || Array.exists (fun r -> Array.length r <> k) rings
  then empty
  else begin
    let verts = Array.concat (Array.to_list rings) in
    let faces = ref [] in
    let spans = if closed then n else n - 1 in
    for i = 0 to spans - 1 do
      let a = i * k and b = ((i + 1) mod n) * k in
      for j = 0 to k - 1 do
        let jn = (j + 1) mod k in
        faces := [a + j; a + jn; b + jn; b + j] :: !faces
      done
    done;
    let faces = List.rev !faces in
    let faces =
      if closed then faces
      else faces
           @ [List.init k (fun j -> k - 1 - j);
              List.init k (fun j -> (n - 1) * k + j)] in
    orient_fan { verts; faces }
  end

(* upstream round_end: rings on a ball round [at] past the last
   ring, up to its tip on the side of d *)
let round_end rings at d =
  match List.rev rings with
  | [] -> rings
  | end_ring :: _ ->
    let high = List.fold_left (fun acc p ->
      max acc (len (sub p at))) 0. end_ring in
    let out = ref rings in
    let j = ref 1 in
    while !j < (if high > 0. then 5 else 1) do
      let a = pi *. 0.125 *. float !j in
      let c = if !j = 4 then 0. else cos a in
      let s = high *. sin a in
      out := !out @ [List.map (fun p ->
        add (add at (mul (sub p at) c)) (mul d s)) end_ring];
      incr j
    done;
    !out

(* upstream sweep: closed 2D profile along a polyline, frame
   carried by parallel transport; ring i scaled by [scale]
   spread evenly and turned by twist degrees * i/(n-1); [up]
   starts the frame Sculta-style, [top] (nonzero) keeps y on
   its side; cap 1 rounds both ends, 2 the last *)
let sweep path_in prof scale twist closed up top cap =
  let size = List.fold_left (fun acc (x, y) ->
    max acc (max (abs_float x) (abs_float y))) 1. prof in
  let tol = 1e-12 *. size in
  let path = ref [] in
  List.iter (fun p ->
    match !path with
    | q :: _ when len (sub p q) <= tol -> ()
    | _ -> path := p :: !path) path_in;
  let path = List.rev !path in
  let path =
    if closed && List.length path > 2
       && len (sub (List.hd path)
                   (List.hd (List.rev path))) <= tol
    then List.rev (List.tl (List.rev path))
    else path in
  let path = Array.of_list path in
  let n = Array.length path in
  if n < 2 || List.length prof < 3 then empty
  else if closed
          && not (Array.exists (fun p ->
                   len (sub p path.(0)) > tol
                   && len (sub p path.(1)) > tol) path)
  then empty
  else begin
    let d0 = norm_up (sub path.(1) path.(0)) in
    let sd = if closed then norm_up (sub path.(1) path.(n - 1))
             else d0 in
    let prev_u = ref (if not up then perp d0
      else norm_up (cross sd
        (if abs_float sd.z < 0.9 then v3 0. 0. 1.
         else v3 1. 0. 0.))) in
    let prev_t = ref d0 in
    let rings = ref [] and failed = ref false in
    let i = ref 0 in
    while !i < n && not !failed do
      let i0 = !i in
      let has_in = closed || i0 > 0 in
      let has_out = closed || i0 + 1 < n in
      let p = path.(i0) in
      let d_in = if has_in
        then norm_up (sub p path.((i0 + n - 1) mod n)) else d0 in
      let d_out = if has_out
        then norm_up (sub path.((i0 + 1) mod n) p) else d_in in
      let d_in = if has_in then d_in else d_out in
      let bis = add d_in d_out in
      let bis_len = len bis in
      if closed && up && bis_len <= 1e-9 then begin
        rings := []; failed := true
      end else begin
        let t = if bis_len > 1e-9 then norm_up bis else d_in in
        let c = max (dot t d_in) 0.25 in
        let bend = sub d_out d_in in
        let k = if len bend > 1e-9 then norm_up bend else zero in
        let u_opt =
          if len2 top > 0. then
            if min (len (cross top d_in)) (len (cross top d_out))
               < len top *. 1e-6
            then None
            else Some (norm_up (cross t top))
          else if up && i0 > 0 then Some (turn !prev_u !prev_t t)
          else if i0 > 0 then
            Some (turn (turn !prev_u !prev_t d_in) d_in t)
          else Some (norm_up (sub !prev_u
                                (mul t (dot !prev_u t)))) in
        match u_opt with
        | None -> rings := []; failed := true
        | Some u ->
          prev_t := t;
          let w = if len2 top > 0. then cross u t
                  else cross t u in
          prev_u := u;
          let f = float i0 /. float (n - 1) in
          let s = spread scale f in
          let ang = deg twist *. f in
          let ring = List.map (fun (px, py) ->
            let (x, y) = if ang = 0. then (px, py)
              else (px *. cos ang -. py *. sin ang,
                    px *. sin ang +. py *. cos ang) in
            let q = mul (add (mul u x) (mul w y)) s in
            let q = add q (mul k (dot q k *. (1. /. c -. 1.))) in
            add p q) prof in
          rings := ring :: !rings;
          incr i
      end
    done;
    let rings = List.rev !rings in
    let rings =
      if not closed && rings <> [] then begin
        let rings =
          if cap = 1 then
            List.rev (round_end (List.rev rings) path.(0) (neg d0))
          else rings in
        if cap > 0 then round_end rings path.(n - 1) !prev_t
        else rings
      end else rings in
    let m = skin rings closed in
    if cap > 0 || List.exists (fun s -> s = 0.) scale
    then orient_fan (weld_up m tol)
    else m
  end

(* upstream tube: circular tube along a polyline *)
let tube_up path r segs closed =
  sweep path (circle r segs) [1.] 0. closed false zero 0

(* lang.rt tube primitive: one radius keeps [scales], a radii
   list becomes the spread scale on a unit circle *)
let tube_gen path radii segs closed cap scales =
  match radii with
  | [r] -> sweep path (circle r segs) scales 0. closed false zero cap
  | _ -> sweep path (circle 1. segs) radii 0. closed false zero cap

(* compat signature (see wiring note above) *)
let tube pts radii segs = tube_gen pts radii segs false 0 [1.]

(* upstream thicken: grid solid, front a along the normal,
   back b against it, rims round the edge; wrap joins each
   row's last point to its first *)
let thicken g a b wrap =
  let g = Array.of_list (List.map Array.of_list g) in
  let rows = Array.length g in
  let cols = if rows > 0 then Array.length g.(0) else 0 in
  if rows < 2 || cols < 2 || (wrap && cols < 3)
     || Array.exists (fun r -> Array.length r <> cols) g
  then empty
  else begin
    let nu = if wrap then cols else cols - 1 in
    let quad_n r c =
      if r < 0 || r >= rows - 1 || c >= nu then zero
      else begin
        let cn = (c + 1) mod cols in
        let p0 = g.(r).(c) in
        let p2 = sub g.(r + 1).(cn) p0 in
        add (cross (sub g.(r).(cn) p0) p2)
            (cross p2 (sub g.(r + 1).(c) p0))
      end in
    let nrm = Array.make (rows * cols) zero in
    let any = ref zero in
    for r = 0 to rows - 1 do
      for c = 0 to cols - 1 do
        let cm = if c > 0 then c - 1
                 else if wrap then cols - 1 else cols in
        let n = add (add (quad_n r c) (quad_n r cm))
                    (add (quad_n (r - 1) c) (quad_n (r - 1) cm)) in
        if len !any = 0. && len n > 1e-12 then any := n;
        nrm.(r * cols + c) <- n
      done
    done;
    let verts = Array.make (rows * cols * 2) zero in
    let k = ref 0 in
    Array.iter (fun row ->
      Array.iter (fun p ->
        let n = norm_up (if len nrm.(!k) > 1e-12 then nrm.(!k)
                         else !any) in
        verts.(!k * 2) <- add p (mul n a);
        verts.(!k * 2 + 1) <- sub p (mul n b);
        incr k) row) g;
    let gid r c back = (r * cols + c) * 2 + back in
    let faces = ref [] in
    let l = rows - 1 in
    for c = 0 to nu - 1 do
      let cn = (c + 1) mod cols in
      for r = 0 to l - 1 do
        faces := [gid r c 0; gid r cn 0; gid (r + 1) cn 0;
                  gid (r + 1) c 0] :: !faces;
        faces := [gid r c 1; gid (r + 1) c 1; gid (r + 1) cn 1;
                  gid r cn 1] :: !faces
      done;
      faces := [gid 0 c 0; gid 0 c 1; gid 0 cn 1; gid 0 cn 0]
               :: !faces;
      faces := [gid l c 0; gid l cn 0; gid l cn 1; gid l c 1]
               :: !faces
    done;
    if not wrap then
      for r = 0 to l - 1 do
        faces := [gid r 0 0; gid (r + 1) 0 0; gid (r + 1) 0 1;
                  gid r 0 1] :: !faces;
        faces := [gid r nu 0; gid r nu 1; gid (r + 1) nu 1;
                  gid (r + 1) nu 0] :: !faces
      done;
    orient_fan { verts; faces = List.rev !faces }
  end

(* lang.rt sheet primitive *)
let sheet rows t wrap_u = thicken rows (t *. 0.5) (t *. 0.5) wrap_u

(* upstream 1.4 thicken thin branch (a+b=0): one layer of
   quads, no back or rim faces, no orient; UVs (c/nu, r/l)
   per face corner, the wrap closing quad reaching u=1.
   Returns the mesh and its UV soup (6 v3 per triangle, as
   uv::face lays it: fan triangles of each quad). Verts are
   the grid points once (upstream adds front+back copies and
   cli::close welds them to the same set). *)
let sheet_thin rows wrap =
  let g = Array.of_list (List.map Array.of_list rows) in
  let rows_n = Array.length g in
  let cols = if rows_n > 0 then Array.length g.(0) else 0 in
  if rows_n < 2 || cols < 2 || (wrap && cols < 3)
     || Array.exists (fun r -> Array.length r <> cols) g
  then (empty, [||])
  else begin
    let nu = if wrap then cols else cols - 1 in
    let l = rows_n - 1 in
    let verts = Array.make (rows_n * cols) zero in
    Array.iteri (fun r row ->
      Array.iteri (fun c p -> verts.(r * cols + c) <- p) row) g;
    let faces = ref [] and soup = ref [] in
    for c = 0 to nu - 1 do
      let cn = (c + 1) mod cols in
      for r = 0 to l - 1 do
        let f = [r * cols + c; r * cols + cn;
                 (r + 1) * cols + cn; (r + 1) * cols + c] in
        faces := f :: !faces;
        let uv cc rr = v3 (float cc /. float nu)
                          (float rr /. float l) 1. in
        let corners = [(List.nth f 0, uv c r);
                       (List.nth f 1, uv (c + 1) r);
                       (List.nth f 2, uv (c + 1) (r + 1));
                       (List.nth f 3, uv c (r + 1))] in
        (* fan triangles (0,1,2) (0,2,3), soup order *)
        List.iter (fun tri ->
          List.iter (fun (i, _) -> soup := verts.(i) :: !soup) tri;
          List.iter (fun (_, q) -> soup := q :: !soup) tri)
          [[List.nth corners 0; List.nth corners 1;
            List.nth corners 2];
           [List.nth corners 0; List.nth corners 2;
            List.nth corners 3]]
      done
    done;
    let m = { verts; faces = List.rev !faces } in
    let (lo, hi) = bbox m in
    (weld_up m (1e-6 *. len (sub hi lo)),
     Array.of_list (List.rev !soup))
  end

(* upstream 1.4 plane t=0: thicken of the 2x2 corner grid *)
let plane_thin sx sy =
  sheet_thin [[v3 (-.sx *. 0.5) (-.sy *. 0.5) 0.;
               v3 (sx *. 0.5) (-.sy *. 0.5) 0.];
              [v3 (-.sx *. 0.5) (sy *. 0.5) 0.;
               v3 (sx *. 0.5) (sy *. 0.5) 0.]] false

(* upstream 1.4 mesh_prim finish: drop unused verts, then
   cli::close welds corners in one place (1e-6 * bbox
   diagonal). UVs are per input vertex; the soup is taken
   on the welded mesh by nearest original point, so seam
   duplicates keep their own UV where they survive. *)
let indexed verts faces uvs =
  let used = Array.make (Array.length verts) false in
  List.iter (List.iter (fun i ->
    if i >= 0 && i < Array.length verts then used.(i) <- true))
    faces;
  let remap = Array.make (Array.length verts) (-1) in
  let kept = ref [] in
  Array.iteri (fun i p ->
    if used.(i) then begin
      remap.(i) <- List.length !kept; kept := p :: !kept
    end) verts;
  let verts = Array.of_list (List.rev !kept) in
  let faces = List.map (List.map (fun i -> remap.(i))) faces in
  let m = { verts; faces } in
  let (lo, hi) = bbox m in
  let m = weld_up m (1e-6 *. len (sub hi lo)) in
  let soup = match uvs with
    | None -> [||]
    | Some vt ->
      (* per welded vertex, the UV of the first kept input
         vertex in the same place *)
      let kept_idx = ref [] in
      Array.iteri (fun i _ ->
        if used.(i) then kept_idx := i :: !kept_idx)
        (Array.make (Array.length remap) ());
      let kept_idx = Array.of_list (List.rev !kept_idx) in
      let uv_of p =
        let best = ref (0., 0.) and bd = ref infinity in
        Array.iteri (fun k q ->
          let d = len (sub q p) in
          if d < !bd then begin
            bd := d; best := vt.(kept_idx.(k))
          end) verts;
        if !bd <= 1e-9 then !best
        else begin
          (* centroid-fan centre: upstream interpolates the
             face UVs, i.e. their average at the centroid *)
          let found = ref None in
          List.iter (fun f ->
            if !found = None && f <> [] then begin
              let c = List.fold_left (fun acc i ->
                add acc m.verts.(i)) zero f in
              let c = mul c (1. /. float_of_int (List.length f)) in
              if len (sub c p) <= 1e-9 then begin
                let (su, sv) = List.fold_left (fun (su, sv) i ->
                  let q = m.verts.(i) in
                  let bk = ref 0 and bd2 = ref infinity in
                  Array.iteri (fun k q2 ->
                    let d = len (sub q2 q) in
                    if d < !bd2 then begin bd2 := d; bk := k end)
                    verts;
                  let (u, v) = vt.(kept_idx.(!bk)) in
                  (su +. u, sv +. v)) (0., 0.) f in
                let n = float_of_int (List.length f) in
                found := Some (su /. n, sv /. n)
              end
            end) m.faces;
          match !found with Some uv -> uv | None -> !best
        end in
      let vs, tidx = tri_idx m in
      let nt = Array.length tidx / 3 in
      Array.init (nt * 6) (fun i ->
        let ti = i / 6 and k = i mod 6 in
        if k < 3 then vs.(tidx.(ti * 3 + k))
        else let (u, v) = uv_of vs.(tidx.(ti * 3 + (k - 3))) in
             v3 u v 1.) in
  (m, soup)

(* upstream loft_ring: CCW (keeping the first point), points
   added along the longest edges up to n, corners stay *)
let loft_ring p n =
  let p = Array.of_list p in
  let m = Array.length p in
  let a2 = ref 0. in
  for i = 0 to m - 1 do
    let (x0, y0) = p.(i) and (x1, y1) = p.((i + 1) mod m) in
    a2 := !a2 +. x0 *. y1 -. x1 *. y0
  done;
  let q = Array.init m (fun i ->
    let (x, y) = p.(if !a2 < 0. then (m - i) mod m else i) in
    v3 x y 0.) in
  let cnt = Array.make m 1 in
  let extra = ref m in
  while !extra < n do
    let best = ref 0 and step = ref (-1.) in
    for i = 0 to m - 1 do
      let s = len (sub q.((i + 1) mod m) q.(i)) /. float cnt.(i) in
      if s > !step then (step := s; best := i)
    done;
    cnt.(!best) <- cnt.(!best) + 1;
    incr extra
  done;
  let out = ref [] in
  for i = 0 to m - 1 do
    for k = 0 to cnt.(i) - 1 do
      out := lerp q.(i) q.((i + 1) mod m)
               (float k /. float cnt.(i)) :: !out
    done
  done;
  List.rev !out

(* upstream align_ring: cur rotated to lie closest to prev *)
let align_ring prev cur =
  let prev = Array.of_list prev and cur = Array.of_list cur in
  let n = Array.length prev in
  let centre a =
    let acc = ref zero in
    for i = 0 to n - 1 do acc := add !acc a.(i) done;
    mul !acc (1. /. float n) in
  let pc = centre prev and cc = centre cur in
  let best = ref 0 and best_cost = ref 1e300 in
  for s = 0 to n - 1 do
    let cost = ref 0. and i = ref 0 in
    while !i < n && !cost < !best_cost do
      cost := !cost +. len2 (sub (sub cur.((!i + s) mod n) cc)
                                  (sub prev.(!i) pc));
      incr i
    done;
    if !cost < !best_cost -. 1e-12 then
      (best_cost := !cost; best := s)
  done;
  List.init n (fun i -> cur.((i + !best) mod n))

(* upstream loft_z: sections (z, profile), n points each,
   aligned to the one below, flat caps or open wall t thick *)
let loft_z zs n t align =
  let rec go rings = function
    | [] -> Some (List.rev rings)
    | (z, p) :: tl ->
      if List.length p < 3 then None
      else begin
        let r = loft_ring p n in
        let r = if align && rings <> []
                then align_ring (List.hd rings) r else r in
        let r = List.map (fun q -> { q with z }) r in
        go (r :: rings) tl
      end in
  match go [] zs with
  | None -> empty
  | Some rings ->
    if t > 1e-9 then thicken rings 0. t true
    else skin rings false

(* lang.rt loft_prim, Sculta form (see wiring note) *)
let loft_z_prim zs segs t align =
  let k = List.fold_left (fun acc (_, p) ->
    max acc (List.length p)) 0 zs in
  let same = List.for_all (fun (_, p) -> List.length p = k) zs in
  let n = if same then k else max segs k in
  weld_up (loft_z zs n t align) 1e-12

(* lang.rt loft_prim, Bob form: 1-point sections are tips,
   repeated to the last longer section's length, welded shut *)
let loft_gen rings closed =
  let k = List.fold_left (fun k r ->
    if List.length r > 1 then List.length r else k) 1 rings in
  let secs = List.map (fun r ->
    match r with
    | [p] -> List.init k (fun _ -> p)
    | _ -> r) rings in
  weld_up (skin secs closed) 1e-12

(* compat signature (see wiring note above) *)
let loft rings = loft_gen rings false

let heightfield sx sy nx ny f =
  let verts = ref [] and nv = ref 0 in
  let addv v = verts := v :: !verts; incr nv; !nv - 1 in
  let top = Array.make_matrix (nx+1) (ny+1) 0 in
  for i = 0 to nx do
    for j = 0 to ny do
      let x = -.sx/.2. +. sx *. float i /. float nx in
      let y = -.sy/.2. +. sy *. float j /. float ny in
      top.(i).(j) <- addv (v3 x y (f x y))
    done
  done;
  let bot = Array.make_matrix (nx+1) (ny+1) 0 in
  for i = 0 to nx do
    for j = 0 to ny do
      let x = -.sx/.2. +. sx *. float i /. float nx in
      let y = -.sy/.2. +. sy *. float j /. float ny in
      bot.(i).(j) <- addv (v3 x y 0.)
    done
  done;
  let faces = ref [] in
  for i = 0 to nx - 1 do
    for j = 0 to ny - 1 do
      faces := [top.(i).(j); top.(i+1).(j); top.(i+1).(j+1); top.(i).(j+1)] :: !faces;
      faces := [bot.(i).(j); bot.(i).(j+1); bot.(i+1).(j+1); bot.(i+1).(j)] :: !faces
    done
  done;
  for i = 0 to nx - 1 do
    faces := [bot.(i).(0); bot.(i+1).(0); top.(i+1).(0); top.(i).(0)] :: !faces;
    faces := [bot.(i).(ny); top.(i).(ny); top.(i+1).(ny); bot.(i+1).(ny)] :: !faces
  done;
  for j = 0 to ny - 1 do
    faces := [bot.(0).(j); top.(0).(j); top.(0).(j+1); bot.(0).(j+1)] :: !faces;
    faces := [bot.(nx).(j); bot.(nx).(j+1); top.(nx).(j+1); top.(nx).(j)] :: !faces
  done;
  orient { verts = Array.of_list (List.rev !verts); faces = !faces }

(* ---- text3d (upstream mesh.rt FONT/FONT_CHARS/MARKS/glyph/
   text_len/text3d + lang.rt text3d prim) and gear (upstream
   lang.rt tooth_half_angle/bore_touches_outline/gear_prim +
   mesh.rt extrude2d/circle), copied 2026-12-26.  Only the
   representation changes (UTF-8 decoded by hand for glyph's
   codepoints; lists for Vec), plus gear's bore: upstream
   boolean-subtracts a 32-gon prism (csg.rt), which mesh.ml
   cannot call (csg.ml builds on Mesh), so a bored gear is
   extruded directly with the hole: same outline, same 32-gon
   bore, same solid/volume/bbox, but the caps are ear-clipped
   here instead of split by the boolean, so the face count
   differs (see probe numbers in the wiring note below).

   Wiring for blender_common (not done here; mesh.ml only):
   - text3d prim: replace the local glyph table / per-pixel
     boxes / SDF with
       let size = kwnum kwargs "size" 0.5 (* also h= alias *)
       and depth = kwnum kwargs "depth" 0.1 (* d=/t= aliases *)
       and tr = (kwstr kwargs "lang" "en" = "tr") in
       let n = Mesh.text_len text tr in
       if n = 0 || n > 64 || not (size > 1e-5 && depth > 1e-5)
       then error "text3d: needs 1 to 64 characters of A-Z, \
         Turkish letters, 0-9, space and -._:&!?',/+() and \
         size and depth above 0"
       else shape (mk_mesh_part sdf (Mesh.text3d text size depth tr))
     where sdf is the exact box-union distance over
     Mesh.text3d_runs text size tr: for each (cx, cy, hx, hy),
     dx = |x-cx|-hx, dy = |y-cy|-hy, dz = |z-depth/2|-depth/2,
     box sdf = length(max(dx,dy,dz,0)) + min(max(dx,max(dy,dz)),0),
     union = min over runs (empty runs: +inf).  Runs are the
     merged row runs upstream builds (one box per run, 4% gap),
     glyphs 6 cells apart, line centred: that is what fixes
     the old per-pixel F (660 vs oracle 408 on the buildings
     sign) and the too-wide bbox (old advance included a
     trailing cell and no gap: MARKET was 582 F / x
     -1.321..1.179, oracle 402 F / -1.249..1.249).
   - gear prim: teeth is positional upstream
     (gear(teeth, module=1, h=1, pressure_angle=20, bore=0));
     the current kwargs table rejects the positional arg
     ("gear: takes 0 positional arguments") and must accept
     [VNum teeth] like the existing match arm, with module/h/
     pressure_angle/bore as kwargs.  Validate teeth whole
     4..200 in the caller (error wording: "gear: teeth must
     be a whole number from 4 to 200, not <fmt_num>"), then
       match Mesh.gear ~teeth:(int_of_float teeth)
               ~module_:(kwnum kwargs "module" 1.)
               ~h:(kwnum kwargs "h" 1.)
               ~pressure_angle:(kwnum kwargs "pressure_angle" 20.)
               ~bore:(kwnum kwargs "bore" 0.) with
       | Ok m -> shape (mk_mesh_part sdf m)
       | Error e -> error e
     sdf exact from Mesh.gear_outline teeth module_ pa plus
     bore: signed distance to the outline polygon (min segment
     distance, sign by point-in-polygon), d2 = max(d_outline,
     bore - r), dz = |z| - h/2, combine as a prism; that
     replaces the old analytic involute SDF (no backlash /
     thin-wide clamp / root step / tip cut) and the old
     7-steps-per-flank outline mesh (no root arc point, flank
     from root radius instead of max(base,root)).
   - extrude2d below is upstream mesh.rt extrude2d verbatim
     (z order swapped to bottom-first, CW outlines reversed,
     interleaved bot/top verts); wiring the extrude2d prim to
     it instead of Mesh.extrude changes only vertex/face
     order, not F/volume/bbox.
   - NOT fixed by this section: examples/gear_train.pipe
     defines its own gear() from extrude2d + cut(cyl segs=48)
     + smooth(30), shadowing the prim, so Mesh.gear does not
     affect it.  Its oracle-vs-ours gap (big F4006 vs 2168
     WT=NO, mid 1100 vs 444, small 718 vs 324, vol/bbox equal)
     is the boolean cap splitting / watertightness in csg,
     outside mesh.ml.  Probe of the prim itself at the
     gear_train parameters (module=.004 h=.012, bore
     .008/.006/.004): oracle F1592/857/558 WT ok g=1;
     Mesh.gear F1536/816/528 WT ok g=1, vol/bbox equal to
     oracle's printed precision -- the F residual is the
     boolean-vs-ear-clip cap decomposition above. *)

(* upstream FONT_CHARS / FONT / MARKS, verbatim *)
let font_chars = "ABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789-._:&!?',/+()"
let font =
  ">AAOAAANAANAAN?@@@@@?NAAAAANO@@N@@OO@@N@@@?@@GAA>AAAOAAAO44444O7222BB<ABDHDBA@@@@@@OAKEEAAAAIECAAA>AAAAA>NAAN@@@>AAAEB=NAANDBA?@@>11NO444444AAAAAA>AAAAA:4AAAEEKAAA:4:AAAA:4444O1248@O>ACEIA>4<4444>>A168@ON11>11NBBBO222O@N11A>>@NAAA>O124888>AA>AA>>AA?11>000O00000000<<000000O0440440<BD8EB=4444404>A124044480000000044811248@@044O44024888428422248"
let marks = "00000040000:000A>0004:0000004<"

(* UTF-8 decode to codepoints (invalid byte = itself, which
   glyph then reports as not in the font) *)
let codepoints s =
  let n = String.length s in
  let rec go i acc =
    if i >= n then List.rev acc
    else begin
      let b = Char.code s.[i] in
      let cont j = j < n && Char.code s.[j] land 0xc0 = 0x80 in
      if b < 0x80 then go (i + 1) (b :: acc)
      else if b land 0xe0 = 0xc0 && cont (i + 1) then
        go (i + 2)
          (((b land 0x1f) lsl 6 lor (Char.code s.[i + 1] land 0x3f)) :: acc)
      else if b land 0xf0 = 0xe0 && cont (i + 1) && cont (i + 2) then
        go (i + 3)
          (((b land 0x0f) lsl 12
            lor (Char.code s.[i + 1] land 0x3f) lsl 6
            lor (Char.code s.[i + 2] land 0x3f)) :: acc)
      else if b land 0xf8 = 0xf0 && cont (i + 1) && cont (i + 2)
              && cont (i + 3) then
        go (i + 4)
          (((b land 0x07) lsl 18
            lor (Char.code s.[i + 1] land 0x3f) lsl 12
            lor (Char.code s.[i + 2] land 0x3f) lsl 6
            lor (Char.code s.[i + 3] land 0x3f)) :: acc)
      else go (i + 1) (b :: acc)
    end in
  go 0 []

(* upstream glyph: (index in FONT_CHARS or 99, mark index);
   accented letters are the Turkish ones, tr upper-cases i
   dotted *)
let glyph n tr =
  let u, mark = match n with
    | 0x69 when tr -> (0x49, 1)
    | 0x130 -> (0x49, 1)
    | 0x131 -> (0x49, 0)
    | 0xd6 | 0xf6 -> (0x4f, 2)
    | 0xdc | 0xfc -> (0x55, 2)
    | 0x11e | 0x11f -> (0x47, 3)
    | 0xc2 | 0xe2 -> (0x41, 4)
    | 0xce | 0xee -> (0x49, 4)
    | 0xdb | 0xfb -> (0x55, 4)
    | 0xc7 | 0xe7 -> (0x43, 5)
    | 0x15e | 0x15f -> (0x53, 5)
    | _ -> ((if n >= 0x61 && n <= 0x7a then n - 32 else n), 0) in
  let k = ref 99 in
  String.iteri (fun i c -> if Char.code c = u then k := i) font_chars;
  (!k, mark)

(* upstream text_len: character count, or 0 if one is neither
   a space nor in the font *)
let text_len s tr =
  let n = ref 0 and bad = ref false in
  List.iter (fun c ->
    if c <> 0x20 && fst (glyph c tr) = 99 then bad := true;
    incr n) (codepoints s);
  if !bad then 0 else !n

(* the merged row runs of upstream text3d as (cx, cy, hx, hy):
   each row run of a glyph one box, a cell (h/7) high less a
   4% gap, glyphs 6 cells apart, line centred on the origin,
   marks above and below the h of the letters, a space a
   blank cell *)
let text3d_runs s h tr =
  let cell = h /. 7. in
  let gx = ref ((cell -. float_of_int (text_len s tr) *. cell *. 6.) *. 0.5) in
  let out = ref [] in
  List.iter (fun ch ->
    let k, mark = glyph ch tr in
    (* rows 3 to 9 are the letter's own *)
    for r = 0 to 11 do
      if k < 99 then begin
        let bits =
          (if r < 3 then Char.code marks.[mark * 5 + r]
           else if r < 10 then Char.code font.[k * 7 + r - 3]
           else Char.code marks.[mark * 5 + r - 7]) - 48 in
        let c = ref 0 in
        while !c < 5 do
          let a = !c in
          while !c < 5 && bits land (16 lsr !c) <> 0 do incr c done;
          if !c > a then begin
            let w = float_of_int (!c - a) in
            out := (!gx +. (float_of_int a +. w *. 0.5) *. cell,
                    (6. -. float_of_int r) *. cell,
                    (w *. cell -. cell *. 0.04) *. 0.5,
                    cell *. 0.96 *. 0.5) :: !out
          end else incr c
        done
      end
    done;
    gx := !gx +. cell *. 6.) (codepoints s);
  List.rev !out

(* upstream text3d: one make_box per run, d deep on z = 0 *)
let text3d s h d tr =
  let verts = ref [] and faces = ref [] and nv = ref 0 in
  List.iter (fun (cx, cy, hx, hy) ->
    let b = translate (make_box (hx *. 2.) (hy *. 2.) d)
              (v3 cx cy (d *. 0.5)) in
    Array.iter (fun p -> verts := p :: !verts) b.verts;
    List.iter (fun f ->
      faces := List.map (fun i -> i + !nv) f :: !faces) b.faces;
    nv := !nv + Array.length b.verts) (text3d_runs s h tr);
  { verts = Array.of_list (List.rev !verts); faces = List.rev !faces }

(* upstream mesh.rt extrude2d: prism from a 2D polygon between
   z0 and z1 (bottom below top whichever order, CW reversed) *)
let extrude2d pts z0 z1 =
  let z0, z1 = (min z0 z1, max z0 z1) in
  let a = Array.of_list pts in
  let n = Array.length a in
  if n < 3 then empty
  else begin
    let area = ref 0. in
    for i = 0 to n - 1 do
      let x0, y0 = a.(i) and x1, y1 = a.((i + 1) mod n) in
      area := !area +. x0 *. y1 -. x1 *. y0
    done;
    let ccw = !area > 0. in
    let verts = Array.make (2 * n) zero in
    for i = 0 to n - 1 do
      let x, y = if ccw then a.(i) else a.(n - 1 - i) in
      verts.(2 * i) <- v3 x y z0;
      verts.(2 * i + 1) <- v3 x y z1
    done;
    let faces = ref [] in
    for i = 0 to n - 1 do
      let a0 = 2 * i and b = 2 * ((i + 1) mod n) in
      faces := [a0; b; b + 1; a0 + 1] :: !faces
    done;
    let bottom = List.init n (fun i -> (n - 1 - i) * 2) in
    let top = List.init n (fun i -> i * 2 + 1) in
    { verts; faces = List.rev !faces @ [bottom; top] }
  end

(* upstream lang.rt tooth_half_angle *)
let tooth_half_angle pitch_half rb r =
  if r <= rb then pitch_half
  else begin
    let phi = acos (clampf (rb /. r) (-1.) 1.) in
    pitch_half -. (tan phi -. phi)
  end

(* upstream lang.rt gear_prim outline (and the tip index of
   tooth 0, for the bore bridge): involute spur gear, addendum
   module, dedendum 1.25 module, 0.04 module backlash, tooth 0
   on +x.  Assumes teeth/module_/pressure_angle validated. *)
let gear_outline_tip teeth module_ pressure_angle =
  let z = float_of_int teeth in
  let rp = module_ *. z *. 0.5 in
  let ra = rp +. module_ in
  let rf = rp -. module_ *. 1.25 in
  let alpha = deg pressure_angle in
  let rb = rp *. cos alpha in
  let half_pitch = pi /. z in
  let pitch_half =
    half_pitch *. 0.5 -. module_ *. 0.02 /. rp +. (tan alpha -. alpha) in
  let thin = half_pitch *. 0.05 in
  let wide = half_pitch *. 0.9 in
  let low = max rb rf in
  let tip =
    if tooth_half_angle pitch_half rb ra < thin then begin
      let lo = ref low and hi = ref ra in
      for _ = 1 to 40 do
        let mid = (!lo +. !hi) *. 0.5 in
        if tooth_half_angle pitch_half rb mid < thin
        then hi := mid else lo := mid
      done;
      !lo
    end else ra in
  let nf = if teeth <= 64 then 4 else 3 in
  let flank = List.init nf (fun j ->
    let r = low +. (tip -. low) *. float_of_int j
            /. float_of_int (nf - 1) in
    (r, clampf (tooth_half_angle pitch_half rb r) thin wide)) in
  let root_step = rf < rb in
  let root_half = snd (List.hd flank) in
  let polar r t = (r *. cos t, r *. sin t) in
  let pts = ref [] in
  for k = 0 to teeth - 1 do
    let c = 2. *. pi *. float_of_int k /. z in
    pts := polar rf (c -. half_pitch) :: !pts;
    if root_step then pts := polar rf (c -. root_half) :: !pts;
    List.iter (fun (r, a) -> pts := polar r (c -. a) :: !pts) flank;
    pts := polar tip c :: !pts;
    List.iter (fun (r, a) -> pts := polar r (c +. a) :: !pts)
      (List.rev flank);
    if root_step then pts := polar rf (c +. root_half) :: !pts
  done;
  (List.rev !pts,
   1 + (if root_step then 1 else 0) + nf, rf, half_pitch)

let gear_outline teeth module_ pressure_angle =
  if teeth < 4 || teeth > 200 || not (module_ > 0.)
     || pressure_angle < 5. || pressure_angle > 45.
  then []
  else let pts, _, _, _ =
         gear_outline_tip teeth module_ pressure_angle in pts

(* upstream lang.rt bore_touches_outline: clip each outline
   segment against the convex bore polygon *)
let bore_touches_outline outline bore root =
  let point (x, y) = v3 (x /. root) (y /. root) 0. in
  let hole = Array.map point (Array.of_list bore) in
  let outer = Array.of_list outline in
  let outer_len = Array.length outer and hole_len = Array.length hole in
  if outer_len < 3 || hole_len < 3 then false
  else begin
    let touches = ref false in
    let i = ref 0 in
    while !i < outer_len && not !touches do
      let a = point outer.(!i) in
      let b = point outer.((!i + 1) mod outer_len) in
      let enter = ref 0. and leave = ref 1. in
      let j = ref 0 in
      while !j < hole_len && !enter <= !leave do
        let start = hole.(!j) in
        let edge = sub hole.((!j + 1) mod hole_len) start in
        let da = (cross edge (sub a start)).z +. 1e-12 in
        let db = (cross edge (sub b start)).z +. 1e-12 in
        if da < 0. && db < 0. then begin enter := 1.; leave := 0. end
        else begin
          if da < 0. then enter := max !enter (da /. (da -. db));
          if db < 0. then leave := min !leave (da /. (da -. db))
        end;
        incr j
      done;
      if !enter <= !leave then touches := true;
      incr i
    done;
    !touches
  end

(* upstream mesh.rt circle *)
let circle_pts r n =
  List.init n (fun j ->
    let a = 2. *. pi *. float_of_int j /. float_of_int n in
    (r *. cos a, r *. sin a))

(* gear with bore, extruded directly with the 32-gon hole
   (upstream boolean-subtracts it; see header note).  Caps are
   ear-clipped from the bridged outline+hole loop: bridge from
   tooth 0's tip (on +x) to the bore point on +x, which stays
   inside the material. *)
let gear_bored pts tip_idx bore h =
  let outer = Array.of_list pts in
  let n = Array.length outer in
  let hole = Array.of_list (circle_pts bore 32) in
  let m = Array.length hole in
  let z0 = -.h *. 0.5 and z1 = h *. 0.5 in
  (* verts: outer bot/top interleaved as extrude2d, then hole *)
  let verts = Array.make (2 * (n + m)) zero in
  for i = 0 to n - 1 do
    let x, y = outer.(i) in
    verts.(2 * i) <- v3 x y z0;
    verts.(2 * i + 1) <- v3 x y z1
  done;
  for i = 0 to m - 1 do
    let x, y = hole.(i) in
    verts.(2 * (n + i)) <- v3 x y z0;
    verts.(2 * (n + i) + 1) <- v3 x y z1
  done;
  let faces = ref [] in
  for i = 0 to n - 1 do
    let a = 2 * i and b = 2 * ((i + 1) mod n) in
    faces := [a; b; b + 1; a + 1] :: !faces
  done;
  for i = 0 to m - 1 do
    let a = 2 * (n + i) and b = 2 * (n + ((i + 1) mod m)) in
    faces := [b; a; a + 1; b + 1] :: !faces
  done;
  (* bridged top loop: outer CCW from the tip, back to the tip,
     to hole point 0, hole CW back to point 0 *)
  let top_loop =
    List.init (n + 1) (fun i -> 2 * ((tip_idx + i) mod n) + 1)
    @ List.init (m + 1) (fun i -> 2 * (n + ((m - i) mod m)) + 1) in
  let tris = ref [] in
  ear_clip { verts; faces = [] } top_loop tris;
  List.iter (fun (a, b, c) ->
    faces := [a; b; c] :: !faces;
    faces := [b - 1; a - 1; c - 1] :: !faces) !tris;
  { verts; faces = List.rev !faces }

(* upstream lang.rt gear_prim, errors verbatim (teeth whole
   4..200 is the caller's float check; repeated here on int) *)
let gear ~teeth ~module_ ~h ~pressure_angle ~bore =
  if teeth < 4 || teeth > 200 then
    Error (Printf.sprintf
      "gear: teeth must be a whole number from 4 to 200, not %d" teeth)
  else if not (module_ > 0.) || not (Float.is_finite module_) then
    Error "gear: module must be a positive number"
  else if not (h > 0.) || not (Float.is_finite h) then
    Error "gear: h must be a positive number"
  else if pressure_angle < 5. || pressure_angle > 45. then
    Error "gear: pressure_angle must be from 5 to 45 degrees"
  else begin
    let pts, tip_idx, rf, half_pitch =
      gear_outline_tip teeth module_ pressure_angle in
    if not (bore >= 0.) || not (bore < rf) then
      Error (Printf.sprintf
        "gear: bore must be from 0 to below the root radius %.4f" rf)
    else if bore = 0. then
      Ok (extrude2d pts (-.h *. 0.5) (h *. 0.5))
    else begin
      let hole = circle_pts bore 32 in
      let fits = bore < rf *. cos half_pitch
                 || not (bore_touches_outline pts hole rf) in
      if fits then Ok (gear_bored pts tip_idx bore h)
      else Error
        "gear: bore touches or crosses the tooth-root outline; \
         reduce bore radius"
    end
  end

(* ---- UV soup (upstream uv.rt More::uv + soup/uvs/uv_with/
   hold/drape, Near nearest-triangle lookup). A soup is 6 v3 per
   triangle the UVs came on: the three corner points, then the
   (u, v, 1) of each corner, zero where the part had none. The
   boolean need not know of it: what is drawn or exported looks
   its corners up on those triangles (uv_soup_corners), so cuts,
   bevels and joins leave the picture where it was. Empty array
   = no UVs, exactly upstream mat.uv().is_empty(). ---- *)
type uv_soup = v3 array

let uv_soup_get s i =
  if i >= 0 && i < Array.length s then s.(i) else zero

(* upstream lang.rt point_tri_dist *)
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
              let w = (d4 -. d3) /. ((d4 -. d3) +. (d5 -. d6)) in
              len (sub p (add b (mul (sub c b) w)))
            else begin
              let denom = 1. /. (va +. vb +. vc) in
              let v = vb *. denom and w = vc *. denom in
              len (sub p (add (add a (mul ab v)) (mul ac w)))
            end
          end
        end
      end
    end
  end

(* upstream csg.rt Grid over tri boxes (uniform, cell count
   doubled on the longest side until a cell per box, cap 65536),
   query = boxes meeting lo..hi grown by pad, in index order *)
type uv_grid = {
  ug_lo : v3; ug_size : v3; ug_n : int * int * int;
  ug_start : int array; ug_idx : int array;
  ug_boxes : (v3 * v3) array;
}
let uv_grid_new boxes =
  let lo = ref (v3 1e300 1e300 1e300)
  and hi = ref (v3 (-1e300) (-1e300) (-1e300)) in
  Array.iter (fun (a, b) ->
    lo := vmin !lo a; hi := vmax !hi b) boxes;
  let count = Array.length boxes in
  let size = vmax (sub !hi !lo) (v3 1e-9 1e-9 1e-9) in
  let n = ref (1, 1, 1) and c = ref size in
  let cells () = let (a, b, d) = !n in a * b * d in
  while cells () < min count 65536 do
    let (nx, ny, nz) = !n in
    if !c.x >= !c.y && !c.x >= !c.z then begin
      n := (nx * 2, ny, nz); c := { !c with x = !c.x *. 0.5 }
    end else if !c.y >= !c.z then begin
      n := (nx, ny * 2, nz); c := { !c with y = !c.y *. 0.5 }
    end else begin
      n := (nx, ny, nz * 2); c := { !c with z = !c.z *. 0.5 }
    end
  done;
  let (nx, ny, nz) = !n in
  let cell_of v lo c n =
    let k = (v -. lo) /. c in
    if k < 0. then 0 else if k >= float_of_int n then n - 1
    else int_of_float k in
  let coord p =
    (cell_of p.x !lo.x (size.x /. float_of_int nx) nx,
     cell_of p.y !lo.y (size.y /. float_of_int ny) ny,
     cell_of p.z !lo.z (size.z /. float_of_int nz) nz) in
  let nn = nx * ny * nz in
  let start = Array.make (nn + 1) 0 in
  let ranges = Array.map (fun (a, b) -> (coord a, coord b)) boxes in
  Array.iter (fun ((x0, y0, z0), (x1, y1, z1)) ->
    for z = z0 to z1 do for y = y0 to y1 do for x = x0 to x1 do
      let c = (z * ny + y) * nx + x in
      start.(c + 1) <- start.(c + 1) + 1
    done done done) ranges;
  for i = 0 to nn - 1 do start.(i + 1) <- start.(i + 1) + start.(i) done;
  let idx = Array.make start.(nn) 0 in
  let fill = Array.copy start in
  Array.iteri (fun i ((x0, y0, z0), (x1, y1, z1)) ->
    for z = z0 to z1 do for y = y0 to y1 do for x = x0 to x1 do
      let c = (z * ny + y) * nx + x in
      idx.(fill.(c)) <- i; fill.(c) <- fill.(c) + 1
    done done done) ranges;
  { ug_lo = !lo; ug_size = size; ug_n = !n;
    ug_start = start; ug_idx = idx; ug_boxes = boxes }
let uv_grid_query g lo hi pad =
  let (nx, ny, nz) = g.ug_n in
  let cell_of v lo c n =
    let k = (v -. lo) /. c in
    if k < 0. then 0 else if k >= float_of_int n then n - 1
    else int_of_float k in
  let coord p =
    (cell_of p.x g.ug_lo.x (g.ug_size.x /. float_of_int nx) nx,
     cell_of p.y g.ug_lo.y (g.ug_size.y /. float_of_int ny) ny,
     cell_of p.z g.ug_lo.z (g.ug_size.z /. float_of_int nz) nz) in
  let overlap =
    not (hi.x < g.ug_lo.x -. pad
         || g.ug_lo.x +. g.ug_size.x < lo.x -. pad
         || hi.y < g.ug_lo.y -. pad
         || g.ug_lo.y +. g.ug_size.y < lo.y -. pad
         || hi.z < g.ug_lo.z -. pad
         || g.ug_lo.z +. g.ug_size.z < lo.z -. pad) in
  if not overlap then []
  else begin
    let low = sub lo (v3 pad pad pad) in
    let (x0, y0, z0) = coord low in
    let (x1, y1, z1) = coord (add hi (v3 pad pad pad)) in
    let seen = Array.make (Array.length g.ug_boxes) false in
    let out = ref [] in
    for z = z0 to z1 do for y = y0 to y1 do
      let c = (z * ny + y) * nx + x0 in
      for k = g.ug_start.(c) to g.ug_start.(c + (x1 - x0) + 1) - 1 do
        let i = g.ug_idx.(k) in
        if not seen.(i) then begin
          seen.(i) <- true;
          let (a, b) = g.ug_boxes.(i) in
          if a.x -. pad <= hi.x && b.x >= low.x
             && a.y -. pad <= hi.y && b.y >= low.y
             && a.z -. pad <= hi.z && b.z >= low.z
          then out := i :: !out
        end
      done
    done done;
    List.sort compare !out
  end

(* upstream uv.rt Near: nearest soup triangle to a point, and the
   (u, v) barycentric extrapolation on it *)
type uv_near = {
  un_s : uv_soup;
  mutable un_g : uv_grid option;
  mutable un_eps : float;
}
let uv_near_new s = { un_s = s; un_g = None; un_eps = 0. }
let uv_near_on near j q =
  let s = near.un_s in
  let p0 = uv_soup_get s j and p1 = uv_soup_get s (j + 1)
  and p2 = uv_soup_get s (j + 2) in
  let e = sub p1 p0 and f = sub p2 p0 and d = sub q p0 in
  let m0 = cross e f in
  let m = mul m0 (1. /. max (len2 m0) 1e-300) in
  let v = dot (cross d f) m and w = dot (cross e d) m in
  let u0 = uv_soup_get s (j + 3) and u1 = uv_soup_get s (j + 4)
  and u2 = uv_soup_get s (j + 5) in
  add (add (mul u0 (1. -. v -. w)) (mul u1 v)) (mul u2 w)
let uv_near_at near q =
  (match near.un_g with
   | Some _ -> ()
   | None ->
       let s = near.un_s in
       let boxes = ref [] in
       let i = ref 0 in
       while !i < Array.length s do
         let a = uv_soup_get s !i and b = uv_soup_get s (!i + 1)
         and c = uv_soup_get s (!i + 2) in
         boxes := (vmin a (vmin b c), vmax a (vmax b c)) :: !boxes;
         i := !i + 6
       done;
       let g = uv_grid_new (Array.of_list (List.rev !boxes)) in
       near.un_eps <- max (len g.ug_size *. 2e-6) 1e-300;
       near.un_g <- Some g);
  let g = match near.un_g with Some g -> g | None -> assert false in
  let pad = ref near.un_eps and best = ref (1e300, 0) in
  while fst !best > !pad && !pad < 1e300 do
    List.iter (fun j0 ->
      let j = j0 * 6 in
      let d = point_tri_dist q (uv_soup_get near.un_s j)
                (uv_soup_get near.un_s (j + 1))
                (uv_soup_get near.un_s (j + 2)) in
      if d < fst !best then best := (d, j))
      (uv_grid_query g q q !pad);
    pad := !pad *. 4.
  done;
  snd !best
(* upstream Near::look: (u, v) of the 3 corners at out[at..at+2],
   appended; gives the soup place the middle was found at *)
let uv_near_look near corners =
  let mid = mul (add (add corners.(0) corners.(1)) corners.(2))
              (1. /. 3.) in
  let j = uv_near_at near mid in
  let t = uv_near_on near j mid in
  let out = Array.make 3 zero in
  for i = 0 to 2 do
    let q = corners.(i) in
    let i2 = uv_near_at near (lerp q mid 0.02) in
    let o = uv_near_on near i2 q and far = uv_near_on near j q in
    (* one that is on another piece of the picture goes with
       the middle *)
    let o = if len2 (sub o far) > len2 (sub far t) *. 4. +. 1e-18
            then far else o in
    let k = 1e7 in
    out.(i) <- v3 (Float.round (o.x *. k) /. k)
                  (Float.round (o.y *. k) /. k) o.z
  done;
  (j, out)

(* upstream Mesh::soup: this mesh's triangles as More::uv has
   them, looked up on soup [s] (empty: zero UVs). Most triangles
   are the ones the UVs came on, in the same order; others are
   searched for. *)
let uv_soup_regen m s =
  let vs, tidx = tri_idx m in
  let nt = Array.length tidx / 3 in
  let out = Array.make (nt * 6) zero in
  let near = uv_near_new s in
  (* exact-corner hash: reordered-but-identical triangles
     (cleanup after load) hit here instead of the near
     search, which is quadratic on large loaded meshes *)
  let exact = ref None in
  let exact_find corners =
    let tbl = match !exact with
      | Some t -> t
      | None ->
          let t = Hashtbl.create 4096 in
          let i = ref 0 in
          while !i + 5 < Array.length s do
            let a = s.(!i) and b = s.(!i + 1) and c = s.(!i + 2) in
            Hashtbl.replace t
              (a.x, a.y, a.z, b.x, b.y, b.z, c.x, c.y, c.z) !i;
            i := !i + 6
          done;
          exact := Some t; t in
    let a = corners.(0) and b = corners.(1) and c = corners.(2) in
    Hashtbl.find_opt tbl
      (a.x, a.y, a.z, b.x, b.y, b.z, c.x, c.y, c.z) in
  let j = ref 0 in
  for ti = 0 to nt - 1 do
    let at = ti * 6 in
    let corners = [| vs.(tidx.(ti * 3)); vs.(tidx.(ti * 3 + 1));
                     vs.(tidx.(ti * 3 + 2)) |] in
    out.(at) <- corners.(0); out.(at + 1) <- corners.(1);
    out.(at + 2) <- corners.(2);
    let same =
      Array.length s > 0
      && (let ok = ref true in
          for i = 0 to 2 do
            if uv_soup_get s (!j + i) <> corners.(i) then ok := false
          done; !ok) in
    if Array.length s = 0 || same then begin
      out.(at + 3) <- uv_soup_get s (!j + 3);
      out.(at + 4) <- uv_soup_get s (!j + 4);
      out.(at + 5) <- uv_soup_get s (!j + 5)
    end else begin
      match exact_find corners with
      | Some found ->
          j := found;
          out.(at + 3) <- uv_soup_get s (found + 3);
          out.(at + 4) <- uv_soup_get s (found + 4);
          out.(at + 5) <- uv_soup_get s (found + 5)
      | None ->
          let (found, uvs) = uv_near_look near corners in
          j := found;
          out.(at + 3) <- uvs.(0); out.(at + 4) <- uvs.(1);
          out.(at + 5) <- uvs.(2)
    end;
    j := !j + 6
  done;
  out

(* upstream Mesh::uvs: (u, v, 1) of each corner of each triangle,
   zero where it has none; empty for a part without UVs *)
let uv_soup_corners m s =
  if Array.length s = 0 then [||]
  else begin
    let all = uv_soup_regen m s in
    Array.init (Array.length all / 6 * 3)
      (fun i -> all.(i / 3 * 6 + 3 + i mod 3))
  end

(* upstream Mesh::uv_with: takes the UVs of [b], about to join
   [a]. Where one of the two has none, its triangles say so
   (zero (u, v, 0) corners). None only when neither has UVs. *)
let uv_soup_with a sa b sb =
  if Array.length sa = 0 && Array.length sb = 0 then None
  else Some (Array.append (uv_soup_regen a sa) (uv_soup_regen b sb))

(* a fresh soup from per-corner (u, v) aligned with tri_idx order
   (load OBJ vt / unwrap output before any boolean) *)
let uv_soup_of_corners m uvs =
  let vs, tidx = tri_idx m in
  let nt = Array.length tidx / 3 in
  if Array.length uvs <> nt * 3 then None
  else Some (Array.init (nt * 6) (fun i ->
    let ti = i / 6 and k = i mod 6 in
    if k < 3 then vs.(tidx.(ti * 3 + k))
    else let (u, v) = uvs.(ti * 3 + (k - 3)) in v3 u v 1.))

(* upstream hold/drape: before the points move, corner numbers
   in place of the points; after, the points as they are now *)
let uv_soup_hold m s =
  if Array.length s = 0 then s
  else begin
    let out = uv_soup_regen m s in
    let _, tidx = tri_idx m in
    Array.iteri (fun i _ ->
      if i mod 6 < 3 then
        out.(i) <- v3 (float_of_int tidx.(i / 6 * 3 + i mod 3))
                      (float_of_int tidx.(i / 6 * 3 + i mod 3))
                      (float_of_int tidx.(i / 6 * 3 + i mod 3))) out;
    out
  end
let uv_soup_drape m held =
  if Array.length held = 0 then held
  else begin
    let vs, _ = tri_idx m in
    Array.mapi (fun i p ->
      if i mod 6 < 3 then
        let k = int_of_float p.x in
        if k >= 0 && k < Array.length vs then vs.(k) else zero
      else p) held
  end
(* soup carried across a vertex transform of the same faces:
   hold on the old mesh, drape on the new (upstream transform) *)
let uv_soup_xform old_m s new_m =
  if Array.length s = 0 then s
  else uv_soup_drape new_m (uv_soup_hold old_m s)

external even_triangles : v3 array -> int array -> int array -> int array -> int
  = "caml_eval_even_triangles"

(* The lean triangulation splits convex outlines in halves. The kernel then
   removes redundant vertices and improves diagonals in the affected fans. *)
let even_idx m =
  let verts, triangles = triangulate ~lean:true m in
  let corners = Array.make (3 * List.length triangles) 0 in
  List.iteri (fun i (a, b, c) ->
    let j = 3 * i in
    corners.(j) <- a;
    corners.(j + 1) <- b;
    corners.(j + 2) <- c) triangles;
  let face_idx, face_offsets = flat_faces m in
  let used = even_triangles verts corners face_idx face_offsets in
  verts, (if used = Array.length corners then corners else Array.sub corners 0 used)
(* ---- even_mesh (mesh.rt): lean triangulate + Flats settling ---- *)

let tri_normal a b c = cross (sub b a) (sub c a)

let angle_at c a b =
  let a = sub a c and b = sub b c in
  (dot a b, len (cross a b))

type flats = {
  fvs : v3 array;
  fof : int array;   (* corner each half-edge starts at, -1 none *)
  ftwin : int array;
  fup : v3 array;
}

let next_h h = if h mod 3 = 2 then h - 2 else h + 1

let flats_at m h = m.fvs.(m.fof.(h))

let flats_wide m h p =
  let a = next_h h in
  tri_normal p (flats_at m a) (flats_at m (next_h a))

let flats_level m h g =
  dot m.fup.(h / 3) m.fup.(g / 3) > 1. -. 1e-11

let flats_join m x y =
  if x >= 0 then m.ftwin.(x) <- y;
  if y >= 0 then m.ftwin.(y) <- x

let flats_link m =
  let n = Array.length m.fof in
  let cap = ref 1 in
  while !cap < 2 * n do cap := !cap * 2 done;
  let tab = Array.make !cap (-1) in
  let mask = !cap - 1 in
  for h = 0 to n - 1 do
    let a = m.fof.(h) and b = m.fof.(next_h h) in
    List.iter (fun (a, b, back) ->
      let key = Int64.mul
          (Int64.logor (Int64.shift_left (Int64.of_int a) 32)
             (Int64.of_int b)) 0x9E3779B97F4A7C15L in
      let i = ref (Int64.to_int
                     (Int64.shift_right_logical key 32) land mask) in
      let g = ref tab.(!i) in
      while !g >= 0
            && (m.fof.(!g) <> a || m.fof.(next_h !g) <> b) do
        i := (!i + 1) land mask;
        g := tab.(!i)
      done;
      if not back then tab.(!i) <- h
      else if !g >= 0 && a <> b && m.ftwin.(!g) < 0 then
        flats_join m !g h)
      [(a, b, false); (b, a, true)]
  done

let flats_fan m g =
  let out = ref [] in
  let h = ref g in
  let ok = ref false in
  while !h >= 0 && not !ok do
    out := !h :: !out;
    h := m.ftwin.(next_h (next_h !h));
    if !h = g then ok := true
  done;
  if !ok then Some (List.rev !out) else None

let flats_drop m fan =
  let p = flats_at m (List.hd fan) in
  let ends = [| p; p |] in
  let n = ref 0 in
  List.iter (fun h ->
    if not (flats_level m h m.ftwin.(h)) then begin
      ends.(!n mod 2) <- flats_at m (next_h h);
      incr n
    end) fan;
  let (x, y) = angle_at p ends.(0) ends.(1) in
  if List.length fan >= 3
     && not (!n > 0 && (!n <> 2 || y > -1e-7 *. x)) then begin
    let done_ = ref false in
    List.iter (fun h ->
      if not !done_ then begin
        let g = m.ftwin.(h) in
        let w = flats_at m (next_h h) in
        if (!n = 0 || not (flats_level m h g))
           && List.for_all (fun f ->
                f = h || f = next_h g
                || dot (norm (flats_wide m f w)) m.fup.(f / 3) > 0.5)
                fan
        then begin
          let to_ = m.fof.(next_h h) in
          List.iter (fun f -> m.fof.(f) <- to_) fan;
          List.iter (fun h ->
            let a = next_h h and b = next_h (next_h h) in
            flats_join m m.ftwin.(a) m.ftwin.(b);
            List.iter (fun h -> m.fof.(h) <- -1) [h; a; b])
            [h; g];
          done_ := true
        end
      end) fan
  end

let flats_turn m h todo =
  let g = m.ftwin.(h) in
  if g >= 0 && m.fof.(h) >= 0 then begin
    let p = m.fup.(h / 3) and q = m.fup.(g / 3) in
    if flats_level m h g || p = zero || q = zero then begin
      let h1 = next_h h and g1 = next_h g in
      let h2 = next_h h1 and g2 = next_h g1 in
      let a = flats_at m h and b = flats_at m g in
      let c = flats_at m h2 and d = flats_at m g2 in
      let mm = if p = zero then q else p in
      let ((s, x), (t, y)) = (angle_at c a b, angle_at d a b) in
      let s = s *. y and t = t *. x in
      let e = 1e-6 *. (abs_float s +. abs_float t +. x *. y) in
      if s +. t <= e then begin
        let k = len (sub d c) in
        if (s +. t < -.e || k < len (sub b a) *. (1. -. 1e-6))
           && min (dot (flats_wide m h d) mm)
                (dot (flats_wide m g c) mm) > 1e-9 *. k *. k
        then begin
          m.fup.(h / 3) <- mm;
          m.fup.(g / 3) <- mm;
          let x = m.ftwin.(g1) and y = m.ftwin.(h1) in
          m.fof.(h1) <- m.fof.(g2);
          m.fof.(g1) <- m.fof.(h2);
          flats_join m h x;
          flats_join m g y;
          flats_join m h1 g1;
          List.iter (fun h -> todo := h :: !todo) [h; h2; g; g2]
        end
      end
    end
  end

let flats_settle m todo =
  let left = ref (16 * Array.length m.fof) in
  let rec go = function
    | [] -> ()
    | h :: rest ->
        if !left > 0 then begin
          decr left;
          let todo = ref rest in
          flats_turn m h todo;
          go !todo
        end in
  go todo

let even_tris vs ts near =
  let out = ref [] in
  let of_list = ref [] in
  let up_list = ref [] in
  let todo = ref [] in
  let of_len = ref 0 in
  List.iter (fun (a, b, c) ->
    if near.(a) || near.(b) || near.(c) then begin
      let (x, y) = angle_at vs.(a) vs.(b) vs.(c) in
      let flat = y <= 1e-6 *. (abs_float x +. y) in
      up_list := (if flat then zero
                  else norm (tri_normal vs.(a) vs.(b) vs.(c)))
                 :: !up_list;
      List.iter (fun v ->
        if flat then
          todo := !of_len :: !todo;
        incr of_len;
        of_list := v :: !of_list) [a; b; c]
    end else out := (a, b, c) :: !out) ts;
  let of_arr = Array.of_list (List.rev !of_list) in
  let m = { fvs = vs; fof = of_arr;
            ftwin = Array.make (Array.length of_arr) (-1);
            fup = Array.of_list (List.rev !up_list) } in
  flats_link m;
  (* todo half-edges were recorded against the growing list in
     reverse; upstream pushes them in order, settle pops *)
  flats_settle m !todo;
  for h = 0 to Array.length of_arr - 1 do
    let v = of_arr.(h) in
    if v >= 0 && near.(v) then begin
      near.(v) <- false;
      match flats_fan m h with
      | Some fan -> flats_drop m fan
      | None -> ()
    end
  done;
  let todo = ref [] in
  for h = 0 to Array.length of_arr - 1 do
    if h < m.ftwin.(h) then todo := h :: !todo
  done;
  flats_settle m !todo;
  let rest = ref [] in
  for i = 0 to Array.length of_arr / 3 - 1 do
    if of_arr.(3 * i) >= 0 then
      rest := (of_arr.(3 * i), of_arr.(3 * i + 1),
               of_arr.(3 * i + 2)) :: !rest
  done;
  List.rev !out @ List.rev !rest

let lean_triangulate (m : mesh) =
  let ws = splits m in
  let out = ref [] in
  List.iteri (fun fi f ->
    let w = ws.(fi) in
    let k = List.length f in
    if k < 3 then ()
    else if k = 3 then
      (match f with [a; b; c] -> out := (a, b, c) :: !out | _ -> ())
    else if w = 1 || w = 2 || w = flat_split then begin
      let (t1, t2) = quad_halves f
          (if w = flat_split then 1 else w) in
      out := t1 :: !out;
      out := t2 :: !out
    end else begin
      let n = face_normal m f in
      let (convex, _) = convexity_in m f n in
      if convex then begin
        (* halved again and again: as even as can be *)
        let a = Array.of_list f in
        let todo = ref [(0, k - 1)] in
        while !todo <> [] do
          let (i, j) = List.hd !todo in
          todo := List.tl !todo;
          let mid = (i + j) / 2 in
          if mid > i then begin
            out := (a.(i), a.(mid), a.(j)) :: !out;
            todo := (i, mid) :: !todo;
            todo := (mid, j) :: !todo
          end
        done
      end else ear_clip m f out
    end) m.faces;
  (m.verts, List.rev !out)

let even_mesh (m : mesh) =
  let (vs, ts) = lean_triangulate m in
  let near = Array.make (Array.length vs) false in
  let i = ref 0 in
  let any = ref false in
  let before = ref None in
  let fan = ref 0 in
  let ts_arr = Array.of_list ts in
  List.iter (fun f ->
    let good = ref true in
    for _ = 2 to List.length f - 1 do
      (match (if !i < Array.length ts_arr
              then Some ts_arr.(!i) else None), !good with
       | Some (ta, tb, tc), true ->
           let a = vs.(ta) and b = vs.(tb) and c = vs.(tc) in
           let (_, y) = angle_at a b c in
           let far = max (len2 (sub b a)) (len2 (sub c a)) in
           let limit = ref
               (if List.length f > 4 then 0.015
                else if List.length f = 4 then 1e-6 else 0.) in
           if List.length f = 3 then begin
             match !before with
             | Some (pa, pb, pc)
               when pa = ta && pc = tb && y < far *. 0.02 ->
                 let u = tri_normal a b c in
                 let v = tri_normal a vs.(pb) vs.(pc) in
                 if dot u v
                    > (1. -. 1e-11) *. len u *. len v then begin
                   incr fan;
                   limit := (if !fan > 1 then 1. else 0.)
                 end
             | _ -> fan := 0
           end;
           if y < far *. !limit then begin
             good := false;
             any := true;
             List.iter (fun v -> near.(v) <- true) f
           end
       | _ -> ());
      before := (if !i < Array.length ts_arr
                 then Some ts_arr.(!i) else None);
      incr i
    done) m.faces;
  if !any then (vs, even_tris vs ts near) else (vs, ts)
