(* inset.ml — 1:1 counterpart of upstream bob src/inset.rt (359 lines).
   The flat sides of a part, each of all its faces in one plane, and
   their outlines; and inset(): borders on them, and the faces
   inside raised or sunk. corner/crosses/close copied from ops.rt,
   pierced from csg.rt, perp from math.rt (build order puts this
   module before ops). inset_faces returns (mesh, error option)
   where upstream mutates and returns Result. *)

open Math

type p2 = float * float

(* upstream math.rt perp *)
let perp n =
  if abs_float n.x < 0.9 then norm (cross n (v3 1. 0. 0.))
  else norm (cross n (v3 0. 1. 0.))

(* upstream mesh.rt face_normal (Newell) *)
let face_normal (m : Mesh.mesh) f =
  let a = Array.of_list f and k = Array.length (Array.of_list f) in
  let n = ref zero in
  for i = 0 to k - 1 do
    let p = m.Mesh.verts.(a.(i)) in
    let q = m.Mesh.verts.(a.((i+1) mod k)) in
    n := { x = !n.x +. (p.y -. q.y) *. (p.z +. q.z);
           y = !n.y +. (p.z -. q.z) *. (p.x +. q.x);
           z = !n.z +. (p.x -. q.x) *. (p.y +. q.y) }
  done;
  norm !n

(* Whether sel picks a face with the normal n; "" picks each one. *)
let picked sel n =
  if sel = "" then true
  else begin
    let along = match sel with
      | "all" -> 1.
      | "top" -> n.z
      | "bottom" -> -.n.z
      | "left" -> -.n.x
      | "right" -> n.x
      | "front" -> -.n.y
      | "back" -> n.y
      | "sides" | "side" -> 1. -. abs_float n.z
      | _ -> 0. in
    along > 0.7 && len2 n > 0.
  end

(* A half-edge along the outline of a flat side: its start, the next
   one along the outline, its side, and the same edge on the side
   beside it. Start and side are -1 if unused. *)
type rim = { mutable r0 : int; mutable r1 : int;
             mutable r2 : int; mutable r3 : int }

(* The half-edges of the faces that sel picks, "" for each one, with
   their flat sides and the same edges beside them; and whether
   every edge is between two faces running along it opposite ways.
   An edge that is not has the last half-edge beside it. *)
let half_edges (m : Mesh.mesh) sel =
  let e = ref [] in
  let norms = ref [] in
  List.iteri (fun fi f ->
    let n = face_normal m f in
    norms := n :: !norms;
    if picked sel n then begin
      let b = List.length !e in
      let a = Array.of_list f in
      let k = Array.length a in
      for j = 0 to k - 1 do
        e := { r0 = a.(j); r1 = b + ((j+1) mod k); r2 = fi; r3 = 0 } :: !e
      done
    end) m.Mesh.faces;
  let e = Array.of_list (List.rev !e) in
  let norms = Array.of_list (List.rev !norms) in
  let nh = Array.length e in
  let side = Array.init (List.length m.Mesh.faces) (fun i -> i) in
  let rec find i =
    if side.(i) = i then i
    else (side.(i) <- find side.(i); side.(i)) in
  let tbl = Hashtbl.create 256 in
  Array.iteri (fun h r ->
    let p = r.r0 and q = e.(r.r1).r0 in
    let key = if p < q then (p, q) else (q, p) in
    let lst = try Hashtbl.find tbl key with Not_found -> [] in
    Hashtbl.replace tbl key (h :: lst)) e;
  let ok = ref true in
  Hashtbl.iter (fun _ lst ->
    match lst with
    | [a; b] when e.(a).r0 <> e.(b).r0 ->
      e.(a).r3 <- b; e.(b).r3 <- a;
      if dot norms.(e.(a).r2) norms.(e.(b).r2) > 1. -. 1e-9 then
        side.(find e.(a).r2) <- find e.(b).r2
    | _ ->
      ok := false;
      List.iter (fun h -> e.(h).r3 <- nh) lst) tbl;
  Array.iter (fun r -> r.r2 <- find r.r2) e;
  let e = Array.append e [| { r0 = -1; r1 = nh; r2 = -1; r3 = nh } |] in
  (e, !ok)

(* The next half-edge that leaves the start of h, turning over h. *)
let around e h = e.(e.(h).r3).r1

(* The edge from the start to the end of h. *)
let along (m : Mesh.mesh) e h =
  sub m.Mesh.verts.(e.(e.(h).r1).r0) m.Mesh.verts.(e.(h).r0)

(* The next edge between two sides after h, along the outline of
   the side of h. *)
let next_rim e h =
  let k = ref e.(h).r1 in
  while e.(!k).r2 = e.(e.(!k).r3).r2 do k := around e !k done;
  !k

(* Whether the start of h is a point along a straight edge between
   two sides. *)
let straight (m : Mesh.mesh) e h =
  let c = next_rim e e.(h).r3 in
  c <> h && next_rim e e.(c).r3 = h
  && dot (norm (along m e h)) (norm (along m e c)) < 1e-12 -. 1.

let zeros n = Array.make n zero

(* The outlines of the flat sides of a closed solid, and the sides'
   normals. A point along a straight edge between two sides is
   left out. *)
let flat_sides (m : Mesh.mesh) =
  let (e, ok) = half_edges m "" in
  if not ok then None
  else begin
    let nh = Array.length e - 1 in
    let norms = zeros (List.length m.Mesh.faces) in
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

(* upstream ops.rt corner *)
let corner (p : p2 array) i =
  let n = Array.length p in
  let (ax, ay) = p.((i + n - 1) mod n) in
  let (bx, by) = p.(i) in
  let (cx, cy) = p.((i + 1) mod n) in
  let (x1, y1, x2, y2) = (ax -. bx, ay -. by, cx -. bx, cy -. by) in
  let l1 = sqrt (x1 *. x1 +. y1 *. y1) in
  let l2 = sqrt (x2 *. x2 +. y2 *. y2) in
  ((bx, by), (x1 /. l1, y1 /. l1), (x2 /. l2, y2 /. l2), l1, l2)

(* upstream ops.rt crosses: whether two sides of a ring cross, or
   one doubles back along the side before it. *)
let crosses (p : p2 list) =
  let p = Array.of_list p and n = List.length p in
  let found = ref false in
  let i = ref 0 in
  while !i < n && not !found do
    let (_, u1, u2, _, _) = corner p !i in
    if abs_float (fst u1 *. snd u2 -. snd u1 *. fst u2) < 1e-12
       && fst u1 *. fst u2 +. snd u1 *. snd u2 > 0.
    then found := true
    else begin
      let j = ref (!i + 2) in
      if !j < n then begin
        let a = p.(!i) and b = p.(!i + 1) in
        let c = ref p.(!j) in
        let s = ref (Csg.cross2 a b !c) in
        while !j < n && not !found do
          let d = p.(if !j + 1 < n then !j + 1 else 0) in
          let t = Csg.cross2 a b d in
          if ((!s > 0. && t < 0.) || (!s < 0. && t > 0.))
             && (!i > 0 || !j + 1 < n) && Csg.seg_cross a b !c d
          then found := true;
          c := d; s := t; incr j
        done
      end
    end;
    incr i
  done;
  !found

(* upstream mesh.rt point_in_tri *)
let point_in_tri p a b c n =
  let left u v = dot (cross (sub v u) (sub p u)) n >= 0. in
  left c a && left a b && left b c

(* upstream csg.rt pierced: any edge through a face (brute force
   with bbox pruning instead of the grid). *)
let pierced (m : Mesh.mesh) =
  let (vs, ts) = Mesh.tri_mesh m in
  let tris = List.map (fun (a,b,c) -> (vs.(a), vs.(b), vs.(c))) ts in
  let hit = ref false in
  List.iter (fun (a,b,c) ->
    if not !hit then
      List.iter (fun (p,q) ->
        if not !hit then begin
          let d = sub q p in
          List.iter (fun (x,y,z) ->
            if not !hit
               && Csg.boxes_overlap (vmin p q) (vmax p q)
                    (vmin x (vmin y z)) (vmax x (vmax y z)) 0.
            then begin
              let n = cross (sub y x) (sub z x) in
              let denom = dot d n in
              if abs_float denom > 1e-10 *. len d *. len n then begin
                let t = dot (sub x p) n /. denom in
                if t > 1e-9 && t < 1. -. 1e-9
                   && point_in_tri (add p (mul d t)) x y z n
                then hit := true
              end
            end) tris
        end) [(a,b); (b,c); (c,a)]) tris;
  !hit

let is_watertight (m : Mesh.mesh) = (Mesh.report m).Mesh.watertight

(* Whether the line from a to b crosses one of the first n lines. *)
let hits a b lines n =
  let rec go i = function
    | [] -> false
    | (c,d) :: tl ->
      if i >= n then false
      else Csg.seg_cross a b c d || go (i+1) tl in
  go 0 lines

(* Mutable builder standing in for upstream &mut Mesh. *)
type builder = { mutable verts : v3 list; mutable nverts : int;
                 mutable faces : int list list }

let add_vert b p =
  b.verts <- p :: b.verts; b.nverts <- b.nverts + 1; b.nverts - 1

(* upstream ops.rt close: cap the last n verts with one face. *)
let close b n =
  let base = b.nverts - n in
  b.faces <- List.init n (fun i -> base + i) :: b.faces

(* The border along the outline l, with its inner corners in
   [corners] and as the last vertices of b; false when it has no
   room. [lines] has the inner edges of the side's other outlines,
   and o is the origin of the side's plane. *)
let border (m : Mesh.mesh) b l corners lines o n amt depth =
  let x = perp n in
  let y = cross n x in
  let pts = Array.of_list (List.map (fun j ->
    let p = sub m.Mesh.verts.(j) o in (dot p x, dot p y)) l) in
  let at = ref [] and ring = ref [] and inner = ref [] in
  for k = 0 to Array.length pts - 1 do
    let (p, a, bb, _, _) = corner pts k in
    let den = 1. -. fst a *. fst bb -. snd a *. snd bb in
    if den < 2. -. 1e-12 then begin
      let t = amt /. den in
      at := k :: !at;
      ring := p :: !ring;
      inner := (fst p +. (snd a -. snd bb) *. t,
                snd p +. (fst bb -. fst a) *. t) :: !inner
    end
  done;
  let at = Array.of_list (List.rev !at) in
  let ring = Array.of_list (List.rev !ring) in
  let inner = Array.of_list (List.rev !inner) in
  let la = Array.of_list l in
  let ok = ref true in
  let v = b.nverts in
  let c = Array.length at in
  let old = List.length !lines in
  for i = 0 to c - 1 do
    let j = if i + 1 < c then i + 1 else 0 in
    let (sx, sy) = ring.(i) and (tx, ty) = ring.(j) in
    let a = inner.(i) and bb = inner.(j) in
    let (dx, dy) = (tx -. sx, ty -. sy) in
    let advance = (fst bb -. fst a) *. dx +. (snd bb -. snd a) *. dy in
    ok := !ok && advance = advance && abs_float advance <> infinity
          && advance > 1e-9 *. (dx *. dx +. dy *. dy)
          && not (hits a bb (List.rev !lines) old);
    lines := (a, bb) :: !lines;
    let d = add (add (mul x (fst a -. sx)) (mul y (snd a -. sy)))
              (mul n depth) in
    let k = ref at.(i) in
    let p = add m.Mesh.verts.(la.(!k)) d in
    corners := p :: !corners;
    ignore (add_vert b p);
    let q = ref [la.(!k)] in
    while !k <> at.(j) do
      k := !k + 1;
      if !k = Array.length la then k := 0;
      q := la.(!k) :: !q
    done;
    q := (v + i) :: (v + j) :: !q;
    b.faces <- List.rev !q :: b.faces
  done;
  !ok && c > 2 && not (crosses (Array.to_list inner))

(* The borders and the inner faces of the side with the outline
   edges hs; false without room. *)
let inset_side (m : Mesh.mesh) b e hs seen n amt depth =
  let first = b.nverts in
  let rings = ref [] in
  let lines = ref [] in
  let o = m.Mesh.verts.(e.(List.hd hs).r0) in
  let ok = ref true in
  List.iter (fun h ->
    let k = ref h in
    let l = ref [] in
    while not seen.(!k) do
      seen.(!k) <- true;
      l := e.(!k).r0 :: !l;
      k := next_rim e !k
    done;
    let l = List.rev !l in
    if l <> [] then begin
      let corners = ref [] in
      ok := !ok && border m b l corners lines o n amt depth;
      rings := List.rev !corners :: !rings
    end) hs;
  let rings = List.rev !rings in
  if not !ok || List.length rings = 1 then
    close b (b.nverts - first)
  else begin
    match Csg.triangulate_loops rings n with
    | Some caps ->
      let verts = Array.of_list (List.rev b.verts) in
      List.iter (fun cap ->
        let f = List.map (fun p ->
          let i = ref first in
          while verts.(!i) <> p do incr i done;
          !i) cap in
        b.faces <- f :: b.faces) caps
    | None -> ok := false
  end;
  !ok

(* Insets each selected flat side in its own plane; faces of one
   plane that share an edge are one side. The old boundary stays in
   place, so two adjacent sides can both get borders without a
   seam. *)
let inset_faces (m : Mesh.mesh) sel amt depth =
  if not (amt = amt && abs_float amt <> infinity) || amt <= 0.
     || not (depth = depth && abs_float depth <> infinity)
  then (m, Some "inset: expected a positive amount and a finite depth")
  else begin
    let (e, _) = half_edges m sel in
    let rims = Array.make (List.length m.Mesh.faces) [] in
    for h = 0 to Array.length e - 2 do
      let s = e.(h).r2 in
      if e.(e.(h).r3).r2 <> s then rims.(s) <- h :: rims.(s)
    done;
    Array.iteri (fun i l -> rims.(i) <- List.rev l) rims;
    let count = Array.length m.Mesh.verts in
    let area0 = Mesh.area m in
    let seen = Array.make (Array.length e) false in
    let ok = ref true in
    let b = { verts = List.rev (Array.to_list m.Mesh.verts);
              nverts = count; faces = [] } in
    let h = ref 0 in
    List.iter (fun f ->
      let n = face_normal m f in
      if picked sel n then begin
        let hs = rims.(e.(!h).r2) in
        rims.(e.(!h).r2) <- [];
        h := !h + List.length f;
        ok := !ok && (hs = [] || inset_side m b e hs seen n amt depth)
      end else
        b.faces <- f :: b.faces) m.Mesh.faces;
    let out = { Mesh.verts = Array.of_list (List.rev b.verts);
                Mesh.faces = List.rev b.faces } in
    let bad =
      if not !ok || (depth = 0. && Mesh.area out > area0 *. (1. +. 1e-6))
      then Some "inset: a flat side has no room for a border this wide; use a smaller amount"
      else if Array.length out.Mesh.verts = count
      then Some "inset: no faces match the selector"
      else if depth <> 0. && pierced out
      then Some "inset: faces intersect at this depth"
      else None in
    match bad with
    | Some _ -> (m, bad)
    | None ->
      let out =
        if depth < 0. && Mesh.volume out < 0. && is_watertight out
        then Mesh.orient out else out in
      (out, None)
  end
