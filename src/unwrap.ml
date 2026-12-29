(* unwrap.ml — 1:1 counterpart of upstream bob src/unwrap.rt (441 lines).
   Cut-and-pack UV unwrap copied from upstream: a piece starts as the
   largest triangle left and grows over edges that turn no more than
   [angle]; a new corner goes where the triangles around it, unfolded
   into the plane, put it on average; a triangle that would squeeze or
   stretch past LIMIT, or lie on the piece, is left for another piece.
   Pieces are squared (smallest outline box, taller than wide) and
   skyline-packed in strips of several widths, [margin] apart.
   Output: per triangle, its 3 corners then their UV places (z=1),
   in the unit square; empty if the margin leaves no room. *)

open Math

let limit = 1.25
let none = -1

type net = {
  vs : v3 array;
  ts : (int * int * int) array;
  twin : int array;          (* each half-edge's other, or none where cut *)
  uv : v3 array;             (* plane place of the corner each half-edge starts at *)
  piece : int array;         (* piece number from 1, or 0 *)
}

let next h = if h mod 3 = 2 then h - 2 else h + 1

(* Whether triangles a and b, counter-clockwise, have no more than an
   edge in common. *)
let apart a b eps =
  let beside a b =
    let rec go i =
      if i >= 3 then false
      else
        let p = a.(i) in
        let d = sub a.(if i = 2 then 0 else i + 1) p in
        let e = eps *. len d in
        Array.for_all (fun x -> (cross d (sub x p)).z <= e) b || go (i + 1)
    in go 0
  in beside a b || beside b a

let vert net h =
  let (a, b, c) = net.ts.(h / 3) in
  match h mod 3 with 0 -> a | 1 -> b | _ -> c

let at net h = net.vs.(vert net h)

(* The triangle of half-edge g laid on it: how far along its third
   corner is and how high, and how long g is. *)
let lay net g =
  let a = at net g in
  let e = sub (at net (next g)) a in
  let f = sub (at net (next (next g))) a in
  let l = len e in
  v3 (dot f e /. l) (len (cross e f) /. l) l

(* Where the third corner of the triangle across half-edge h goes
   when it is unfolded. *)
let unfold net h =
  let t = lay net net.twin.(h) in
  let p = net.uv.(next h) in
  let d = sub net.uv.(h) p in
  let x = t.x /. t.z and y = t.y /. len d in
  add p (v3 (d.x *. x -. d.y *. y) (d.y *. x +. d.x *. y) 0.)

(* Whether the triangle of half-edge h lies in the plane at u without
   too much change. *)
let fits net h u =
  let l = lay net h in
  let s = mul (sub u.(1) u.(0)) (1. /. l.z) in
  let t = mul (sub (sub u.(2) u.(0)) (mul s l.x)) (1. /. l.y) in
  let m = (len2 s +. len2 t) *. 0.5 in
  let d = (cross s t).z in
  let r = sqrt (max (m *. m -. d *. d) 0.) in
  d > 0. && m +. r < limit *. limit && m -. r > 1. /. (limit *. limit)

(* The new corner c of the triangle across half-edge h, seen from all
   the triangles of piece n around it. *)
let middle net h n c near =
  let g = net.twin.(h) in
  let sum = ref c and count = ref 1. in
  for side = 0 to 1 do
    let right = side = 1 in
    let k = ref (if right then next (next g) else next g) in
    let stop = ref false in
    for _ = 1 to 64 do
      if not !stop then begin
        let j = net.twin.(!k) in
        if j = none || j / 3 = g / 3 || net.piece.(j / 3) <> 0 then
          stop := true
        else begin
          let p = next j and q = next (next j) in
          let far = if right then q else p in
          k := if right then p else q;
          let o = net.twin.(far) in
          if o <> none && net.piece.(o / 3) = n then begin
            let p = unfold net o in
            if len (sub p c) <= near then begin
              sum := add !sum p;
              count := !count +. 1.
            end
          end
        end
      end
    done
  done;
  mul !sum (1. /. !count)

let lie net k p n pos =
  net.uv.(k) <- p;
  pos.(vert net k) <- (n, p)

(* Upstream math.rt hash32, u32 wrapping: the bucket a cell lands in
   decides which already-placed triangles the overlap test sees, so
   the constants and the 32-bit wrap both matter. *)
let hash32 x =
  let x = x land 0xffffffff in
  let x = x lxor (x lsr 16) in
  let x = x * 0x7feb352d land 0xffffffff in
  let x = x lxor (x lsr 15) in
  let x = x * 0x846ca68b land 0xffffffff in
  x lxor (x lsr 16)

let along_grid x cell = int_of_float (floor (x /. cell))

(* Grows piece n from triangle [first], and gives its triangles. *)
let grow net first n cell eps cells pos =
  let got = ref [] in
  (* boundary edges of the piece so far: adding a triangle
     whose third corner already lies on the border elsewhere
     would close a hole (island not a disk), so it is left
     for another piece *)
  let border = Hashtbl.create 256 in
  let bedge a b = if a < b then (a, b) else (b, a) in
  let toggle a b =
    let k = bedge a b in
    if Hashtbl.mem border k then Hashtbl.remove border k
    else Hashtbl.replace border k () in
  let queue = Queue.create () in
  Queue.add (first * 3) queue;
  while not (Queue.is_empty queue) do
    let h = Queue.take queue in
    let start = !got = [] in
    let g = if start then h else net.twin.(h) in
    if g <> none && net.piece.(g / 3) = 0 then begin
      let w = vert net (next (next g)) in
      let l = lay net g in
      let u =
        if start then [| zero; v3 l.z 0. 0.; v3 l.x l.y 0. |]
        else begin
          let c = unfold net h in
          let near = max (abs_float l.x) l.y *. 0.6 in
          let (k, old) = pos.(w) in
          let c =
            if k = n && len (sub old c) <= near then old
            else middle net h n c near
          in
          [| net.uv.(next h); net.uv.(h); c |]
        end
      in
      let disk_ok =
        if start then true
        else begin
          let (k, _) = pos.(w) in
          if k <> n then true
          else
            let a = vert net h and b = vert net (next h) in
            Hashtbl.mem border (bedge w a)
            || Hashtbl.mem border (bedge w b)
        end in
      if disk_ok && fits net g u then begin
        let lo = vmin u.(0) (vmin u.(1) u.(2)) in
        let hi = vmax u.(0) (vmax u.(1) u.(2)) in
        let ks = ref [] in
        for y = along_grid lo.y cell to along_grid hi.y cell do
          for x = along_grid lo.x cell to along_grid hi.x cell do
            ks := (hash32 (x lxor hash32 y)
                   land (Array.length cells - 1)) :: !ks
          done
        done;
        let clear =
          List.for_all (fun k ->
            List.for_all (fun t ->
              net.piece.(t) <> n
              || apart u [| net.uv.(t * 3); net.uv.(t * 3 + 1);
                            net.uv.(t * 3 + 2) |] eps)
              cells.(k)) !ks
        in
        if clear then begin
          net.piece.(g / 3) <- n;
          let (ta, tb, tc) = net.ts.(g / 3) in
          toggle ta tb; toggle tb tc; toggle tc ta;
          got := g / 3 :: !got;
          List.iter (fun k -> cells.(k) <- g / 3 :: cells.(k)) !ks;
          let k = ref g in
          for i = 0 to 2 do
            lie net !k u.(i) n pos;
            if !k <> g || start then Queue.add !k queue;
            k := next !k
          done
        end
      end
    end
  done;
  List.rev !got

let along p d = v3 (dot p d) (cross d p).z 0.

let extent ps =
  match ps with
  | [] -> (zero, zero)
  | p :: rest ->
    List.fold_left (fun (lo, hi) p -> (vmin lo p, vmax hi p)) (p, p) rest

(* Turns the piece of triangles [got] so that the box around it is
   small, and higher than wide, with its corner at 0. Gives the size
   of the box. *)
let square net got =
  let ps = ref [] and qs = ref [] in
  List.iter (fun t ->
    for h = t * 3 to t * 3 + 2 do
      let o = net.twin.(h) in
      let p = net.uv.(h) and q = net.uv.(next h) in
      if o = none || net.piece.(o / 3) <> net.piece.(t)
         || len (sub p net.uv.(next o)) +. len (sub q net.uv.(o)) > 0.
      then begin ps := p :: !ps; qs := q :: !qs end
    done) got;
  let ps = Array.of_list (List.rev !ps) in
  let qs = Array.of_list (List.rev !qs) in
  let best = ref (1e300, zero) in
  let i = ref 0 in
  while !i < Array.length ps do
    let d = norm (sub qs.(!i) ps.(!i)) in
    let q = Array.to_list (Array.map (fun p -> along p d) ps) in
    let (lo, hi) = extent q in
    let s = sub hi lo in
    if s.x *. s.y < fst !best *. 0.999999 then
      best := (s.x *. s.y, if s.x > s.y then v3 (-.d.y) d.x 0. else d);
    i := !i + (Array.length ps / 64) + 1
  done;
  let d = snd !best in
  let q = Array.to_list (Array.map (fun p -> along p d) ps) in
  let (lo, hi) = extent q in
  List.iter (fun t ->
    for h = t * 3 to t * 3 + 2 do
      net.uv.(h) <- sub (along net.uv.(h) d) lo
    done) got;
  sub hi lo

(* How high something [wide] lies on the outline from its i-th place
   on, the first one beyond it, and the height of the last one below
   it. *)
let level sky i wide =
  let end_ = (fst sky.(i) +. wide) *. (1. -. 1e-12) in
  let y = ref 0. and low = ref 0. and j = ref i in
  while !j < Array.length sky && fst sky.(!j) < end_ do
    low := snd sky.(!j);
    y := max !y !low;
    incr j
  done;
  (!y, !j, !low)

(* Puts boxes of the sizes in [size], in [order] and [pad] larger each
   way, into a strip [wide]: each upright or lying, where its top is
   lowest. [at] gets their corners, with z 1 where one lies. Gives
   how far they reach. *)
let pack size order pad wide at_ =
  let sky = ref [| (0., 0.) |] in
  let reach = ref 0. in
  List.iter (fun b ->
    let s = add size.(b) (v3 pad pad pad) in
    let laid i =
      if i mod 2 = 0 then v3 s.x s.y 0. else v3 s.y s.x 1.
    in
    let best = ref (1e300, 0) in
    for i = 0 to Array.length !sky * 2 - 1 do
      let s = laid i in
      let (y0, _, _) = level !sky (i / 2) s.x in
      let y = y0 +. s.y in
      if y < fst !best && (i < 2 || fst (!sky).(i / 2) +. s.x <= wide)
      then best := (y, i)
    done;
    let s = laid (snd !best) in
    let from = snd !best / 2 in
    let (y, to_, last) = level !sky from s.x in
    let x = fst (!sky).(from) in
    at_.(b) <- v3 x y s.z;
    reach := max !reach (max (x +. s.x) (y +. s.y) -. pad);
    let next_sky = ref [] in
    Array.iteri (fun i l ->
      if i = from then next_sky := (x, y +. s.y) :: !next_sky;
      if i < from || i >= to_ then next_sky := l :: !next_sky;
      if i + 1 = to_ && x +. s.x < wide then
        next_sky := (x +. s.x, last) :: !next_sky) !sky;
    sky := Array.of_list (List.rev !next_sky)) order;
  !reach

(* Upstream sort_order is stable (insertion/radix): equal keys keep
   index order. Array.sort is not stable, and ties are the norm here
   (equal-area triangles, equal-height pieces), so break ties by
   index — that decides piece creation and packing order. *)
let sort_order keys =
  let idx = Array.init (Array.length keys) (fun i -> i) in
  Array.sort (fun a b ->
    let c = compare keys.(a) keys.(b) in
    if c <> 0 then c else compare a b) idx;
  idx

(* The UVs of m, in the unit square: cut where it turns more than
   [angle] degrees, the pieces [margin] apart. Empty if that leaves
   them no room. *)
let unwrap (m : Mesh.mesh) angle margin =
  let (vs, ts_list) = Mesh.tri_mesh m in
  let ts = Array.of_list ts_list in
  let n = Array.length ts in
  (* Upstream takes extent of the tri_mesh vertices, not the mesh bbox. *)
  let (lo, hi) = extent (Array.to_list vs) in
  let long = len (sub hi lo) in
  let net = { vs; ts;
              twin = Array.make (n * 3) none;
              uv = Array.make (n * 3) (v3 0. 0. 1.);
              piece = Array.make n 0 } in
  let keys = Array.make (n * 3) (0, 0) in
  let dir = Array.make n zero in
  let area = ref 0. in
  for h = 0 to n * 3 - 1 do
    let u = vert net h and v = vert net (next h) in
    keys.(h) <- (min u v, max u v);
    if h mod 3 = 0 then begin
      let p = at net h in
      let d = cross (sub (at net (next h)) p)
                    (sub (at net (next (next h))) p) in
      area := !area +. len d *. 0.5;
      dir.(h / 3) <- d
    end
  done;
  let order = sort_order keys in
  let tight = cos (angle *. pi /. 180.) -. 1e-9 in
  let tiny = long *. long *. 1e-10 in
  let i = ref 0 in
  while !i < Array.length order do
    let g = order.(!i) in
    let j = ref (!i + 1) in
    while !j < Array.length order && keys.(order.(!j)) = keys.(g) do
      incr j
    done;
    if !j - !i = 2 then begin
      let h = order.(!i + 1) in
      let a = dir.(g / 3) and b = dir.(h / 3) in
      if vert net g <> vert net h
         && min (len a) (len b) > tiny
         && dot a b >= tight *. len a *. len b
      then begin net.twin.(g) <- h; net.twin.(h) <- g end
    end;
    i := !j
  done;
  (* Largest triangle first; rounded, so that it does not matter
     where the part is. *)
  let tkeys = Array.map (fun d ->
    -. Float.round (len d /. (long *. long) *. 1e7)) dir in
  let room_for = ref 64 in
  while !room_for < n do room_for := !room_for * 2 done;
  let cells = Array.make !room_for [] in
  let cell = max (sqrt (!area /. float_of_int (max n 1)) *. 2.)
                 (long /. 64.) in
  let pos = Array.make (Array.length vs) (0, zero) in
  let size = ref [] in
  Array.iter (fun t ->
    if net.piece.(t) = 0 && len dir.(t) > tiny then begin
      let got = grow net t (List.length !size + 1) cell
                     (long *. 1e-9) cells pos in
      size := square net got :: !size
    end) (sort_order tkeys);
  let size = Array.of_list (List.rev !size) in
  (* The highest first, in strips of several widths. *)
  let widest = ref 0. in
  let skeys = Array.map (fun s ->
    widest := max !widest s.x; -. s.y) size in
  let order = Array.to_list (sort_order skeys) in
  let at_ = Array.make (Array.length size) zero in
  let pad = ref 0. and reach = ref 0. in
  let more = ref true in
  let count = sqrt (float_of_int (Array.length size)) in
  let empty = ref false in
  while !more do
    if !pad *. count > sqrt !area *. 50. || margin *. count >= 1.
    then begin empty := true; more := false end
    else begin
      pad := margin *. !reach *. 1.0005;
      let best = ref (1e300, 0.) in
      for k = 0 to 12 do
        let wide =
          if k > 11 then snd !best
          else max (!widest +. !pad)
                 ((sqrt !area +. !pad *. count)
                  *. (float_of_int k *. 0.06 +. 0.9))
        in
        reach := pack size order !pad wide at_;
        if !reach < fst !best then best := (!reach, wide)
      done;
      more := !pad < margin *. !reach
    end
  done;
  if !empty then []
  else begin
    let out = ref [] in
    for i = n * 6 - 1 downto 0 do
      let h = i / 6 * 3 + i mod 3 in
      let k = net.piece.(i / 6) in
      let p = net.uv.(h) in
      out := (if i mod 6 < 3 then at net h
              else if k = 0 then p
              else begin
                let a = at_.(k - 1) and s = size.(k - 1) in
                let p = if a.z > 0. then v3 (s.y -. p.y) p.x 0. else p in
                let p = mul (add p a) (1. /. !reach) in
                v3 p.x p.y 1.
              end) :: !out
    done;
    !out
  end
