(* csg.ml — counterpart of upstream bob src/csg.rt (4015 lines).
   Local boolean first (face_region / split_local / local_polys
   with RayGrid parity, merge_fragments general=true,
   split_fans for self-touching results), BSP boolean
   (merge_fragments general=false; upstream has no whole-face
   coplanar re-triangulation at either exit),
   (boolean_impl) as fallback when the local result of two
   closed inputs is not closed.  Poly with Newell normal and
   cached box, split() by plane, BSP build/invert/clip_polys,
   classify, merge_group via boundary loops of unpaired edges,
   ear clipping and convex merge following upstream.

   ---- Wiring for blender_common (upstream lang.rt settle) ----
   Collect owed pipe steps instead of booleaning each add/cut
   at once, then settle once.  Types (defined below, after op):

     type step = op * (Mesh.mesh * Mesh.uv_soup option) list * int
       (* each tool with its UV soup (upstream mat.more.uv);
          the base soup is settle/at_once's second argument *)
       (* (Union|Subtract, tools, script line) — upstream
          Step = (Op, Vec<BoxMesh>, usize), csg.rt:2984.
          Intersect is accepted in a step only so settle can
          run it in order; at_once refuses it (upstream
          intersect is never owed, lang.rt:3358: settle the
          owed steps first, then boolean_in base tool
          Intersect, tool = union_all of its at= placements).
          Prefer that upstream order: it keeps the add/cut
          batching on both sides of an intersect. *)

     val at_once : Mesh.mesh -> Mesh.uv_soup option -> step list
                   -> (Mesh.mesh * Mesh.uv_soup option) option
     val settle : Mesh.mesh -> Mesh.uv_soup option -> step list
                  -> Mesh.mesh * Mesh.uv_soup option
     val settle_loose :
       Mesh.mesh -> Mesh.uv_soup option -> step list
       -> (Mesh.mesh * Mesh.uv_soup option)
          * (Math.v3 * int * int) list
     val boolean_in : Mesh.mesh -> Mesh.mesh -> op -> Mesh.mesh
     val boolean_in_uv / boolean_uv / union_all_uv :
       (Mesh.mesh * Mesh.uv_soup option) pairs in and out;
       union_all keeps the mesh-only signature.
     val boolean_near : Mesh.mesh ref -> Mesh.mesh ->
       Mesh.mesh list -> op -> bool -> bool -> (unit, bool) result
     val union_all : Mesh.mesh list -> Mesh.mesh
     val shells : Mesh.mesh -> int

   Collection (lang.rt step_of/waits/owed, 2378-2450,
   3319-3360, tools 4073-4095):
   - Only a pipe/call chain of add/union/cut/subtract/
     difference on the SAME base part may wait, and only
     while the next statement touching that part is another
     such step on it (waits); any other read of the part,
     a user def of that name, or keep mode settles first.
     Steps stay in script order; do not sort or merge them
     in the collector — at_once re-rounds them itself.
   - One step per add/cut call.  Its tools are EVERY tool
     part of that call (cut(b, c) = cut([b, c]), a list
     argument flattened) placed at EVERY at= offset, in
     argument-then-offset order:
       tools = [ Mesh.translate tool off
                 | tool <- tool_parts; off <- at_offsets ]
     with at_offsets = [(0,0,0)] when at= is absent.  Do
     NOT union_all the tools of a step before handing them
     over, and do not fold offsets one boolean at a time:
     that is the sequential path whose face counts/WT
     overshoot (gear_train/teapot/character).  at= offsets
     are already-applied translations here; csg never sees
     the offset list itself.
   - The line is the script line of the add/cut call; it
     only drives the loose-piece note timing in settle.
   - SDF/material/loose bookkeeping stays in the caller:
     settle_loose returns the centres of one-piece union
     tools that missed (shells grew), cleared when a later
     union joins pieces, exactly lang.rt:2427-2445, each
     with the line and shell count upstream pieces() tells
     it at (line 0 = the settling statement, shells counted
     by the caller on the final mesh); the caller turns
     them into "separate pieces" notes.  A multi-piece
     tool (at= list) that misses is a scatter and sets
     nothing.

   settle m steps (lang.rt:2409-2450) is:
     match at_once m steps with
     | Some r -> r
     | None -> (* one by one, in step order *)
       for (op, ts, _line) in steps:
         (* one tool at a time is quicker only where
            boolean_near takes it: *)
         let ts = if op = Union || faces m < 4096
                  then [union_all ts] else ts in
         for t in ts: m <- boolean_in m t op
   boolean_in itself tries boolean_near (sides=false, then
   sides=true on Err true, then the tool nudged by
   1e-5/1e-4/1e-3 of its size) before boolean_try, so the
   fallback above is already the boolean_near path; the
   caller must not add its own per-tool Csg.boolean loop.
   at_once returns None when it saves nothing (fewer than
   2 steps, rounds >= steps), the base is not watertight,
   a round does not close, or a union round leaves shells
   <> 1 (a missed add must be told apart) — None is not
   an error, it is the signal to run the fallback.
   UV soup (round 18): boolean_in_uv takes the tool's picture
   in on union (uv_with), cut/intersect keep the base soup for
   Mesh.uv_soup_corners lookup; at_once refuses a union when
   base or tool carries UVs and all_apart refuses any UV part,
   both verbatim upstream, so settle falls back to one-by-one
   uv_with. Residual: pivot/smooth live in the caller. *)

open Math

(* local copies so the hot paths inline within this unit *)
let[@inline] add a b = { x = a.x +. b.x; y = a.y +. b.y; z = a.z +. b.z }
let[@inline] sub a b = { x = a.x -. b.x; y = a.y -. b.y; z = a.z -. b.z }
let[@inline] mul a s = { x = a.x *. s; y = a.y *. s; z = a.z *. s }
let[@inline] neg a = { x = -.a.x; y = -.a.y; z = -.a.z }
let[@inline] dot a b = a.x *. b.x +. a.y *. b.y +. a.z *. b.z
let[@inline] cross a b =
  { x = a.y *. b.z -. a.z *. b.y;
    y = a.z *. b.x -. a.x *. b.z;
    z = a.x *. b.y -. a.y *. b.x }
let[@inline] len2 a = dot a a
let[@inline] len a = sqrt (len2 a)
let[@inline] norm a =
  let l = len a in if l < 1e-300 then zero else mul a (1. /. l)
let[@inline] vmin a b =
  { x = min a.x b.x; y = min a.y b.y; z = min a.z b.z }
let[@inline] vmax a b =
  { x = max a.x b.x; y = max a.y b.y; z = max a.z b.z }

let eps = 1e-7

let prof_on = try Sys.getenv "BOB_PROF" <> "" with Not_found -> false
let prof_tbl : (string, float ref * int ref * float ref) Hashtbl.t =
  Hashtbl.create 32
let timed name f x =
  if not prof_on then f x
  else begin
    let t0 = Unix.gettimeofday () in
    let w0 = (Gc.allocated_bytes () /. 8.) in
    let r = f x in
    let dw = (Gc.allocated_bytes () /. 8.) -. w0 in
    let dt = Unix.gettimeofday () -. t0 in
    let (acc, cnt, words) = match Hashtbl.find_opt prof_tbl name with
      | Some e -> e
      | None -> let e = (ref 0., ref 0, ref 0.) in
        Hashtbl.replace prof_tbl name e; e in
    acc := !acc +. dt; incr cnt; words := !words +. dw; r
  end
let prof_dump () =
  if prof_on then begin
    let rows = Hashtbl.fold (fun k (a, c, w) acc -> (k, !a, !c, !w) :: acc)
      prof_tbl [] in
    let oc = open_out_gen [Open_append; Open_creat] 0o644
      "/tmp/bob_prof.txt" in
    Printf.fprintf oc "PROF total_allocated_words %.0f\n"
      ((Gc.allocated_bytes () /. 8.));
    List.iter (fun (k, a, c, w) ->
      Printf.fprintf oc "PROF %s %.4fs n=%d words=%.0f\n" k a c w)
      (List.sort (fun (_, a, _, _) (_, b, _, _) -> compare b a) rows);
    close_out oc
  end

type poly = { v : v3 list; n : v3; w : float; id : int; bx : v3 * v3;
              tag : int }
(* shared dummy box for polys whose bx no consumer reads
   (face_region parts, id = -1: merge_fragments/from_polys
   never look at bx) *)
let zero_box = (zero, zero)

let middle v =
  let rec go sx sy sz k = function
    | [] ->
      let inv = 1. /. float k in
      { x = sx *. inv; y = sy *. inv; z = sz *. inv }
    | p :: tl -> go (sx +. p.x) (sy +. p.y) (sz +. p.z) (k + 1) tl in
  go 0. 0. 0. 0 v

(* upstream Poly::from_pts: Newell normal *)
let box_of_pts v =
  match v with
  | [] -> (zero, zero)
  | h :: tl ->
    let rec go lx ly lz hx hy hz = function
      | [] -> ({ x = lx; y = ly; z = lz }, { x = hx; y = hy; z = hz })
      | q :: tl ->
        go (min lx q.x) (min ly q.y) (min lz q.z)
          (max hx q.x) (max hy q.y) (max hz q.z) tl in
    go h.x h.y h.z h.x h.y h.z tl

let poly_of_pts v =
  match v with
  | [] -> None
  | first :: rest ->
    let rec go nx ny nz sx sy sz lx ly lz hx hy hz k prev = function
      | [] ->
        let nx = nx +. (prev.y -. first.y) *. (prev.z +. first.z) in
        let ny = ny +. (prev.z -. first.z) *. (prev.x +. first.x) in
        let nz = nz +. (prev.x -. first.x) *. (prev.y +. first.y) in
        let nl = sqrt (nx *. nx +. ny *. ny +. nz *. nz) in
        if nl < 1e-20 then None
        else
          let inv = 1. /. nl in
          let n = { x = nx *. inv; y = ny *. inv; z = nz *. inv } in
          let inv = 1. /. float k in
          let mid = { x = sx *. inv; y = sy *. inv; z = sz *. inv } in
          Some { v; n; w = dot n mid; id = -1;
                 bx = ({ x = lx; y = ly; z = lz },
                       { x = hx; y = hy; z = hz }); tag = 0 }
      | p :: tl ->
        go (nx +. (prev.y -. p.y) *. (prev.z +. p.z))
          (ny +. (prev.z -. p.z) *. (prev.x +. p.x))
          (nz +. (prev.x -. p.x) *. (prev.y +. p.y))
          (sx +. p.x) (sy +. p.y) (sz +. p.z)
          (min lx p.x) (min ly p.y) (min lz p.z)
          (max hx p.x) (max hy p.y) (max hz p.z)
          (k + 1) p tl in
    go 0. 0. 0. first.x first.y first.z
      first.x first.y first.z first.x first.y first.z 1 first rest

let flip_poly p = { p with v = List.rev p.v; n = neg p.n; w = -.p.w }

type plane = { pn : v3; pw : float }

let coplanar = 0 and front_t = 1 and back_t = 2 and spanning = 3

(* upstream split(); helpers top-level (no per-call
   closures), intersection scalarised (same arithmetic:
   dot/lerp expanded in place) *)
let[@inline] split_ty seps pnx pny pnz pw pt =
  let t = pnx *. pt.x +. pny *. pt.y +. pnz *. pt.z -. pw in
  if t < -.seps then back_t
  else if t > seps then front_t else coplanar
let rec split_ptype seps pnx pny pnz pw acc = function
  | [] -> acc
  | pt :: tl ->
    split_ptype seps pnx pny pnz pw
      (acc lor split_ty seps pnx pny pnz pw pt) tl
let rec split_go seps pl first f b vi ti = function
  | vj :: tl ->
    let tj = split_ty seps pl.pn.x pl.pn.y pl.pn.z pl.pw vj in
    if ti <> back_t then f := vi :: !f;
    if ti <> front_t then b := vi :: !b;
    if ti lor tj = spanning then begin
      let t = (pl.pw -. (pl.pn.x *. vi.x +. pl.pn.y *. vi.y
                         +. pl.pn.z *. vi.z))
              /. (pl.pn.x *. (vj.x -. vi.x)
                  +. pl.pn.y *. (vj.y -. vi.y)
                  +. pl.pn.z *. (vj.z -. vi.z)) in
      let v = { x = vi.x +. (vj.x -. vi.x) *. t;
                y = vi.y +. (vj.y -. vi.y) *. t;
                z = vi.z +. (vj.z -. vi.z) *. t } in
      f := v :: !f; b := v :: !b
    end;
    split_go seps pl first f b vj tj tl
  | [] ->
    let tj = split_ty seps pl.pn.x pl.pn.y pl.pn.z pl.pw first in
    if ti <> back_t then f := vi :: !f;
    if ti <> front_t then b := vi :: !b;
    if ti lor tj = spanning then begin
      let t = (pl.pw -. (pl.pn.x *. vi.x +. pl.pn.y *. vi.y
                         +. pl.pn.z *. vi.z))
              /. (pl.pn.x *. (first.x -. vi.x)
                  +. pl.pn.y *. (first.y -. vi.y)
                  +. pl.pn.z *. (first.z -. vi.z)) in
      let v = { x = vi.x +. (first.x -. vi.x) *. t;
                y = vi.y +. (first.y -. vi.y) *. t;
                z = vi.z +. (first.z -. vi.z) *. t } in
      f := v :: !f; b := v :: !b
    end
let split_eps seps pl p cof cob front back =
  let pt = split_ptype seps pl.pn.x pl.pn.y pl.pn.z pl.pw 0 p.v in
  if pt = coplanar then
    (if dot pl.pn p.n > 0. then cof := p :: !cof else cob := p :: !cob)
  else if pt = front_t then front := p :: !front
  else if pt = back_t then back := p :: !back
  else begin
    match p.v with
    | [] -> ()
    | first :: rest ->
      let f = ref [] and b = ref [] in
      split_go seps pl first f b first
        (split_ty seps pl.pn.x pl.pn.y pl.pn.z pl.pw first) rest;
      let f = List.rev !f and b = List.rev !b in
      if List.length f >= 3 then
        front := { p with v = f; bx = box_of_pts f } :: !front;
      if List.length b >= 3 then
        back := { p with v = b; bx = box_of_pts b } :: !back
  end

let split pl p cof cob front back = split_eps eps pl p cof cob front back

type node = {
  mutable plane : plane option;
  mutable front : int;  (* 0 = none *)
  mutable back : int;
  mutable polys : poly list;
}

type bsp = { nodes : node array ref; boxes : (v3 * v3) array ref }

let new_node () = { plane = None; front = 0; back = 0; polys = [] }

let poly_box p = box_of_pts p.v

let boxes_overlap alo ahi blo bhi pad =
  not (ahi.x < blo.x -. pad || bhi.x < alo.x -. pad ||
       ahi.y < blo.y -. pad || bhi.y < alo.y -. pad ||
       ahi.z < blo.z -. pad || bhi.z < alo.z -. pad)

(* upstream Grid (csg.rt:558-622, 3532-3617): uniform grid
   over polygon boxes for overlap queries.  The longest cell
   side is halved until there is a cell for each box (cap
   65536 cells), so a flat part gets no layers of cells
   across its thickness; buckets() counting-sorts the boxes
   into cells, in order.  candidates() gives the boxes
   meeting lo..hi grown by pad, once each, in cell order,
   exact-filtered; query() sorts them. *)
(* candidate-search size threshold: brute-force flat scan
   at or below, upstream Grid above; both exact, candidate
   set and order identical either way *)
let grid_threshold =
  try int_of_string (Sys.getenv "BOB_GRID_THRESHOLD")
  with _ -> 16384

type grid = {
  g_lo : v3;
  g_size : v3;
  g_n : int * int * int;
  g_start : int array;
  g_idx : int array;
  g_boxes : (v3 * v3) array;
  g_seen : int array;
  mutable g_turn : int;
  g_buf : int array;  (* candidate scratch, cell order *)
}

let cell_of v lo c n =
  let k = (v -. lo) /. c in
  if k < 0. then 0
  else if k >= float_of_int n then n - 1
  else int_of_float k

let grid_new boxes =
  let lox = ref 1e300 and loy = ref 1e300 and loz = ref 1e300 in
  let hix = ref (-1e300) and hiy = ref (-1e300) and hiz = ref (-1e300) in
  Array.iter (fun (a, b) ->
    if a.x < !lox then lox := a.x;
    if a.y < !loy then loy := a.y;
    if a.z < !loz then loz := a.z;
    if b.x > !hix then hix := b.x;
    if b.y > !hiy then hiy := b.y;
    if b.z > !hiz then hiz := b.z) boxes;
  let count = Array.length boxes in
  let lo = { x = !lox; y = !loy; z = !loz } in
  let size = vmax (sub { x = !hix; y = !hiy; z = !hiz } lo)
               (v3 1e-9 1e-9 1e-9) in
  let nx = ref 1 and ny = ref 1 and nz = ref 1 in
  let cx = ref size.x and cy = ref size.y and cz = ref size.z in
  while !nx * !ny * !nz < min count 65536 do
    if !cx >= !cy && !cx >= !cz then begin
      nx := !nx * 2; cx := !cx *. 0.5
    end else if !cy >= !cz then begin
      ny := !ny * 2; cy := !cy *. 0.5
    end else begin
      nz := !nz * 2; cz := !cz *. 0.5
    end
  done;
  let nx = !nx and ny = !ny and nz = !nz in
  let sx = size.x /. float_of_int nx
  and sy = size.y /. float_of_int ny
  and sz = size.z /. float_of_int nz in
  (* cell ranges recomputed in the count and fill passes
     (identical cell_of values, no 6*count ranges array) *)
  let nn = nx * ny * nz in
  let start = Array.make (nn + 1) 0 in
  for i = 0 to count - 1 do
    let (a, b) = boxes.(i) in
    let x0 = cell_of a.x lo.x sx nx and x1 = cell_of b.x lo.x sx nx in
    let y0 = cell_of a.y lo.y sy ny and y1 = cell_of b.y lo.y sy ny in
    let z0 = cell_of a.z lo.z sz nz and z1 = cell_of b.z lo.z sz nz in
    for z = z0 to z1 do
      for y = y0 to y1 do
        let row = (z * ny + y) * nx in
        for x = x0 to x1 do
          let c = row + x in
          start.(c + 1) <- start.(c + 1) + 1
        done
      done
    done
  done;
  for c = 0 to nn - 1 do
    start.(c + 1) <- start.(c + 1) + start.(c)
  done;
  let idx = Array.make start.(nn) 0 in
  for i = 0 to count - 1 do
    let (a, b) = boxes.(i) in
    let x0 = cell_of a.x lo.x sx nx and x1 = cell_of b.x lo.x sx nx in
    let y0 = cell_of a.y lo.y sy ny and y1 = cell_of b.y lo.y sy ny in
    let z0 = cell_of a.z lo.z sz nz and z1 = cell_of b.z lo.z sz nz in
    for z = z0 to z1 do
      for y = y0 to y1 do
        let row = (z * ny + y) * nx in
        for x = x0 to x1 do
          let c = row + x in
          let at = start.(c) in
          idx.(at) <- i;
          start.(c) <- at + 1
        done
      done
    done
  done;
  for c = nn downto 1 do start.(c) <- start.(c - 1) done;
  start.(0) <- 0;
  { g_lo = lo; g_size = size; g_n = (nx, ny, nz);
    g_start = start; g_idx = idx; g_boxes = boxes;
    g_seen = Array.make count 0; g_turn = 0;
    g_buf = Array.make count 0 }

(* the same boxes once each, in cell order, into [out]
   (cleared first, as upstream) *)
let grid_candidates g lo hi pad =
  if g.g_turn = max_int then begin
    g.g_turn <- 0;
    Array.fill g.g_seen 0 (Array.length g.g_seen) 0
  end;
  g.g_turn <- g.g_turn + 1;
  let turn = g.g_turn in
  if hi.x < g.g_lo.x -. pad
     || g.g_lo.x +. g.g_size.x < lo.x -. pad
     || hi.y < g.g_lo.y -. pad
     || g.g_lo.y +. g.g_size.y < lo.y -. pad
     || hi.z < g.g_lo.z -. pad
     || g.g_lo.z +. g.g_size.z < lo.z -. pad then 0
  else begin
    let lowx = lo.x -. pad and lowy = lo.y -. pad
    and lowz = lo.z -. pad in
    let (nx, ny, nz) = g.g_n in
    let sx = g.g_size.x /. float_of_int nx
    and sy = g.g_size.y /. float_of_int ny
    and sz = g.g_size.z /. float_of_int nz in
    let x0 = cell_of lowx g.g_lo.x sx nx in
    let y0 = cell_of lowy g.g_lo.y sy ny in
    let z0 = cell_of lowz g.g_lo.z sz nz in
    let x1 = cell_of (hi.x +. pad) g.g_lo.x sx nx in
    let y1 = cell_of (hi.y +. pad) g.g_lo.y sy ny in
    let z1 = cell_of (hi.z +. pad) g.g_lo.z sz nz in
    let n = ref 0 in
    for z = z0 to z1 do
      for y = y0 to y1 do
        let c = (z * ny + y) * nx + x0 in
        (* the cells of a row follow one another in the list *)
        for k = g.g_start.(c) to g.g_start.(c + (x1 - x0) + 1) - 1 do
          let i = g.g_idx.(k) in
          if g.g_seen.(i) <> turn then begin
            g.g_seen.(i) <- turn;
            let (a, b) = g.g_boxes.(i) in
            if a.x -. pad <= hi.x && b.x >= lowx
               && a.y -. pad <= hi.y && b.y >= lowy
               && a.z -. pad <= hi.z && b.z >= lowz
            then begin g.g_buf.(!n) <- i; incr n end
          end
        done
      done
    done;
    !n
  end

(* candidates in order (upstream query: sort_dedup) *)
let grid_query g lo hi pad out =
  let n = grid_candidates g lo hi pad in
  let l = ref [] in
  for i = n - 1 downto 0 do l := g.g_buf.(i) :: !l done;
  out := List.sort compare !l

(* the first box, in cell order, of the cells that meet
   lo..hi for which f holds, or -1 (upstream Grid::first) *)
let grid_first g lo hi f =
  let (nx, ny, nz) = g.g_n in
  let sx = g.g_size.x /. float_of_int nx
  and sy = g.g_size.y /. float_of_int ny
  and sz = g.g_size.z /. float_of_int nz in
  let x0 = cell_of lo.x g.g_lo.x sx nx in
  let y0 = cell_of lo.y g.g_lo.y sy ny in
  let z0 = cell_of lo.z g.g_lo.z sz nz in
  let x1 = cell_of hi.x g.g_lo.x sx nx in
  let y1 = cell_of hi.y g.g_lo.y sy ny in
  let z1 = cell_of hi.z g.g_lo.z sz nz in
  let r = ref (-1) in
  let z = ref z0 in
  while !r < 0 && !z <= z1 do
    let y = ref y0 in
    while !r < 0 && !y <= y1 do
      let c = (!z * ny + !y) * nx + x0 in
      let k = ref g.g_start.(c) in
      let end_ = g.g_start.(c + (x1 - x0) + 1) in
      while !r < 0 && !k < end_ do
        let i = g.g_idx.(!k) in
        if f i then r := i;
        incr k
      done;
      incr y
    done;
    incr z
  done;
  !r

(* upstream Bsp::build, iterative, node cap *)
let bsp_build polys =
  let nodes = ref (Array.make 1024 (new_node ())) in
  let nn = ref 1 in
  (!nodes).(0) <- new_node ();
  let cap = List.length polys * 64 + 100_000 in
  let add_node () =
    if !nn = Array.length !nodes then begin
      let bigger = Array.make (!nn * 2) (new_node ()) in
      Array.blit !nodes 0 bigger 0 !nn;
      nodes := bigger
    end;
    (!nodes).(!nn) <- new_node ();
    incr nn; !nn - 1 in
  let work = ref [ (0, polys) ] in
  while !work <> [] do
    let id, ps = List.hd !work in work := List.tl !work;
    if ps <> [] then
      if !nn > cap then
        (!nodes).(id).polys <- (!nodes).(id).polys @ ps
      else begin
        let ps = match (!nodes).(id).plane, ps with
          | None, p0 :: rest ->
            (!nodes).(id).plane <- Some { pn = p0.n; pw = p0.w };
            (!nodes).(id).polys <- (!nodes).(id).polys @ [p0];
            rest
          | _, ps -> ps in
        let pl = match (!nodes).(id).plane with
          | Some pl -> pl | None -> assert false in
        let cof = ref [] and cob = ref []
        and fr = ref [] and bk = ref [] in
        List.iter (fun p -> split pl p cof cob fr bk) ps;
        (* split prepends; upstream appends cof then cob *)
        (!nodes).(id).polys <-
          (!nodes).(id).polys @ List.rev !cof @ List.rev !cob;
        let fr = List.rev !fr and bk = List.rev !bk in
        if fr <> [] then begin
          if (!nodes).(id).front = 0 then
            (!nodes).(id).front <- add_node ();
          work := ((!nodes).(id).front, fr) :: !work
        end;
        if bk <> [] then begin
          if (!nodes).(id).back = 0 then
            (!nodes).(id).back <- add_node ();
          work := ((!nodes).(id).back, bk) :: !work
        end
      end
  done;
  (* upstream compute_boxes: children have larger indices *)
  let n = !nn in
  let boxes = Array.make n (v3 1e300 1e300 1e300, v3 (-1e300) (-1e300) (-1e300)) in
  for i = n - 1 downto 0 do
    let lox = ref 1e300 and loy = ref 1e300 and loz = ref 1e300 in
    let hix = ref (-1e300) and hiy = ref (-1e300) and hiz = ref (-1e300) in
    List.iter (fun p ->
      let plo, phi = p.bx in
      lox := min !lox plo.x; loy := min !loy plo.y;
      loz := min !loz plo.z;
      hix := max !hix phi.x; hiy := max !hiy phi.y;
      hiz := max !hiz phi.z) (!nodes).(i).polys;
    let f = (!nodes).(i).front and b = (!nodes).(i).back in
    if f <> 0 then begin
      let plo, phi = boxes.(f) in
      lox := min !lox plo.x; loy := min !loy plo.y;
      loz := min !loz plo.z;
      hix := max !hix phi.x; hiy := max !hiy phi.y;
      hiz := max !hiz phi.z
    end;
    if b <> 0 then begin
      let plo, phi = boxes.(b) in
      lox := min !lox plo.x; loy := min !loy plo.y;
      loz := min !loz plo.z;
      hix := max !hix phi.x; hiy := max !hiy phi.y;
      hiz := max !hiz phi.z
    end;
    boxes.(i) <- ({ x = !lox; y = !loy; z = !loz },
                  { x = !hix; y = !hiy; z = !hiz })
  done;
  { nodes = ref (Array.sub !nodes 0 n); boxes = ref boxes }

(* upstream point_outside *)
let point_outside bsp id0 p =
  let id = ref id0 and result = ref None in
  while !result = None do
    let node = (!(bsp.nodes)).(!id) in
    match node.plane with
    | None -> result := Some true
    | Some pl ->
      let d = dot pl.pn p -. pl.pw in
      if d >= 0. then
        (if node.front = 0 then result := Some true else id := node.front)
      else
        (if node.back = 0 then result := Some false else id := node.back)
  done;
  match !result with Some r -> r | None -> true

(* upstream invert *)
let invert bsp =
  Array.iter (fun node ->
    node.polys <- List.map flip_poly node.polys;
    (match node.plane with
     | Some pl -> node.plane <- Some { pn = neg pl.pn; pw = -.pl.pw }
     | None -> ());
    let t = node.front in node.front <- node.back; node.back <- t)
    !(bsp.nodes)

(* upstream clip_polys: remove parts inside this solid *)
let clip_polys bsp polys =
  (* out_rev: upstream appends to out; accumulate reversed *)
  let out_rev = ref [] in
  let work = ref [ (0, polys) ] in
  while !work <> [] do
    let nid, ps = List.hd !work in work := List.tl !work;
    let node = (!(bsp.nodes)).(nid) in
    match node.plane with
    | None -> out_rev := List.rev_append ps !out_rev
    | Some pl ->
      let fr = ref [] and bk = ref []
      and cof = ref [] and cob = ref [] in
      let blo, bhi = (!(bsp.boxes)).(nid) in
      let pad = 1e-6 *. (1. +. min (len (sub bhi blo)) 1e6) in
      List.iter (fun p ->
        let plo, phi = p.bx in
        if not (boxes_overlap plo phi blo bhi pad) then
          (if point_outside bsp nid (middle p.v)
           then out_rev := p :: !out_rev)
        else split pl p cof cob fr bk) ps;
      (* split prepends; upstream fr = fr ++ cof, bk = bk ++ cob *)
      let fr = List.rev !fr @ List.rev !cof
      and bk = List.rev !bk @ List.rev !cob in
      if node.front <> 0 then work := (node.front, fr) :: !work
      else out_rev := List.rev_append fr !out_rev;
      if node.back <> 0 then work := (node.back, bk) :: !work
  done;
  List.rev !out_rev

let all_polys bsp =
  List.rev (Array.fold_left
    (fun acc node -> List.rev_append node.polys acc) [] !(bsp.nodes))

(* upstream to_polys: a non-convex face (>3 corners) is cut
   into triangles by tri_mesh of that face alone (BSP and
   face_region assume convex polygons); ids are sequential
   from base, as both() assigns them (the face index the
   upstream pair carries is only for classify) *)
let half_tag = 3
let to_polys_from (m : Mesh.mesh) base =
  let out = ref [] and next = ref base in
  let push ?(tag = 0) v =
    match poly_of_pts v with
    | Some p -> out := { p with id = !next; tag } :: !out; incr next
    | None -> () in
  let ws = Mesh.splits m in
  List.iteri (fun fi f ->
    let w = ws.(fi) in
    if w = 1 || w = 2 then begin
      let (a, b) = Mesh.quad_halves f w in
      List.iter (fun (i, j, k) ->
        push ~tag:half_tag
          [m.Mesh.verts.(i); m.Mesh.verts.(j); m.Mesh.verts.(k)])
        [a; b]
    end else if List.length f > 3 && not (fst (Mesh.convexity m f)) then begin
      let single = { Mesh.verts =
                       Array.of_list
                         (List.map (fun i -> m.Mesh.verts.(i)) f);
                     faces = [List.init (List.length f) (fun i -> i)] } in
      let vs, ts = Mesh.tri_mesh single in
      List.iter (fun (a, b, c) -> push [vs.(a); vs.(b); vs.(c)]) ts
    end else
      push (match f with
        | [i; j; k] ->
          [m.Mesh.verts.(i); m.Mesh.verts.(j); m.Mesh.verts.(k)]
        | [i; j; k; l] ->
          [m.Mesh.verts.(i); m.Mesh.verts.(j); m.Mesh.verts.(k);
           m.Mesh.verts.(l)]
        | _ -> List.map (fun i -> m.Mesh.verts.(i)) f))
    m.Mesh.faces;
  List.rev !out

let to_polys m = to_polys_from m 0

(* upstream to_polys pairs: (poly, face index), ids sequential *)
let to_polys_fi (m : Mesh.mesh) =
  let out = ref [] and next = ref 0 in
  let ws = Mesh.splits m in
  List.iteri (fun fi f ->
    let push ?(tag = 0) v =
      match poly_of_pts v with
      | Some p -> out := ({ p with id = !next; tag }, fi) :: !out; incr next
      | None -> () in
    let w = ws.(fi) in
    if w = 1 || w = 2 then begin
      let (a, b) = Mesh.quad_halves f w in
      List.iter (fun (i, j, k) ->
        push ~tag:half_tag
          [m.Mesh.verts.(i); m.Mesh.verts.(j); m.Mesh.verts.(k)])
        [a; b]
    end else if List.length f > 3 && not (fst (Mesh.convexity m f)) then begin
      let single = { Mesh.verts =
                       Array.of_list
                         (List.map (fun i -> m.Mesh.verts.(i)) f);
                     faces = [List.init (List.length f) (fun i -> i)] } in
      let vs, ts = Mesh.tri_mesh single in
      List.iter (fun (a, b, c) -> push [vs.(a); vs.(b); vs.(c)]) ts
    end else
      push (match f with
        | [i; j; k] ->
          [m.Mesh.verts.(i); m.Mesh.verts.(j); m.Mesh.verts.(k)]
        | [i; j; k; l] ->
          [m.Mesh.verts.(i); m.Mesh.verts.(j); m.Mesh.verts.(k);
           m.Mesh.verts.(l)]
        | _ -> List.map (fun i -> m.Mesh.verts.(i)) f))
    m.Mesh.faces;
  List.rev !out

(* upstream poly_area: fan cross vectors summed, one length *)
let poly_area p =
  match p.v with
  | [] | [_] | [_;_] -> 0.
  | v0 :: rest ->
    let rec go sx sy sz = function
      | a :: (b :: _ as tl) ->
        let ax = a.x -. v0.x and ay = a.y -. v0.y and az = a.z -. v0.z in
        let bx = b.x -. v0.x and by = b.y -. v0.y and bz = b.z -. v0.z in
        go (sx +. ay *. bz -. az *. by)
          (sy +. az *. bx -. ax *. bz)
          (sz +. ax *. by -. ay *. bx) tl
      | _ -> sqrt (sx *. sx +. sy *. sy +. sz *. sz) *. 0.5 in
    go 0. 0. 0. rest

(* upstream drop_spikes (mesh.rt): remove a-b-a spikes *)
let drop_spikes nf =
  let nf = ref nf in
  let k = ref 0 in
  let len = ref (List.length !nf) in
  while !k < !len && !len >= 3 do
    let a = Array.of_list !nf in
    let t = (!k + 1) mod !len and j = (!k + 2) mod !len in
    if a.(!k) = a.(j) then begin
      nf := List.filteri (fun i _ -> i <> t && i <> j) !nf;
      len := !len - 2;
      k := 0
    end else incr k
  done;
  !nf

(* upstream PGrid (mesh.rt): open bucket chains keyed by cell,
   points of other cells may share a bucket *)
type pgrid = {
  gh : float;
  head : int array;
  mask : int;
  (* no e_id array: join grids insert ids 0,1,2,... so the
     entry index is the id; the thread grid inserts
     n-1,n-2,...,0 so id = n-1-entry there *)
  mutable e_next : int array;
  mutable e_n : int;
}

let pgrid_create_e h n ecap =
  (* cap >= 2n invariant kept; the floor is 16, not 64:
     chain_region grids are mostly tiny and the 64-word
     head/e_next floors dominated their allocation *)
  let cap = ref 16 in
  while !cap < n * 2 do cap := !cap * 2 done;
  { gh = (if h > 0. then h else 1.);
    head = Array.make !cap (-1); mask = !cap - 1;
    e_next = Array.make (max 16 ecap) (-1); e_n = 0 }

(* join grids: bucket collisions cannot change the result
   (distance filter + min tie-break over a superset), but
   cap >= 2n keeps chains short enough that join scan time
   does not regress (character_real) *)
let pgrid_create h n =
  let cap = ref 16 in
  while !cap < n * 2 do cap := !cap * 2 done;
  { gh = (if h > 0. then h else 1.);
    head = Array.make !cap (-1); mask = !cap - 1;
    e_next = Array.make (max 16 n) (-1); e_n = 0 }

let pgrid_hash g kx ky kz =
  (* upstream PGrid::hash, 64-bit constants, in native int:
     only the low mask bits are read, and the constants
     truncated to 61 bits keep every bit that can reach
     them (mask < 2^32, shift 29) -- identical buckets,
     no boxed Int64 per hash (weld/thread hot path) *)
  let h = kx * 0x1E3779B97F4A7C15 in
  let h = h lxor (ky * 0x02B2AE3D27D4EB4F) in
  let h = h lxor (kz * 0x165667B19E3779F9) in
  let h = h lxor (h lsr 29) in
  h land g.mask

let pgrid_cell h p =
  (int_of_float (floor (p.x /. h)),
   int_of_float (floor (p.y /. h)),
   int_of_float (floor (p.z /. h)))

let pgrid_insert_at g (kx, ky, kz) _id =
  if g.e_n = Array.length g.e_next then begin
    let bigger = Array.make (g.e_n * 2) (-1) in
    Array.blit g.e_next 0 bigger 0 g.e_n; g.e_next <- bigger
  end;
  let at = pgrid_hash g kx ky kz in
  g.e_next.(g.e_n) <- g.head.(at);
  g.head.(at) <- g.e_n;
  g.e_n <- g.e_n + 1

let pgrid_insert g p id = pgrid_insert_at g (pgrid_cell g.gh p) id

let pgrid_insert_xyz g kx ky kz _id =
  if g.e_n = Array.length g.e_next then begin
    let bigger = Array.make (g.e_n * 2) (-1) in
    Array.blit g.e_next 0 bigger 0 g.e_n; g.e_next <- bigger
  end;
  let at = pgrid_hash g kx ky kz in
  g.e_next.(g.e_n) <- g.head.(at);
  g.head.(at) <- g.e_n;
  g.e_n <- g.e_n + 1

(* upstream PGrid::join, scalar form: cells 64 eps wide,
   offset so points on cell boundaries are still found in
   one lookup; nearest-cell-then-id tie break verbatim.
   pts.(0..!nv-1) are the joined points; a new point is
   appended at !nv.  Shared by weld_local / chain_region. *)
let pgrid_join g pts nv eps p =
  let eps2 = eps *. eps in
  let o = eps *. 24. in
  let gh = g.gh in
  let cell4 = eps *. 4. in
  let qx = (p.x +. (o -. eps)) /. gh in
  let lox = floor qx in
  let kx0 = int_of_float lox in
  let kx1 = if qx -. lox < 0.9 then kx0
    else int_of_float (floor ((p.x +. (o +. eps)) /. gh)) in
  let qy = (p.y +. (o -. eps)) /. gh in
  let loy = floor qy in
  let ky0 = int_of_float loy in
  let ky1 = if qy -. loy < 0.9 then ky0
    else int_of_float (floor ((p.y +. (o +. eps)) /. gh)) in
  let qz = (p.z +. (o -. eps)) /. gh in
  let loz = floor qz in
  let kz0 = int_of_float loz in
  let kz1 = if qz -. loz < 0.9 then kz0
    else int_of_float (floor ((p.z +. (o +. eps)) /. gh)) in
  let one = kx0 = kx1 && ky0 = ky1 && kz0 = kz1 in
  let found = ref (-1) in
  let fcx = ref 0 and fcy = ref 0 and fcz = ref 0 in
  let near kx ky kz =
    let e = ref g.head.(pgrid_hash g kx ky kz) in
    while !e >= 0 do
      let id = !e in
      e := g.e_next.(!e);
      let q = pts.(id) in
      let dx = q.x -. p.x and dy = q.y -. p.y in
      let dz = q.z -. p.z in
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
  near kx0 ky0 kz0;
  if not one then
    for i = 1 to 7 do
      let cx = if i land 1 = 0 then kx0 else kx1 in
      let cy = if i land 2 = 0 then ky0 else ky1 in
      let cz = if i land 4 = 0 then kz0 else kz1 in
      if (i land 1 = 0 || kx0 <> kx1)
         && (i land 2 = 0 || ky0 <> ky1)
         && (i land 4 = 0 || kz0 <> kz1)
      then near cx cy cz
    done;
  if !found < 0 then begin
    found := !nv;
    pts.(!nv) <- p; incr nv;
    if one then pgrid_insert_xyz g kx0 ky0 kz0 !found
    else pgrid_insert_xyz g
      (int_of_float (floor ((p.x +. o) /. gh)))
      (int_of_float (floor ((p.y +. o) /. gh)))
      (int_of_float (floor ((p.z +. o) /. gh))) !found
  end;
  !found

(* stable radix sort of ord by packed int keys: 8-bit passes
   (cheap counting array) once the sort would dominate *)
let radix_ord keys ord =
  Eval_kernel.radix_ord keys ord (Array.length ord)
let radix_ord_n keys ord n = Eval_kernel.radix_ord keys ord n

(* Grow-only scratch arrays for the boolean inner loops
   (face_region / chain_region / edge sorts): these run
   thousands of times per eval and their per-call arrays
   dominated allocation.  Single-threaded OCaml, no
   reentry (guarded loudly at face/chain entry), contents
   fully rewritten per call; retained size is the largest
   call seen, like the C kernel scratch slots. *)
let scratch_ints (r : int array ref) need =
  if Array.length !r < need then
    r := Array.make (max need (2 * Array.length !r)) 0;
  !r
let scratch_v3s (r : v3 array ref) need =
  if Array.length !r < need then
    r := Array.make (max need (2 * Array.length !r)) zero;
  !r
let scratch_floats (r : float array ref) need =
  if Array.length !r < need then
    r := Array.make (max need (2 * Array.length !r)) 0.;
  !r
let scratch_bools (r : bool array ref) need =
  if Array.length !r < need then
    r := Array.make (max need (2 * Array.length !r)) false;
  !r

(* ord = indices sorted by caller-packed undirected-edge
   keys, ties by index (the stable radix order over
   identity ord).  Small sorts run in place with no
   radix-buffer array; large ones keep the radix path.
   Total order, so identical either way.  keys is
   caller-owned and unmutated here: thread/boundary reuse
   it after the sort (the other endpoint of an edge is
   recoverable from the packed key and one endpoint), so
   no separate b-index array is allocated. *)
let sort_ord_scratch = ref [||]
let sort_ord_by_keys nc keys =
  (* scratch ord, valid until the next sort call; thread
     and boundary consume it before any nested sort *)
  let ord = scratch_ints sort_ord_scratch nc in
  for i = 0 to nc - 1 do ord.(i) <- i done;
  if nc > 16384 then radix_ord_n keys ord nc
  else if nc > 1 then begin
    let[@inline] key c = keys.(c) in
    let[@inline] cmp a b =
      let ka = key a and kb = key b in
      if ka < kb then -1 else if ka > kb then 1
      else if a < b then -1 else if a > b then 1 else 0 in
    let swap i j =
      let t = ord.(i) in ord.(i) <- ord.(j); ord.(j) <- t in
    let rec sort lo hi =
      if hi - lo > 16 then begin
        let mid = (lo + hi) / 2 in
        if cmp ord.(mid) ord.(lo) < 0 then swap lo mid;
        if cmp ord.(hi) ord.(mid) < 0 then swap mid hi;
        if cmp ord.(mid) ord.(lo) < 0 then swap lo mid;
        let pivot = ord.(mid) in
        let pk = key pivot in
        swap mid (hi - 1);
        let i = ref lo and j = ref (hi - 1) in
        let rec part () =
          incr i;
          while (let c = ord.(!i) in
                 let k = key c in k < pk || (k = pk && c < pivot))
          do incr i done;
          decr j;
          while (let c = ord.(!j) in
                 let k = key c in k > pk || (k = pk && c > pivot))
          do decr j done;
          if !i < !j then begin swap !i !j; part () end in
        part ();
        swap !i (hi - 1);
        sort lo (!i - 1);
        sort (!i + 1) hi
      end else
        for i = lo + 1 to hi do
          let v = ord.(i) in
          let kv = key v and j = ref (i - 1) in
          while !j >= lo
                && (let c = ord.(!j) in
                    let k = key c in k > kv || (k = kv && c > v)) do
            ord.(!j + 1) <- ord.(!j); decr j
          done;
          ord.(!j + 1) <- v
        done in
    sort 0 (nc - 1)
  end;
  ord


(* ---- flat mesh form: verts + corner indices + face offsets.
   from_polys / merge_group used to materialise faces as int
   lists, weld rebuild them, thread rebuild them again (three
   cons spines per corner plus Array.of_list/to_list passes).
   The flat form carries one corner array through weld and
   thread and materialises the list form once, at the exit,
   registering it so Mesh.flat_faces downstream reuses the
   same arrays.  fo has nf+1 entries; fc may have spare
   capacity past fo.(nf).  A registered fc (mesh_of_flat) must
   never be mutated: weld_flat ~own:true is only for a fresh,
   unregistered corner array. ---- *)
type flat_mesh = { fv : v3 array; fc : int array; fo : int array }

let mesh_of_flat (f : flat_mesh) =
  let nf = Array.length f.fo - 1 in
  let faces = ref [] in
  for fi = nf - 1 downto 0 do
    let face = ref [] in
    for j = f.fo.(fi + 1) - 1 downto f.fo.(fi) do
      face := f.fc.(j) :: !face
    done;
    faces := !face :: !faces
  done;
  let faces = !faces in
  if nf >= 256 then
    Mesh.register_flat faces
      ((if Array.length f.fc = f.fo.(nf) then f.fc
        else Array.sub f.fc 0 f.fo.(nf)), f.fo);
  { Mesh.verts = f.fv; faces }

let flat_of_mesh (m : Mesh.mesh) =
  let fc, fo = Mesh.flat_faces m in
  { fv = m.Mesh.verts; fc; fo }

(* bbox diagonal, scalar: same min/max fold and length as
   Mesh.bbox + len (sub hi lo), no records *)
let flat_diag vs =
  if Array.length vs = 0 then 0.
  else begin
    let lox = ref vs.(0).x and loy = ref vs.(0).y
    and loz = ref vs.(0).z and hix = ref vs.(0).x
    and hiy = ref vs.(0).y and hiz = ref vs.(0).z in
    for i = 1 to Array.length vs - 1 do
      let p = vs.(i) in
      lox := min !lox p.x; loy := min !loy p.y;
      loz := min !loz p.z; hix := max !hix p.x;
      hiy := max !hiy p.y; hiz := max !hiz p.z
    done;
    let dx = !hix -. !lox and dy = !hiy -. !loy
    and dz = !hiz -. !loz in
    sqrt (dx *. dx +. dy *. dy +. dz *. dz)
  end

(* growable int buffer (candidate / hit / offset scratch) *)
type ibuf = { mutable ib : int array; mutable il : int }
let ibuf_create cap = { ib = Array.make (max 16 cap) 0; il = 0 }
let[@inline] ibuf_push b v =
  if b.il = Array.length b.ib then begin
    let nb = Array.make (2 * b.il) 0 in
    Array.blit b.ib 0 nb 0 b.il; b.ib <- nb
  end;
  b.ib.(b.il) <- v; b.il <- b.il + 1

(* growable directed-edge buffer: endpoints stride-2 in one
   v3 array, chronological append (the order the old consed
   lists were reversed into) *)
type pbuf = { mutable pa : v3 array; mutable pn : int }
let pbuf_create () = { pa = Array.make 16 zero; pn = 0 }
let[@inline] pbuf_push b a c =
  if 2 * b.pn = Array.length b.pa then begin
    let nb = Array.make (2 * Array.length b.pa) zero in
    Array.blit b.pa 0 nb 0 (2 * b.pn); b.pa <- nb
  end;
  b.pa.(2 * b.pn) <- a; b.pa.(2 * b.pn + 1) <- c;
  b.pn <- b.pn + 1


(* upstream weld via PGrid::join, flat form: same join order,
   same dedup/trunc, same swap-move survivor face order as
   the list form (perm is the farr swap simulation; segments
   are copied into permuted order only when a dropped face
   actually reorders the survivors) *)
let weld_flat ~own (f : flat_mesh) eps =
  let n = Array.length f.fv in
  (* join pass in the eval kernel (C default, OCaml
     reference, SA slot loud): identical join order and
     tie breaks to pgrid_join, no head/e_next/newv arrays *)
  let remap = Array.make n 0 in
  let verts = Eval_kernel.weld_join f.fv eps remap in
  let nf = Array.length f.fo - 1 in
  let nc = f.fo.(nf) in
  (* in-place compaction is safe when own: the write cursor
     never passes the read cursor *)
  let out = if own then f.fc else Array.make nc 0 in
  let fo = Array.make (nf + 1) 0 in
  let wpos = ref 0 in
  for fi = 0 to nf - 1 do
    fo.(fi) <- !wpos;
    let start = !wpos and last = ref (-1) in
    for j = f.fo.(fi) to f.fo.(fi + 1) - 1 do
      let r = remap.(f.fc.(j)) in
      if r <> !last then begin
        out.(!wpos) <- r; incr wpos; last := r
      end
    done;
    while !wpos - start >= 2 && out.(!wpos - 1) = out.(start) do
      decr wpos
    done
  done;
  fo.(nf) <- !wpos;
  let dropped = ref 0 in
  for i = 0 to nf - 1 do
    if fo.(i + 1) - fo.(i) < 3 then incr dropped
  done;
  if !dropped = 0 then { fv = verts; fc = out; fo }
  else begin
  let perm = Array.init nf (fun i -> i) in
  let w = ref 0 in
  for i = 0 to nf - 1 do
    if fo.(i + 1) - fo.(i) >= 3 then begin
      let t = perm.(!w) in
      perm.(!w) <- perm.(i); perm.(i) <- t; incr w
    end
  done;
    let ident = ref true in
    for i = 0 to !w - 1 do
      if perm.(i) <> i then ident := false
    done;
    if !ident then
      { fv = verts; fc = out; fo = Array.sub fo 0 (!w + 1) }
    else begin
      let total = ref 0 in
      for i = 0 to !w - 1 do
        let fi = perm.(i) in
        total := !total + fo.(fi + 1) - fo.(fi)
      done;
      let fc2 = Array.make !total 0
      and fo2 = Array.make (!w + 1) 0 in
      let pos = ref 0 in
      for i = 0 to !w - 1 do
        let fi = perm.(i) in
        fo2.(i) <- !pos;
        let len = fo.(fi + 1) - fo.(fi) in
        Array.blit out fo.(fi) fc2 !pos len;
        pos := !pos + len
      done;
      fo2.(!w) <- !pos;
      { fv = verts; fc = fc2; fo = fo2 }
    end
  end

let weld_local (m : Mesh.mesh) eps =
  if eps <= 0. then Mesh.weld m eps
  else mesh_of_flat (weld_flat ~own:false (flat_of_mesh m) eps)

(* upstream thread_edges (fix_tjunctions work), flat form:
   insert every vertex lying on the interior of a face edge
   into that edge. Corners are grouped by undirected edge so
   both directions share one grid search; a hit is within
   2 eps of the segment; faces repeating a vertex get spikes
   dropped and out-and-back loops cut off.
   Candidates and hits live in flat buffers, not cons lists:
   the candidate buffer is scanned back-to-front, which is
   the order the old consed list was iterated in, and hit
   ties keep that order (stable sort by t over the reversed
   collection = t ascending, collection index descending).
   Hits are encoded back into keys.(c) once its corner is
   processed (cb is dead after that): -(segment*2+rev)-2,
   while no-hit corners keep ib >= 0.  Segments are slices
   of hit_buf in the first-seen direction. *)
(* upstream passes, into refs (no tuple per cell) *)
let passes a d k h far t0 t1 =
  if abs_float d >= 1e-150 then begin
    let lo = float k *. h -. a in
    let u = (lo -. far) /. d and v = (lo +. h +. far) /. d in
    t0 := max !t0 (min u v);
    t1 := min !t1 (max u v)
  end

(* skip: sorted packed undirected edge keys not to thread
   (upstream thread_edges(m, eps, skip)); with skip, an edge
   running once each way is also left alone, and without
   skip even balanced edges are threaded — a vertex lying
   on a balanced edge still splits both its faces upstream *)
let thread_flat (f : flat_mesh) eps skip =
  let n = Array.length f.fv in
  if n = 0 then f
  else begin
    let vs = f.fv in
    let nf = Array.length f.fo - 1 in
    let nc = f.fo.(nf) in
    (* packed undirected-edge keys per corner (the b-index
       is recoverable from key + a-index; after grouping,
       keys.(c) is overwritten with the hit encoding, as
       cb was); mean edge length summed in corner order *)
    let keys = Array.make nc 0 in
    let total = ref 0. in
    for fi = 0 to nf - 1 do
      let s = f.fo.(fi) and e = f.fo.(fi + 1) in
      for j = s to e - 1 do
        let ia = f.fc.(j) in
        let ib = f.fc.(if j + 1 < e then j + 1 else s) in
        keys.(j) <- if ia < ib then (ia lsl 32) lor ib
                     else (ib lsl 32) lor ia;
        if e - s >= 2 then begin
          let dx = vs.(ib).x -. vs.(ia).x in
          let dy = vs.(ib).y -. vs.(ia).y in
          let dz = vs.(ib).z -. vs.(ia).z in
          total := !total +. sqrt (dx *. dx +. dy *. dy +. dz *. dz)
        end
      done
    done;
    let h = ref (max (!total /. max (float nc) 1.) (eps *. 16.)) in
    if n > 1024 then
      h := min !h (max (max (eps *. 16.) (!h *. 0.125))
                     (flat_diag vs *. 2. /. sqrt (float n)));
    let h = if !h > 0. then !h else 1. in
    let grid = pgrid_create_e h (n / 2) n in
    for i = n - 1 downto 0 do pgrid_insert grid vs.(i) i done;
    let hit_buf = ibuf_create 64 in
    let seg_start = ibuf_create 64 and seg_len = ibuf_create 64 in
    let cand = ibuf_create 64 in
    let ht = ref (Array.make 16 0.) and hv = ibuf_create 16 in
    let insert_total = ref 0 in
    let ord = sort_ord_by_keys nc keys in
    let r = ref 0 in
    while !r < nc do
      let key = keys.(ord.(!r)) in
      let re = ref (!r + 1) in
      while !re < nc && keys.(ord.(!re)) = key do incr re done;
      (* upstream skip rule, verbatim *)
      let skipped =
        match skip with
        | None -> false
        | Some s ->
          if !re - !r = 1 then begin
            let lo = ref 0 and hi = ref (Array.length s) in
            while !lo < !hi do
              let mid = (!lo + !hi) / 2 in
              if s.(mid) < key then lo := mid + 1 else hi := mid
            done;
            !lo < Array.length s && s.(!lo) = key
          end else
            !re - !r = 2
            && f.fc.(ord.(!r)) =
               (let c = ord.(!r + 1) in
                let ia = f.fc.(c) in
                if ia = keys.(c) lsr 32
                then keys.(c) land 0xffffffff
                else keys.(c) lsr 32) in
      if skipped then r := !re
      else begin
      let shared = ref false in
      (* hit cache: segment of the first directed edge of
         this group (-1 = computed, empty; -2 = none yet) *)
      let cache_a = ref 0 and cache_b = ref 0
      and cache_seg = ref (-2) in
      for q = !r to !re - 1 do
        let c = ord.(q) in
        let ia = f.fc.(c) in
        let ib = if ia = keys.(c) lsr 32
                 then keys.(c) land 0xffffffff
                 else keys.(c) lsr 32 in
        let a = vs.(ia) and b = vs.(ib) in
        let dx = b.x -. a.x and dy = b.y -. a.y and dz = b.z -. a.z in
        let l2 = dx *. dx +. dy *. dy +. dz *. dz in
        if l2 > eps *. eps then begin
          if not !shared then begin
            shared := true;
            cand.il <- 0;
            let lox = min a.x b.x and loy = min a.y b.y
            and loz = min a.z b.z in
            let hix = max a.x b.x and hiy = max a.y b.y
            and hiz = max a.z b.z in
            let flox = lox -. eps *. 3. and floy = loy -. eps *. 3.
            and floz = loz -. eps *. 3. in
            let fhix = hix +. eps *. 3. and fhiy = hiy +. eps *. 3.
            and fhiz = hiz +. eps *. 3. in
            let x0 = int_of_float (floor ((lox -. eps) /. h)) in
            let y0 = int_of_float (floor ((loy -. eps) /. h)) in
            let z0 = int_of_float (floor ((loz -. eps) /. h)) in
            let x1 = int_of_float (floor ((hix +. eps) /. h)) in
            let y1 = int_of_float (floor ((hiy +. eps) /. h)) in
            let z1 = int_of_float (floor ((hiz +. eps) /. h)) in
            let cells = (x1-x0+1) * (y1-y0+1) * (z1-z0+1) in
            if cells <= 4096 then begin
              (* only the cells along the edge (upstream passes) *)
              let far = eps *. 4. in
              for x = x0 to x1 do
                let tx0 = ref 0. and tx1 = ref 1. in
                if cells > 8 then passes a.x dx x h far tx0 tx1;
                let ya, yb =
                  if cells > 8 then begin
                    let u = a.y +. dy *. !tx0 in
                    let v = a.y +. dy *. !tx1 in
                    (max y0 (int_of_float
                               (floor ((min u v -. far) /. h))),
                     min y1 (int_of_float
                               (floor ((max u v +. far) /. h))))
                  end else (y0, y1) in
                for y = ya to yb do
                  let za, zb =
                    if cells > 8 then begin
                      let t0 = ref !tx0 and t1 = ref !tx1 in
                      passes a.y dy y h far t0 t1;
                      let pp = a.z +. dz *. !t0 in
                      let qq = a.z +. dz *. !t1 in
                      (max z0 (int_of_float
                                 (floor ((min pp qq -. far) /. h))),
                       if !t0 > !t1 then z0 - 1
                       else min z1 (int_of_float
                                      (floor ((max pp qq +. far)
                                              /. h))))
                    end else (z0, z1) in
                  for z = za to zb do
                    let e = ref grid.head.(pgrid_hash grid x y z) in
                    while !e >= 0 do
                      let vi = n - 1 - !e in
                      e := grid.e_next.(!e);
                      if vi <> ia && vi <> ib then begin
                        let p = vs.(vi) in
                        (* upstream near_box: only this cell's points *)
                        if int_of_float (floor (p.x /. h)) = x
                           && int_of_float (floor (p.y /. h)) = y
                           && int_of_float (floor (p.z /. h)) = z
                           && p.x >= flox && p.x <= fhix &&
                           p.y >= floy && p.y <= fhiy &&
                           p.z >= floz && p.z <= fhiz
                        then ibuf_push cand vi
                      end
                    done
                  done
                done
              done
            end else
              for vi = 0 to n - 1 do
                if vi <> ia && vi <> ib then ibuf_push cand vi
              done
          end;
          (* opposite direction hits are the same segment
             read backwards *)
          let assign seg rev =
            if seg >= 0 then begin
              keys.(c) <- -(seg * 2 + rev) - 2;
              insert_total := !insert_total + seg_len.ib.(seg)
            end in
          if !cache_seg <> -2 && !cache_a = ia && !cache_b = ib then
            assign !cache_seg 0
          else if !cache_seg <> -2 && !cache_a = ib && !cache_b = ia
          then assign !cache_seg 1
          else begin
            hv.il <- 0;
            (* back-to-front: the old consed candidate order *)
            for ci = cand.il - 1 downto 0 do
              let vi = cand.ib.(ci) in
              let p = vs.(vi) in
              let px = p.x -. a.x and py = p.y -. a.y
              and pz = p.z -. a.z in
              let t = (px *. dx +. py *. dy +. pz *. dz) /. l2 in
              if t > 1e-9 && t < 1. -. 1e-9 then begin
                let qx = px -. dx *. t and qy = py -. dy *. t
                and qz = pz -. dz *. t in
                let h2 = qx *. qx +. qy *. qy +. qz *. qz in
                (* upstream thread_edges: three corners closer
                   than twice the weld distance must not each be
                   put in the edge opposite (the triangle goes
                   round twice); only the longest edge, whose
                   altitude is smallest for its length, gets
                   the opposite corner *)
                if h2 <= eps *. eps *. 4.
                   && h2 < l2 *. min (t *. (2. -. t))
                              (1. -. t *. t) then begin
                  if hv.il = Array.length !ht then begin
                    let nb = Array.make (2 * hv.il) 0. in
                    Array.blit !ht 0 nb 0 hv.il; ht := nb
                  end;
                  !ht.(hv.il) <- t;
                  ibuf_push hv vi
                end
              end
            done;
            let seg =
              if hv.il = 0 then -1
              else begin
                let seg = seg_start.il in
                ibuf_push seg_start hit_buf.il;
                ibuf_push seg_len hv.il;
                if hv.il = 1 then ibuf_push hit_buf hv.ib.(0)
                else begin
                  let idx = Array.init hv.il (fun i -> i) in
                  Array.stable_sort (fun i j ->
                    let cmp = compare !ht.(i) !ht.(j) in
                    if cmp <> 0 then cmp else compare j i) idx;
                  for t = 0 to hv.il - 1 do
                    ibuf_push hit_buf hv.ib.(idx.(t))
                  done
                end;
                seg
              end in
            cache_a := ia; cache_b := ib; cache_seg := seg;
            assign seg 0
          end
        end
      done;
      r := !re
      end
    done;
    (* rebuild faces, inserting hits; repair repeated-vertex
       faces.  Output capacity is exact-bounded by corners +
       hit insertions (repair only drops). *)
    let out_fc = Array.make (nc + !insert_total) 0 in
    let out_fo = ibuf_create (nf + 1) in
    let pos = ref 0 in
    let append_list l =
      ibuf_push out_fo !pos;
      List.iter (fun v -> out_fc.(!pos) <- v; incr pos) l in
    (* grid chains are dead: reuse as the stamp array *)
    let seen = grid.e_next in
    Array.fill seen 0 (Array.length seen) 0;
    let stamp = ref 0 in
    for fi = 0 to nf - 1 do
      let s = f.fo.(fi) and e = f.fo.(fi + 1) in
      let k = e - s in
      incr stamp;
      let plain = ref (k >= 3) in
      for j = s to e - 1 do
        let v = f.fc.(j) in
        if seen.(v) = !stamp || keys.(j) < -1 then plain := false;
        seen.(v) <- !stamp
      done;
      if !plain then begin
        ibuf_push out_fo !pos;
        Array.blit f.fc s out_fc !pos k;
        pos := !pos + k
      end else begin
        let nf_list = ref [] in
        for j = s to e - 1 do
          let v = f.fc.(j) in
          nf_list := v :: !nf_list;
          let hs = keys.(j) in
          if hs < -1 then begin
            let hs = -hs - 2 in
            let seg = hs / 2 in
            let st = seg_start.ib.(seg) and ln = seg_len.ib.(seg) in
            if hs land 1 = 0 then
              for t = 0 to ln - 1 do
                let w = hit_buf.ib.(st + t) in
                if List.hd !nf_list <> w then nf_list := w :: !nf_list
              done
            else
              for t = ln - 1 downto 0 do
                let w = hit_buf.ib.(st + t) in
                if List.hd !nf_list <> w then nf_list := w :: !nf_list
              done
          end
        done;
        let nf_list = List.rev !nf_list in
        incr stamp;
        let plain2 = ref (List.length nf_list >= 3) in
        List.iter (fun v ->
          if seen.(v) = !stamp then plain2 := false;
          seen.(v) <- !stamp) nf_list;
        if !plain2 then append_list nf_list
        else begin
          (* pieces consed as the list form consed out_faces,
             then appended in that list's order, which is the
             order the final List.rev produced *)
          let pieces = ref [] in
          let nf_r = ref (drop_spikes nf_list) in
          (* cut out-and-back loops at the innermost reversed pair *)
          let cutting = ref true in
          while !cutting do
            let a = Array.of_list !nf_r in
            let k = Array.length a in
            let cut = ref (0, k) in
            for i = 0 to k - 1 do
              for j = i + 1 to k - 1 do
                if j - i < snd !cut - fst !cut
                   && a.(j) = a.((i+1) mod k)
                   && a.((j+1) mod k) = a.(i)
                then cut := (i, j)
              done
            done;
            if snd !cut = k then cutting := false
            else begin
              let i, j = !cut in
              if j - i > 3 then
                pieces := List.init (j - i - 1)
                  (fun x -> a.(i + 1 + x)) :: !pieces;
              nf_r := List.filteri (fun x _ -> x <= i || x > j) !nf_r
            end
          done;
          if List.length !nf_r >= 3 then pieces := !nf_r :: !pieces;
          List.iter append_list !pieces
        end
      end
    done;
    ibuf_push out_fo !pos;
    { fv = vs; fc = out_fc;
      fo = (if out_fo.il = Array.length out_fo.ib then out_fo.ib
            else Array.sub out_fo.ib 0 out_fo.il) }
  end

let thread_edges_gen (m : Mesh.mesh) eps skip =
  if Array.length m.Mesh.verts = 0 then m
  else mesh_of_flat (thread_flat (flat_of_mesh m) eps skip)

let thread_edges (m : Mesh.mesh) eps = thread_edges_gen m eps None

let thread_edges_skip (m : Mesh.mesh) eps skip =
  thread_edges_gen m eps (Some skip)

let fix_tjunctions (m : Mesh.mesh) eps = thread_edges m eps

(* upstream boundary_loops, flat form: cancel forward/backward
   edge pairs, successors unique, walk unpaired edges.  The
   paired set is the last min(fwd,bwd) of each direction in
   run order (the old form consed both lists and paired
   heads), marked in one reverse pass, no tuple list. *)
let boundary_loops_flat (f : flat_mesh) =
  let nf = Array.length f.fo - 1 in
  let ne = f.fo.(nf) in
  let ea = f.fc in
  let keys = Array.make ne 0 in
  for fi = 0 to nf - 1 do
    let s = f.fo.(fi) and e = f.fo.(fi + 1) in
    for j = s to e - 1 do
      let ia = ea.(j) in
      let ib = ea.(if j + 1 < e then j + 1 else s) in
      keys.(j) <- if ia < ib then (ia lsl 32) lor ib
                   else (ib lsl 32) lor ia
    done
  done;
  (* b-index recovered from packed key + a-index *)
  let eb_of c =
    let ia = ea.(c) in
    if ia = keys.(c) lsr 32 then keys.(c) land 0xffffffff
    else keys.(c) lsr 32 in
  let alive = Bytes.make ne '\001' in
  let ord = sort_ord_by_keys ne keys in
  let r = ref 0 in
  while !r < ne do
    let key = keys.(ord.(!r)) in
    let re = ref (!r + 1) in
    while !re < ne && keys.(ord.(!re)) = key do incr re done;
    let fwd = ref 0 and bwd = ref 0 in
    for q = !r to !re - 1 do
      let i = ord.(q) in
      if ea.(i) < eb_of i then incr fwd else incr bwd
    done;
    let rf = ref (min !fwd !bwd) and rb = ref (min !fwd !bwd) in
    for q = !re - 1 downto !r do
      let i = ord.(q) in
      if ea.(i) < eb_of i then begin
        if !rf > 0 then begin Bytes.set alive i '\000'; decr rf end
      end else if !rb > 0 then begin
        Bytes.set alive i '\000'; decr rb
      end
    done;
    r := !re
  done;
  let rest_a = Array.make ne 0 and rest_b = Array.make ne 0 in
  let nr = ref 0 in
  for i = 0 to ne - 1 do
    if Bytes.get alive i <> '\000' then begin
      rest_a.(!nr) <- ea.(i); rest_b.(!nr) <- eb_of i; incr nr
    end
  done;
  if !nr < 3 then None
  else begin
    let nv = Array.length f.fv in
    let next = Array.make nv (-1) in
    let ok = ref true in
    for i = 0 to !nr - 1 do
      let a = rest_a.(i) in
      if next.(a) >= 0 then ok := false;
      next.(a) <- rest_b.(i)
    done;
    if not !ok then None
    else begin
      let used = Array.make nv false in
      let loops = ref [] and total = ref 0 in
      for i = 0 to !nr - 1 do
        let a = rest_a.(i) in
        if not used.(a) then begin
          let loop = ref [] and cur = ref a in
          let walking = ref true in
          while !walking do
            if used.(!cur) then walking := false
            else begin
              used.(!cur) <- true;
              loop := f.fv.(!cur) :: !loop;
              let b = next.(!cur) in
              if b < 0 then (ok := false; walking := false)
              else begin cur := b; if !cur = a then walking := false end
            end
          done;
          if !cur <> a then ok := false;
          total := !total + List.length !loop;
          loops := List.rev !loop :: !loops
        end
      done;
      if not !ok || !total <> !nr then None
      else Some (List.rev !loops)
    end
  end

let boundary_loops (m : Mesh.mesh) =
  boundary_loops_flat (flat_of_mesh m)

(* upstream ring_shape/lone_loop: Newell normal + convexity,
   collinear points allowed *)
let ring_shape r =
  let a = Array.of_list r in let k = Array.length a in
  let n = ref zero in
  for i = 0 to k - 1 do
    let p = a.(i) and q = a.((i+1) mod k) in
    n := { x = !n.x +. (p.y -. q.y) *. (p.z +. q.z);
           y = !n.y +. (p.z -. q.z) *. (p.x +. q.x);
           z = !n.z +. (p.x -. q.x) *. (p.y +. q.y) }
  done;
  let n = norm !n in
  let convex = ref true in
  for i = 0 to k - 1 do
    let e1 = sub a.((i+1) mod k) a.(i) in
    let e2 = sub a.((i+2) mod k) a.((i+1) mod k) in
    if dot (cross e1 e2) n < -1e-9 *. (len e1 *. len e2) then
      convex := false
  done;
  (n, !convex)


(* upstream proj2/area2/cross2/seg_cross/pt_in_loop *)
let proj2 p n =
  let ax = abs_float n.x and ay = abs_float n.y and az = abs_float n.z in
  if az >= ax && az >= ay then (if n.z > 0. then (p.x, p.y) else (p.y, p.x))
  else if ax >= ay then (if n.x > 0. then (p.y, p.z) else (p.z, p.y))
  else if n.y > 0. then (p.z, p.x) else (p.x, p.z)

let area2 l =
  (* upstream 1.3.2: loop point as origin, long translation
     cannot erase its area *)
  match l with
  | [] -> 0.
  | o :: _ ->
    let a = Array.of_list l and k = List.length l in
    let s = ref 0. in
    for i = 0 to k - 1 do
      let (ox, oy) = o and (ax, ay) = a.(i)
      and (bx, by) = a.((i+1) mod k) in
      s := !s +. (ax -. ox) *. (by -. oy)
                 -. (ay -. oy) *. (bx -. ox)
    done;
    !s *. 0.5

let cross2 (ox,oy) (ax,ay) (bx,by) =
  (ax -. ox) *. (by -. oy) -. (ay -. oy) *. (bx -. ox)

let seg_cross a b c d =
  let d1 = cross2 a b c and d2 = cross2 a b d in
  let d3 = cross2 c d a and d4 = cross2 c d b in
  ((d1 > 0. && d2 < 0.) || (d1 < 0. && d2 > 0.)) &&
  ((d3 > 0. && d4 < 0.) || (d3 < 0. && d4 > 0.))

let pt_in_loop (px,py) l =
  let a = Array.of_list l and k = List.length l in
  let c = ref false in
  for i = 0 to k - 1 do
    let ax,ay = a.(i) and bx,by = a.((i+1) mod k) in
    if (ay > py) <> (by > py) then begin
      let x = ax +. (py -. ay) /. (by -. ay) *. (bx -. ax) in
      if x > px then c := not !c
    end
  done;
  !c

(* upstream loop_blocks: segment crosses a loop edge or passes
   through a corner of it (a bridge through a corner folds the
   ring over itself) *)
let loop_blocks p q l =
  let (x, y) = (fst q -. fst p, snd q -. snd p) in
  let l2 = x *. x +. y *. y in
  let a = Array.of_list l in let k = Array.length a in
  if k = 0 then false
  else begin
    let hit = ref false in
    let c = ref a.(k - 1) in
    let d1 = ref (cross2 p q !c) in
    for i = 0 to k - 1 do
      let d = a.(i) in
      let d2 = cross2 p q d in
      if abs_float d2 <= 1e-9 *. l2 then begin
        let t = (fst d -. fst p) *. x +. (snd d -. snd p) *. y in
        if t > 0. && t < l2 then hit := true
      end;
      if (!d1 > 0. && d2 < 0.) || (!d1 < 0. && d2 > 0.) then begin
        let d3 = cross2 !c d p and d4 = cross2 !c d q in
        if (d3 > 0. && d4 < 0.) || (d3 < 0. && d4 > 0.) then hit := true
      end;
      c := d; d1 := d2
    done;
    !hit
  end

(* upstream bridge_pick: closest ring vertex visible from hp *)
let bridge_pick ring2 hp loops2 rest =
  let a = Array.of_list ring2 in let k = Array.length a in
  let dist = Array.map (fun (x, y) ->
    let dx = x -. fst hp and dy = y -. snd hp in
    dx *. dx +. dy *. dy) a in
  let ord = Array.init k (fun i -> i) in
  Array.stable_sort (fun i j ->
    if dist.(i) < dist.(j) then -1
    else if dist.(i) > dist.(j) then 1 else 0) ord;
  let rec go oi =
    if oi >= k then None
    else
      let j = ord.(oi) in
      let q = a.(j) in
      let pv = a.((j + k - 1) mod k) and nx = a.((j+1) mod k) in
      let convex_q = cross2 pv q nx > 0. in
      let inside_cone =
        if convex_q then cross2 pv q hp > 0. && cross2 q nx hp > 0.
        else not (cross2 pv q hp <= 0. && cross2 q nx hp <= 0.) in
      if not inside_cone
         || List.exists (fun h -> loop_blocks hp q loops2.(h)) rest
         || loop_blocks hp q ring2
      then go (oi + 1) else Some j in
  go 0

(* upstream splice: ring[..=pick], hole from hv around, ring[pick..] *)
let splice ring pick hole hv =
  let ha = Array.of_list hole and hk = List.length hole in
  let before = List.filteri (fun i _ -> i <= pick) ring in
  let after = List.filteri (fun i _ -> i >= pick) ring in
  before @ List.init (hk + 1) (fun t -> ha.((hv + t) mod hk)) @ after

(* upstream ear_clip (csg.rt) over clip_ears (mesh.rt): clips
   ears of the ring, always the lowest-index corner to look at;
   a corner that is no ear stays so until a neighbour or the
   point found in its triangle goes. A point equal in
   coordinates to an ear corner does not block it (the bridge
   duplicates), nor does one outside by more than tol of a
   side's length count inside. Returns triangles plus the
   corners left, or None if more than three are left. *)
let ear_clip_tol ring2 tol =
  let pts = Array.of_list ring2 in
  let n = Array.length pts in
  if n > 100003 then None
  else begin
    let xs = Array.map fst pts and ys = Array.map snd pts in
    let prev = Array.init n (fun i -> (i + n - 1) mod n) in
    let next = Array.init n (fun i -> (i + 1) mod n) in
    let left = ref n in
    (* upstream Ears: todo as a bitset, none before word [at] *)
    let todo = Array.make ((n + 59) / 60) 0 in
    let at = ref 0 in
    let mark i =
      todo.(i / 60) <- todo.(i / 60) lor (1 lsl (i mod 60));
      if i / 60 < !at then at := i / 60 in
    for i = 0 to n - 1 do mark i done;
    at := 0;
    let pick () =
      let r = ref (-1) in
      while !r < 0 && !at < Array.length todo do
        let w = todo.(!at) in
        if w <> 0 then begin
          todo.(!at) <- w land (w - 1);
          let low = w land (-w) in
          let bit = ref 0 and v = ref low in
          if !v >= 1 lsl 32 then (v := !v lsr 32; bit := !bit + 32);
          if !v >= 1 lsl 16 then (v := !v lsr 16; bit := !bit + 16);
          if !v >= 1 lsl 8 then (v := !v lsr 8; bit := !bit + 8);
          if !v >= 1 lsl 4 then (v := !v lsr 4; bit := !bit + 4);
          if !v >= 1 lsl 2 then (v := !v lsr 2; bit := !bit + 2);
          if !v >= 2 then bit := !bit + 1;
          r := !at * 60 + !bit
        end else incr at
      done;
      !r in
    let blocked = Array.make n (-1) in
    let head = Array.make n (-1) in
    (* blocked-by entries in a growable array, indexed directly *)
    let blist = ref (Array.make (max 64 n) (-1, -1)) in
    let blen = ref 0 in
    let tris = ref [] in
    let found i q =
      blocked.(i) <- q;
      if q = i then ()
      else if q >= 0 then begin
        if !blen = Array.length !blist then begin
          let bigger = Array.make (!blen * 2) (-1, -1) in
          Array.blit !blist 0 bigger 0 !blen; blist := bigger
        end;
        (!blist).(!blen) <- (i, head.(q));
        head.(q) <- !blen; incr blen
      end else begin
        let a = prev.(i) and c = next.(i) in
        next.(a) <- c; prev.(c) <- a; next.(i) <- -1;
        decr left;
        mark a; mark c;
        let e = ref head.(i) in
        while !e >= 0 do
          let (j, more) = (!blist).(!e) in
          if blocked.(j) = i && next.(j) >= 0 then mark j;
          e := more
        done
      end in
    (* upstream holds bbox prefilter: with a wide ear, only
       points in the triangle box (grown by pad) can be inside *)
    let pad =
      let lox = ref infinity and loy = ref infinity in
      let hix = ref neg_infinity and hiy = ref neg_infinity in
      for i = 0 to n - 1 do
        lox := min !lox xs.(i); loy := min !loy ys.(i);
        hix := max !hix xs.(i); hiy := max !hiy ys.(i)
      done;
      1e-6 *. ((!hix -. !lox) +. (!hiy -. !loy)) in
    let searching = ref true in
    while !left > 3 && !searching do
      let ib = pick () in
      if ib < 0 then searching := false
      else begin
        let ia = prev.(ib) and ic = next.(ib) in
        let ax = xs.(ia) and ay = ys.(ia) in
        let bx = xs.(ib) and by = ys.(ib) in
        let cx = xs.(ic) and cy = ys.(ic) in
        let area = (bx -. ax) *. (cy -. ay) -. (by -. ay) *. (cx -. ax) in
        let q = ref ib in
        if area > 0. then begin
          let d2ab = (bx -. ax) *. (bx -. ax) +. (by -. ay) *. (by -. ay) in
          let d2bc = (cx -. bx) *. (cx -. bx) +. (cy -. by) *. (cy -. by) in
          let d2ca = (ax -. cx) *. (ax -. cx) +. (ay -. cy) *. (ay -. cy) in
          let wide = area > 1e-6 *. max d2ab (max d2bc d2ca) in
          let lox = min ax (min bx cx) -. pad in
          let loy = min ay (min by cy) -. pad in
          let hix = max ax (max bx cx) +. pad in
          let hiy = max ay (max by cy) +. pad in
          let holds i =
            let px = xs.(i) and py = ys.(i) in
            next.(i) >= 0
            && not (px = ax && py = ay)
            && not (px = bx && py = by)
            && not (px = cx && py = cy)
            && (not wide
                || (px >= lox && px <= hix && py >= loy && py <= hiy))
            && ((ax -. cx) *. (py -. cy) -. (ay -. cy) *. (px -. cx) >= 0.
                && (bx -. ax) *. (py -. ay) -. (by -. ay) *. (px -. ax) >= 0.
                && (cx -. bx) *. (py -. by) -. (cy -. by) *. (px -. bx) >= 0.
                || (tol > 0.
                    && (bx -. ax) *. (py -. ay) -. (by -. ay) *. (px -. ax)
                       >= -. tol *. d2ab
                    && (cx -. bx) *. (py -. by) -. (cy -. by) *. (px -. bx)
                       >= -. tol *. d2bc
                    && (ax -. cx) *. (py -. cy) -. (ay -. cy) *. (px -. cx)
                       >= -. tol *. d2ca)) in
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
        if !q < 0 then tris := [ia; ib; ic] :: !tris;
        found ib !q
      end
    done;
    let rest = List.filter (fun i -> next.(i) >= 0)
                 (List.init n (fun i -> i)) in
    if List.length rest > 3 then None
    else Some (List.rev !tris @ [rest])
  end

let ear_clip ring2 = ear_clip_tol ring2 0.

(* upstream covers: ears cover the ring once iff the last
   triangle is not the wrong way round *)
let covers tris ring2 =
  match tris with
  | None -> false
  | Some [] -> false
  | Some ts ->
    let last = List.nth ts (List.length ts - 1) in
    (match last with
     | [i; j; k] ->
       let a = Array.of_list ring2 in
       let kk = Array.length a in
       let s = ref 0. in
       for t = 0 to kk - 1 do
         let x1, y1 = a.(t) and x2, y2 = a.((t + 1) mod kk) in
         s := !s +. x1 *. y2 -. x2 *. y1
       done;
       cross2 a.(i) a.(j) a.(k) >= -1e-9 *. (!s *. 0.5)
     | _ -> false)

(* upstream convex_merge (Hertel-Mehlhorn): one pass over the
   edges shared by exactly two triangles, in edge-key order,
   dropping a diagonal while the merged piece stays convex at
   the diagonal's endpoints (tol scaled by edge lengths) *)
let convex_merge tris pts =
  let polys = Array.of_list (List.map Array.of_list tris) in
  let np = Array.length polys in
  let xs = Array.map fst pts and ys = Array.map snd pts in
  let alive = Array.make np true in
  let owner = Array.init np (fun i -> i) in
  let rec find_owner p =
    if owner.(p) = p then p else find_owner owner.(p) in
  (* shared edges sorted by packed key, upstream edge-key order *)
  let ekeys = Array.make (np * 3) (0, 0) and en = ref 0 in
  Array.iteri (fun i t ->
    if Array.length t = 3 then begin
      let key u v = if u < v then (u lsl 32) lor v else (v lsl 32) lor u in
      ekeys.(!en) <- (key t.(0) t.(1), i); incr en;
      ekeys.(!en) <- (key t.(1) t.(2), i); incr en;
      ekeys.(!en) <- (key t.(2) t.(0), i); incr en
    end) polys;
  let earr = Array.sub ekeys 0 !en in
  Array.stable_sort (fun (a, _) (b, _) -> if a < b then -1 else if a > b then 1 else 0) earr;
  let find_dir arr a b =
    let k = Array.length arr in
    let r = ref (-1) in
    for i = 0 to k - 1 do
      if !r < 0 && arr.(i) = a && arr.((i + 1) mod k) = b
      then r := i
    done;
    !r in
  let r = ref 0 in
  while !r < Array.length earr do
    let key = fst earr.(!r) in
    let re = ref (!r + 1) in
    while !re < Array.length earr && fst earr.(!re) = key do incr re done;
    if !re - !r = 2 then begin
      let a0 = key lsr 32 and b0 = key land 0xffffffff in
      let p = find_owner (snd earr.(!r))
      and q = find_owner (snd earr.(!r + 1)) in
      if p <> q && alive.(p) && alive.(q) then begin
        let pi = find_dir polys.(p) a0 b0 in
        let (a, b, pi) =
          if pi >= 0 then (a0, b0, pi)
          else (b0, a0, find_dir polys.(p) b0 a0) in
        if pi >= 0 then begin
          let qi = find_dir polys.(q) b a in
          if qi >= 0 then begin
            let pa = polys.(p) and pk = Array.length polys.(p) in
            let qa = polys.(q) and qk = Array.length polys.(q) in
            let m = pk + qk - 2 in
            let merged = Array.make m 0 in
            for j = 0 to pk - 1 do
              merged.(j) <- pa.((pi + 1 + j) mod pk)
            done;
            for j = 0 to qk - 3 do
              merged.(pk + j) <- qa.((qi + 2 + j) mod qk)
            done;
            let ok_at i =
              let pv = merged.((i + m - 1) mod m) in
              let c = merged.(i) in
              let nx = merged.((i + 1) mod m) in
              let scale =
                (abs_float (xs.(c) -. xs.(pv))
                 +. abs_float (ys.(c) -. ys.(pv)))
                *. (abs_float (xs.(nx) -. xs.(c))
                    +. abs_float (ys.(nx) -. ys.(c))) in
              (xs.(c) -. xs.(pv)) *. (ys.(nx) -. ys.(pv))
              -. (ys.(c) -. ys.(pv)) *. (xs.(nx) -. xs.(pv))
              >= -1e-12 *. scale in
            if ok_at (pk - 1) && ok_at 0 then begin
              polys.(p) <- merged;
              alive.(q) <- false;
              owner.(q) <- p
            end
          end
        end
      end
    end;
    r := !re
  done;
  let out = ref [] in
  for i = np - 1 downto 0 do
    if alive.(i) then out := Array.to_list polys.(i) :: !out
  done;
  !out

(* upstream triangulate_loops: outer loops CCW about n, holes CW;
   bridge holes, ear clip, convex merge (one Hertel-Mehlhorn pass) *)
let triangulate_loops loops n =
  let loops3 = List.filter_map (fun l ->
    let a = Array.of_list l and k = List.length l in
    let o = List.filteri (fun i b ->
      let pa = a.((i + k - 1) mod k) and c = a.((i+1) mod k) in
      len (cross (sub b pa) (sub c b))
      > 1e-12 *. (len (sub b pa) *. len (sub c b) +. 1e-30)) l in
    if List.length o >= 3 then Some o else None) loops in
  let loops3 = Array.of_list loops3 in
  let loops2 = Array.map (List.map (fun p -> proj2 p n)) loops3 in
  let areas = Array.map area2 loops2 in
  let outers = ref [] and holes = ref [] in
  Array.iteri (fun i _ ->
    if areas.(i) > 0. then outers := i :: !outers
    else holes := i :: !holes) loops2;
  let outers = List.rev !outers and holes = List.rev !holes in
  let assigned = Array.make (Array.length loops2) (-1) in
  let ok = ref true in
  List.iter (fun h ->
    List.iter (fun o ->
      if pt_in_loop (List.hd loops2.(h)) loops2.(o) then
        if assigned.(h) < 0
           || areas.(o) < areas.(assigned.(h))
        then assigned.(h) <- o) outers;
    if assigned.(h) < 0 then ok := false) holes;
  let result = ref [] in
  List.iter (fun o ->
    if !ok then begin
      let ring3 = ref loops3.(o) in
      let ring2 = ref loops2.(o) in
      let hs = List.filter (fun h -> assigned.(h) = o) holes in
      if hs = [] && snd (ring_shape !ring3) then
        result := !ring3 :: !result
      else begin
        (* bridge holes by decreasing max x *)
        let maxx l =
          let a = Array.of_list l in
          let bi = ref 0 in
          Array.iteri (fun i (x,_) -> if x > fst a.(!bi) then bi := i) a;
          (!bi, fst a.(!bi)) in
        (* decreasing max x, those of a column by y *)
        let hmax = List.map (fun h -> (h, maxx loops2.(h))) hs in
        let hkey h =
          let (i, x) = List.assoc h hmax in
          x -. snd (List.nth loops2.(h) i) *. 1e-9 in
        let hs = List.sort (fun h1 h2 ->
          compare (hkey h2) (hkey h1)) hs in
        let rest = ref hs in
        List.iter (fun h ->
          if !ok then begin
            let hv = fst (List.assoc h hmax) in
            let hp = List.nth loops2.(h) hv in
            match bridge_pick !ring2 hp loops2 !rest with
            | None -> ok := false
            | Some pick ->
              ring2 := splice !ring2 pick loops2.(h) hv;
              ring3 := splice !ring3 pick loops3.(h) hv;
              rest := List.filter (fun x -> x <> h) !rest
          end) hs;
        if !ok then begin
          (* where corners are in line, clip again with corners
             near an ear's edge counted as inside, and keep that
             if it covers the ring once *)
          let tris = timed "ear" (fun () -> ear_clip !ring2) () in
          let tris =
            if covers tris !ring2 then tris
            else
              let again = ear_clip_tol !ring2 1e-9 in
              if covers again !ring2 then again else tris in
          match tris with
          | None -> ok := false
          | Some tris ->
            let pts = Array.of_list !ring2 in
            let r3 = Array.of_list !ring3 in
            List.iter (fun p ->
              result := List.map (fun i -> r3.(i)) p :: !result)
              (timed "convex_merge" (fun () -> convex_merge tris pts) ())
        end
      end
    end) outers;
  if !ok then Some (List.rev !result) else None

(* upstream merge_group: outline of coplanar fragments of one
   source polygon. In upstream's BSP boolean (boolean_impl)
   merge_fragments runs with general=false, so only a single
   convex loop merges; general=true (untangle, and the local
   boolean's merge_fragments) also triangulates non-convex and
   holed outlines. The local boolean's face_region parts bypass
   merge_fragments entirely (id = MAX): each original face is
   re-triangulated as one region, and nothing at either exit
   re-merges across source ids / coplanar planes. *)

(* upstream merge_group(g, general): weld eps = 1e-9 * group
   diag, fix T-junctions, boundary loops; a lone loop merges
   only facing g's normal (dot >= 0.5), convex as itself, and
   non-convex or holed outlines only when general, via
   triangulate_loops (ear_clip + convex_merge). No area or
   face-count acceptance gate upstream. *)
let merge_group g general =
  let nv = List.fold_left (fun a p -> a + List.length p.v) 0 g in
  let verts = Array.make nv zero and vi = ref 0 in
  let nf = List.length g in
  let fc = Array.make nv 0 and fo = Array.make (nf + 1) 0 in
  let fi = ref 0 in
  List.iter (fun p ->
    fo.(!fi) <- !vi; incr fi;
    List.iter (fun v ->
      verts.(!vi) <- v; fc.(!vi) <- !vi; incr vi) p.v) g;
  fo.(nf) <- !vi;
  (* scale with the group, not a metre *)
  let eps = 1e-9 *. max 1e-12 (flat_diag verts) in
  let m = timed "mg_weld" (fun () ->
    weld_flat ~own:true { fv = verts; fc; fo } eps) () in
  match timed "mg_boundary" (fun () ->
         boundary_loops_flat
           (timed "mg_thread" (fun () -> thread_flat m eps None) ())) () with
  | Some [loop] ->
    let n, convex = ring_shape loop in
    if dot n (List.hd g).n < 0.5 then None
    else if convex then Some [loop]
    else if not general then None
    else timed "mg_triang" (fun () -> triangulate_loops [loop] (List.hd g).n) ()
  | Some loops ->
    if not general then None
    else timed "mg_triang" (fun () -> triangulate_loops loops (List.hd g).n) ()
  | None -> None

(* upstream merge_fragments(ps, originals, general): fragment
   sets covering the whole source area become the original
   polygon; a polygon without corners stands for all of its
   source, turned over if its tag is ON_OPP; partially kept
   polygons merge their fragments into one outline via
   merge_group(g, general), replacing the group whenever it
   returns Some. face_region parts (id = -1, upstream MAX)
   pass through untouched. *)
let merge_fragments_gen ps originals general =
  let n = Array.length originals in
  (* area.(i) fragment area sum; area.(n+i) original area,
     nan until first needed.  count.(i) negated once the
     whole-original replacement has been emitted. *)
  let area = Array.make (2 * n) 0. in
  for i = 0 to n - 1 do area.(n + i) <- nan done;
  let count = Array.make n 0 in
  List.iter (fun p ->
    if p.id >= 0 && p.id < n then begin
      if p.v <> [] then
        area.(p.id) <- area.(p.id) +. poly_area p;
      count.(p.id) <- count.(p.id) + 1
    end) ps;
  let groups = Array.make n [] in
  let out_rev = ref [] in
  List.iter (fun p ->
    if p.id >= 0 && p.id < n
       && (count.(p.id) > 1 || count.(p.id) < -1) then begin
      let orig_area =
        if area.(n + p.id) = area.(n + p.id) then area.(n + p.id)
        else begin
          let a = poly_area originals.(p.id) in
          area.(n + p.id) <- a; a
        end in
      if abs_float (area.(p.id) -. orig_area)
         <= 1e-9 *. max orig_area 1e-12 +. 1e-15 then begin
        if count.(p.id) > 0 then begin
          count.(p.id) <- - count.(p.id);
          let q = originals.(p.id) in
          out_rev := (if dot q.n p.n < 0. then flip_poly q else q) :: !out_rev
        end
      end else
        groups.(p.id) <- p :: groups.(p.id)
    end else if p.v = [] && p.id >= 0 && p.id < n then begin
      (* whole source polygon, turned over if tagged ON_OPP *)
      let q = originals.(p.id) in
      out_rev := (if p.tag = 2 then flip_poly q else q) :: !out_rev
    end else
      out_rev := p :: !out_rev) ps;
  (* groups pour after the ps pass, in id order, fragments
     in ps order (upstream merge_fragments) *)
  Array.iter (fun g_rev ->
    let g = List.rev g_rev in
    match g with
    | [] -> ()
    | [_] -> out_rev := List.rev_append g !out_rev
    | _ ->
      (match merge_group g general with
       | Some loops ->
         let h = List.hd g in
         List.iter (fun v ->
           out_rev := { h with v; tag = 0 } :: !out_rev) loops
       | None -> out_rev := List.rev_append g !out_rev)) groups;
  List.rev !out_rev

(* upstream untangle's merge_fragments(out, ps, true); the
   two-argument form ops.ml calls *)
let merge_fragments ps originals = merge_fragments_gen ps originals true

(* upstream from_polys(polys, mat, smooth, eps, seed):
   seed corners first (they keep their places through the
   weld), then every poly corner; weld at eps when eps > 0
   (the caller then threads), else cleanup (weld +
   fix_tjunctions at 1e-7 of the result's own diag) *)
(* upstream join_halves: join each two of the first n faces,
   one after the other, that are the triangles tri_mesh makes
   of one warped quad (warped_quad == 1) *)
let join_halves (m : Mesh.mesh) n =
  let out = ref [] in
  List.iteri (fun i f ->
    let joined = ref false in
    if i < n then
      (match f, !out with
       | [f0; f1; f2], q :: rest when List.length q = 3 ->
         let d =
           if List.nth q 0 = f0 && List.nth q 2 = f1 then Some f2
           else if List.nth q 0 = f1 && List.nth q 2 = f2 then Some f0
           else None in
         (match d with
          | Some d ->
            let quad = q @ [d] in
            if Mesh.quad_split m quad = 1 then begin
              out := quad :: rest; joined := true
            end
          | None -> ())
       | _ -> ());
    if not !joined then out := f :: !out) m.Mesh.faces;
  { m with Mesh.faces = List.rev !out }

let from_polys_gen polys eps seed =
  (* upstream: the HALF triangles go first *)
  let polys =
    let halves, rest =
      List.partition (fun p -> p.tag = half_tag) polys in
    halves @ rest in
  let nhalves =
    List.fold_left (fun a p -> if p.tag = half_tag then a + 1 else a)
      0 polys in
  let nseed = List.length seed in
  let nv = nseed + List.fold_left (fun a p -> a + List.length p.v) 0 polys in
  let verts = Array.make nv zero and vi = ref 0 in
  List.iter (fun v -> verts.(!vi) <- v; incr vi) seed;
  (* corners are the sequential vertex indices past the seed:
     flat form directly, no face lists for weld/thread to
     rebuild; materialised once at the exit *)
  let nf = List.length polys in
  let fc = Array.make (nv - nseed) 0 and fo = Array.make (nf + 1) 0 in
  let fi = ref 0 in
  List.iter (fun p ->
    fo.(!fi) <- !vi - nseed; incr fi;
    List.iter (fun v ->
      verts.(!vi) <- v; fc.(!vi - nseed) <- !vi; incr vi) p.v) polys;
  fo.(nf) <- !vi - nseed;
  let flat = { fv = verts; fc; fo } in
  let m =
    if eps > 0. && eps = eps && eps < infinity then
      mesh_of_flat
        (timed "fp_weld" (fun () -> weld_flat ~own:true flat eps) ())
    else begin
      let diag = flat_diag verts in
      if not (diag > 0.) || not (diag < infinity) then mesh_of_flat flat
      else
        let eps = 1e-7 *. diag in
        mesh_of_flat
          (timed "fp_thread" (fun () ->
             thread_flat
               (timed "fp_weld" (fun () -> weld_flat ~own:true flat eps) ())
               eps None) ())
    end in
  if nhalves > 1 then join_halves m nhalves else m

let from_polys polys = from_polys_gen polys 0. []

type op = Union | Subtract | Intersect

let bbox_overlap (a : Mesh.mesh) (b : Mesh.mesh) =
  let alo, ahi = Mesh.bbox a and blo, bhi = Mesh.bbox b in
  boxes_overlap alo ahi blo bhi eps

(* upstream classify: candidate = poly box near other mesh;
   non-candidates share component inside/outside by ray parity *)
let poly_box p =
  List.fold_left (fun (lo,hi) v ->
    ({x=min lo.x v.x; y=min lo.y v.y; z=min lo.z v.z},
     {x=max hi.x v.x; y=max hi.y v.y; z=max hi.z v.z}))
    (List.hd p.v, List.hd p.v) p.v

let mesh_tris (m : Mesh.mesh) =
  List.concat_map (fun f ->
    let vs = List.map (fun i -> m.Mesh.verts.(i)) f in
    let rec tris = function
      | a :: b :: (c :: _ as tl) -> (a,b,c) :: tris (a :: tl)
      | _ -> [] in
    tris vs) m.Mesh.faces

let ray_inside_tris tris p0 =
  (* upstream RayGrid::laps/inside: ray along +x, y/z offset
     by (pi, e) * 1e-10 * bbox diag, signed crossings *)
  let lo = ref (v3 1e300 1e300 1e300)
  and hi = ref (v3 (-1e300) (-1e300) (-1e300)) in
  List.iter (fun (a,b,c) ->
    List.iter (fun q ->
      lo := vmin !lo q; hi := vmax !hi q) [a;b;c]) tris;
  let s = len (vmax (sub !hi !lo) (v3 1e-9 1e-9 1e-9)) in
  let p = v3 p0.x (p0.y +. 3.1415926e-10 *. s)
             (p0.z +. 2.7182818e-10 *. s) in
  let laps = ref 0 in
  List.iter (fun (a,b,c) ->
    let d1 = (p.y -. b.y) *. (a.z -. b.z)
             -. (a.y -. b.y) *. (p.z -. b.z) in
    let d2 = (p.y -. c.y) *. (b.z -. c.z)
             -. (b.y -. c.y) *. (p.z -. c.z) in
    if d1 *. d2 >= 0. then begin
      let d3 = (p.y -. a.y) *. (c.z -. a.z)
               -. (c.y -. a.y) *. (p.z -. a.z) in
      let neg = d1 < 0. || d2 < 0. || d3 < 0. in
      let pos = d1 > 0. || d2 > 0. || d3 > 0. in
      if not (neg && pos) then begin
        let n = cross (sub b a) (sub c a) in
        if abs_float n.x >= 1e-300 then begin
          let x = a.x -. (n.y *. (p.y -. a.y)
                          +. n.z *. (p.z -. a.z)) /. n.x in
          if x > p.x then
            laps := !laps + (if n.x > 0. then 1 else -1)
        end
      end
    end) tris;
  !laps mod 2 <> 0

(* upstream classify(m, polys, other_grid, ray, pad): cand by
   other-box overlap, face_cand by face index, non-candidate
   face components share one ray.inside(middle) answer.
   polys are (poly, face) pairs; ray is over the other solid
   for points in m's box.  Candidate search here is exact
   box overlap: brute force under the size threshold,
   upstream Grid candidates above it, both exact. *)
let classify (m : Mesh.mesh) polys boxes other_boxes ray pad =
  let np = Array.length boxes and no = Array.length other_boxes in
  let cand = Array.make np false in
  if np * no <= grid_threshold then begin
    (* brute force beats building a grid at this size *)
    for i = 0 to np - 1 do
      let lo, hi = boxes.(i) in
      let found = ref false and j = ref 0 in
      while not !found && !j < no do
        let blo, bhi = other_boxes.(!j) in
        if boxes_overlap lo hi blo bhi pad then found := true;
        incr j
      done;
      cand.(i) <- !found
    done
  end else begin
    (* upstream Grid over the other side's boxes;
       candidates are exact-overlap filtered, as upstream *)
    let grid = grid_new other_boxes in
    Array.iteri (fun i (lo, hi) ->
      cand.(i) <- grid_candidates grid lo hi pad > 0) boxes
  end;
  let face_cand = Array.make (List.length m.Mesh.faces) false in
  List.iteri (fun i (_, fi) ->
    if cand.(i) then face_cand.(fi) <- true) polys;
  (* components of non-candidate faces *)
  let nv = Array.length m.Mesh.verts in
  let parent = Array.init nv (fun i -> i) in
  let rec find i = if parent.(i) = i then i
    else (parent.(i) <- find parent.(i); parent.(i)) in
  List.iteri (fun fi f ->
    if not face_cand.(fi) then
      match f with
      | v0 :: rest ->
        let r0 = find v0 in
        List.iter (fun v ->
          let r = find v in
          if r <> r0 then parent.(r) <- r0) rest
      | [] -> ()) m.Mesh.faces;
  let faces = Array.of_list m.Mesh.faces in
  let comp = Array.make nv 0 in
  let ins = Array.make np false in
  List.iteri (fun i (p, fi) ->
    if not cand.(i) then begin
      let r = find (List.hd faces.(fi)) in
      if comp.(r) = 0 then
        comp.(r) <- if ray (middle p.v) then 1 else 2;
      ins.(i) <- comp.(r) = 1
    end) polys;
  (cand, ins)

(* upstream sort_out: candidates in order; kept non-candidates
   append to out — here out is a reversed accumulator *)
let sort_out polys cand ins inner flip out =
  let c = ref [] in
  List.iteri (fun i p ->
    if cand.(i) then c := p :: !c
    else if ins.(i) = inner then
      out := (if flip then flip_poly p else p) :: !out) polys;
  List.rev !c


(* ---- upstream local boolean: face_region / split_local /
   local_polys (csg.rt), sides=false form.  Each face is kept,
   dropped, or cut only by the faces that may cross it; no BSP
   over the whole solid. ---- *)

let on_none = 0 and on_same = 1 and on_opp = 2

(* upstream centroid: area-weighted, robust for slivers *)
let centroid_poly p =
  match p.v with
  | [] -> zero
  | a :: rest ->
    let rec go cx cy cz aw = function
      | b :: (d :: _ as tl) ->
        let ux = b.x -. a.x and uy = b.y -. a.y and uz = b.z -. a.z in
        let vx = d.x -. a.x and vy = d.y -. a.y and vz = d.z -. a.z in
        let nx = uy *. vz -. uz *. vy in
        let ny = uz *. vx -. ux *. vz in
        let nz = ux *. vy -. uy *. vx in
        let ar = sqrt (nx *. nx +. ny *. ny +. nz *. nz) in
        let w = ar /. 3. in
        go (cx +. (a.x +. b.x +. d.x) *. w)
          (cy +. (a.y +. b.y +. d.y) *. w)
          (cz +. (a.z +. b.z +. d.z) *. w) (aw +. ar) tl
      | _ ->
        if aw > 0. then { x = cx /. aw; y = cy /. aw; z = cz /. aw }
        else middle p.v in
    go 0. 0. 0. 0. rest

let pt_in_convex c v n tol =
  match v with
  | [] -> true
  | first :: rest ->
    let rec go p = function
      | q :: tl ->
        let ex = q.x -. p.x and ey = q.y -. p.y and ez = q.z -. p.z in
        let nx = ey *. n.z -. ez *. n.y in
        let ny = ez *. n.x -. ex *. n.z in
        let nz = ex *. n.y -. ey *. n.x in
        let l = sqrt (nx *. nx +. ny *. ny +. nz *. nz) in
        not (l > 0. &&
             (nx *. (c.x -. p.x) +. ny *. (c.y -. p.y)
              +. nz *. (c.z -. p.z)) /. l > tol)
        && go q tl
      | [] ->
        let q = first in
        let ex = q.x -. p.x and ey = q.y -. p.y and ez = q.z -. p.z in
        let nx = ey *. n.z -. ez *. n.y in
        let ny = ez *. n.x -. ex *. n.z in
        let nz = ex *. n.y -. ey *. n.x in
        let l = sqrt (nx *. nx +. ny *. ny +. nz *. nz) in
        not (l > 0. &&
             (nx *. (c.x -. p.x) +. ny *. (c.y -. p.y)
              +. nz *. (c.z -. p.z)) /. l > tol) in
    go first rest

(* upstream may_cross; helpers top-level so the per-pair
   call allocates no closures *)
let rec may_cross_side eps nx ny nz w flags = function
  | [] -> flags
  | v :: tl ->
    if flags = 3 then flags
    else
      let d = nx *. v.x +. ny *. v.y +. nz *. v.z -. w in
      may_cross_side eps nx ny nz w
        (flags lor (if d > eps then 1
                    else if d < -.eps then 2 else 0)) tl
let rec may_cross_go eps nx ny nz w st = function
  | [] -> st
  | v :: tl ->
    if st land 3 = 3 then st
    else
      let d = nx *. v.x +. ny *. v.y +. nz *. v.z -. w in
      may_cross_go eps nx ny nz w
        (if d > eps then st lor 1
         else if d < -.eps then st lor 2
         else st + 4) tl
let may_cross p q eps =
  let plo, phi = p.bx and qlo, qhi = q.bx in
  if phi.x < qlo.x -. eps || qhi.x < plo.x -. eps
     || phi.y < qlo.y -. eps || qhi.y < plo.y -. eps
     || phi.z < qlo.z -. eps || qhi.z < plo.z -. eps then false
  else begin
    (* flags: 1 = front seen, 2 = back seen *)
    let f1 = may_cross_side eps q.n.x q.n.y q.n.z q.w 0 p.v in
    if f1 = 1 || f1 = 2 then false
    else begin
      (* packed: flags lor (on_count lsl 2); early exit once
         both sides seen, exactly as upstream *)
      let st = may_cross_go eps p.n.x p.n.y p.n.z p.w 0 q.v in
      if st land 3 = 3 then true
      else not (st lsr 2 < 2 && (st land 3 = 1 || st land 3 = 2))
    end
  end

(* upstream RayGrid: +x ray parity over a (y,z) cell grid *)
type ray_grid = {
  (* flat triangles: corner indices into rg_vs (shared with
     the source mesh, never mutated), rg_nt triangles in
     rg_tidx (capacity may exceed 3*rg_nt after the
     degenerate filter); was an array of (v3*v3*v3) tuples *)
  rg_vs : v3 array;
  rg_tidx : int array;
  rg_nt : int;
  rg_lo : v3; rg_cy : float; rg_cz : float;
  rg_ny : int; rg_nz : int;
  rg_start : int array; rg_idx : int array;
  rg_off : float * float;
}

(* upstream RayGrid::of(tris, lo, hi, s): cells over lo..hi.
   Flat form: tidx is a fresh corner-index array (compacted
   in place by the degenerate filter), vs shared read-only.
   Cell ranges are recomputed in the count/fill passes
   instead of a 4*nt ranges array; identical cell values. *)
let ray_grid_build vs tidx nt_in lo hi s =
  let nt = ref 0 in
  for t = 0 to nt_in - 1 do
    let a = vs.(tidx.(3 * t)) and b = vs.(tidx.(3 * t + 1))
    and c = vs.(tidx.(3 * t + 2)) in
    let uy = b.y -. a.y and uz = b.z -. a.z in
    let vy = c.y -. a.y and vz = c.z -. a.z in
    if abs_float (uy *. vz -. uz *. vy) >= 1e-300 then begin
      if !nt <> t then begin
        tidx.(3 * !nt) <- tidx.(3 * t);
        tidx.(3 * !nt + 1) <- tidx.(3 * t + 1);
        tidx.(3 * !nt + 2) <- tidx.(3 * t + 2)
      end;
      incr nt
    end
  done;
  let nt = !nt in
  let glo = lo in
  let ext = vmax (sub hi lo) (v3 1e-9 1e-9 1e-9) in
  let n0 = ref 1 in
  while !n0 * !n0 < nt / 2 && !n0 < 128 do incr n0 done;
  let sumy = ref 0. and sumz = ref 0. in
  if !n0 > 8 then
    for t = 0 to nt - 1 do
      let a = vs.(tidx.(3 * t)) and b = vs.(tidx.(3 * t + 1))
      and c = vs.(tidx.(3 * t + 2)) in
      sumy := !sumy +. max a.y (max b.y c.y)
              -. min a.y (min b.y c.y);
      sumz := !sumz +. max a.z (max b.z c.z)
              -. min a.z (min b.z c.z)
    done;
  let few r =
    let most = 8. *. r *. float nt in
    if most < float !n0 then max 1 (int_of_float most) else !n0 in
  let ny = if !n0 > 8 then few (ext.y /. !sumy) else !n0 in
  let nz = if !n0 > 8 then few (ext.z /. !sumz) else !n0 in
  let cy = ext.y /. float ny and cz = ext.z /. float nz in
  let cell_of v lo c n =
    let k = (v -. lo) /. c in
    if k < 0. then 0 else if k >= float n then n - 1 else int_of_float k in
  let ncells = ny * nz in
  let start = Array.make (ncells + 1) 0 in
  for t = 0 to nt - 1 do
    let a = vs.(tidx.(3 * t)) and b = vs.(tidx.(3 * t + 1))
    and c = vs.(tidx.(3 * t + 2)) in
    let y0 = cell_of (min a.y (min b.y c.y)) glo.y cy ny in
    let y1 = cell_of (max a.y (max b.y c.y)) glo.y cy ny in
    let z0 = cell_of (min a.z (min b.z c.z)) glo.z cz nz in
    let z1 = cell_of (max a.z (max b.z c.z)) glo.z cz nz in
    for z = z0 to z1 do
      for y = y0 to y1 do
        start.(z * ny + y + 1) <- start.(z * ny + y + 1) + 1
      done
    done
  done;
  for i = 0 to ncells - 1 do start.(i + 1) <- start.(i + 1) + start.(i) done;
  let idx = Array.make start.(ncells) 0 in
  (* fill through start itself, then shift back (buckets) *)
  for t = 0 to nt - 1 do
    let a = vs.(tidx.(3 * t)) and b = vs.(tidx.(3 * t + 1))
    and c = vs.(tidx.(3 * t + 2)) in
    let y0 = cell_of (min a.y (min b.y c.y)) glo.y cy ny in
    let y1 = cell_of (max a.y (max b.y c.y)) glo.y cy ny in
    let z0 = cell_of (min a.z (min b.z c.z)) glo.z cz nz in
    let z1 = cell_of (max a.z (max b.z c.z)) glo.z cz nz in
    for z = z0 to z1 do
      for y = y0 to y1 do
        let cell = z * ny + y in
        idx.(start.(cell)) <- t; start.(cell) <- start.(cell) + 1
      done
    done
  done;
  for cell = ncells downto 1 do start.(cell) <- start.(cell - 1) done;
  start.(0) <- 0;
  { rg_vs = vs; rg_tidx = tidx; rg_nt = nt;
    rg_lo = glo; rg_cy = cy; rg_cz = cz;
    rg_ny = ny; rg_nz = nz; rg_start = start; rg_idx = idx;
    rg_off = (3.1415926e-10 *. s, 2.7182818e-10 *. s) }

(* upstream RayGrid::new(m, lo, hi): tris_in(m, lo, end) from
   tri_mesh (not a fan: warped/collinear/non-convex faces
   triangulate as report does), cells over the overlap *)
let ray_grid_new (m : Mesh.mesh) lo hi =
  let mlo, mhi = Mesh.bbox m in
  let s = len (vmax (sub mhi mlo) (v3 1e-9 1e-9 1e-9)) in
  let pad = s *. 1e-6 in
  let endx = max hi.x mhi.x in
  (* tri_idx is tri_mesh order, cached per mesh; copy the
     surviving corner indices, no tri tuples *)
  let vs, tidx0 = Mesh.tri_idx m in
  let nt0 = Array.length tidx0 / 3 in
  (* two passes, exact-size tidx: the kept set is often a
     small part of the mesh, and a 3*nt0 buffer allocated
     more than the old tuple array it replaced *)
  let keep t =
    let a = vs.(tidx0.(3 * t)) and b = vs.(tidx0.(3 * t + 1))
    and c = vs.(tidx0.(3 * t + 2)) in
    not (max a.x (max b.x c.x) < lo.x -. pad
         || endx < min a.x (min b.x c.x) -. pad
         || max a.y (max b.y c.y) < lo.y -. pad
         || hi.y < min a.y (min b.y c.y) -. pad
         || max a.z (max b.z c.z) < lo.z -. pad
         || hi.z < min a.z (min b.z c.z) -. pad) in
  let at = ref 0 in
  for t = 0 to nt0 - 1 do if keep t then incr at done;
  let tidx = Array.make (3 * !at) 0 in
  let w = ref 0 in
  for t = 0 to nt0 - 1 do
    if keep t then begin
      tidx.(3 * !w) <- tidx0.(3 * t);
      tidx.(3 * !w + 1) <- tidx0.(3 * t + 1);
      tidx.(3 * !w + 2) <- tidx0.(3 * t + 2);
      incr w
    end
  done;
  ray_grid_build vs tidx !at (vmax lo mlo) (vmin hi mhi) s

let ray_laps rg p0 =
  let oy, oz = rg.rg_off in
  let py = p0.y +. oy and pz = p0.z +. oz in
  let ky = (py -. rg.rg_lo.y) /. rg.rg_cy in
  let y = if ky < 0. then 0
    else if ky >= float rg.rg_ny then rg.rg_ny - 1
    else int_of_float ky in
  let kz = (pz -. rg.rg_lo.z) /. rg.rg_cz in
  let z = if kz < 0. then 0
    else if kz >= float rg.rg_nz then rg.rg_nz - 1
    else int_of_float kz in
  let cell = z * rg.rg_ny + y in
  let laps = ref 0 in
  for k = rg.rg_start.(cell) to rg.rg_start.(cell + 1) - 1 do
    let t = rg.rg_idx.(k) in
    let a = rg.rg_vs.(rg.rg_tidx.(3 * t)) in
    let b = rg.rg_vs.(rg.rg_tidx.(3 * t + 1)) in
    let c = rg.rg_vs.(rg.rg_tidx.(3 * t + 2)) in
    let d1 = (py -. b.y) *. (a.z -. b.z) -. (a.y -. b.y) *. (pz -. b.z) in
    let d2 = (py -. c.y) *. (b.z -. c.z) -. (b.y -. c.y) *. (pz -. c.z) in
    if d1 *. d2 >= 0. then begin
      let d3 = (py -. a.y) *. (c.z -. a.z) -. (c.y -. a.y) *. (pz -. a.z) in
      let neg = d1 < 0. || d2 < 0. || d3 < 0. in
      let pos = d1 > 0. || d2 > 0. || d3 > 0. in
      if not (neg && pos) then begin
        let ux = b.x -. a.x and uy = b.y -. a.y and uz = b.z -. a.z in
        let vx = c.x -. a.x and vy = c.y -. a.y and vz = c.z -. a.z in
        let nx = uy *. vz -. uz *. vy in
        if abs_float nx >= 1e-300 then begin
          let ny = uz *. vx -. ux *. vz in
          let nz = ux *. vy -. uy *. vx in
          let x = a.x -. (ny *. (py -. a.y) +. nz *. (pz -. a.z)) /. nx in
          if x > p0.x then laps := !laps + (if nx > 0. then 1 else -1)
        end
      end
    end
  done;
  !laps

let ray_inside rg p = ray_laps rg p mod 2 <> 0
let ray_wound rg p = ray_laps rg p > 0

(* upstream cut: split with coplanar counted as front *)
let cut_eps seps pl p front back =
  let cof = ref [] and cob = ref [] in
  split_eps seps pl p cof cob front back;
  front := !cof @ !front;
  front := !cob @ !front

(* upstream split_local *)
let split_local p0 others eps seps =
  let p0 = { p0 with tag = on_none } in
  (* fragments in a growable array, chained by next index *)
  let cap = ref 16 in
  let frags = ref (Array.make !cap (p0, -1)) in
  let nf = ref 1 in
  let push frag =
    if !nf = !cap then begin
      let bigger = Array.make (!cap * 2) (p0, -1) in
      Array.blit !frags 0 bigger 0 !nf;
      frags := bigger; cap := !cap * 2
    end;
    (!frags).(!nf) <- frag; incr nf; !nf - 1 in
  List.iter (fun q ->
    let pl = { pn = q.n; pw = q.w } in
    let at = ref 0 in
    while !at >= 0 do
      let i = !at in
      let f, more = (!frags).(i) in
      at := more;
      if f.v <> [] && may_cross f q eps then begin
        let maxd = ref 0. in
        List.iter (fun v ->
          let d = abs_float (dot pl.pn v -. pl.pw) in
          if d > !maxd then maxd := d) f.v;
        let flat = !maxd <= eps in
        if not (flat && f.tag <> on_none) then begin
          let next = ref [] in
          if flat then begin
            let qa = Array.of_list q.v in
            let k = Array.length qa in
            let rest = ref [f] in
            let outside = ref [] in
            for e = 0 to k - 1 do
              let a = qa.(e) and b = qa.((e + 1) mod k) in
              let en = norm (cross (sub b a) q.n) in
              let ep = { pn = en; pw = dot en a } in
              let keep_in = ref [] in
              List.iter (fun r ->
                cut_eps seps ep r outside keep_in) !rest;
              rest := List.rev !keep_in
            done;
            let same =
              match !rest with
              | [] -> on_none
              | r :: _ -> if dot r.n q.n > 0. then on_same else on_opp in
            next := List.map (fun r -> { r with tag = same }) !rest
                    @ List.rev !outside
          end else begin
            let front = ref [] and back = ref [] in
            cut_eps seps pl f front back;
            next := List.rev !front @ List.rev !back
          end;
          let last = ref i and first = ref true in
          List.iter (fun g ->
            if !first then begin
              (!frags).(i) <- (g, more); first := false
            end else begin
              let j = push (g, more) in
              let lf, _ = (!frags).(!last) in
              (!frags).(!last) <- (lf, j);
              last := j
            end) !next;
          if !first then
            (!frags).(i) <- ({ f with v = [] }, more)
        end
      end
    done) others;
  let out = ref [] in
  let at = ref 0 in
  while !at >= 0 do
    let f, more = (!frags).(!at) in
    at := more;
    if f.v <> [] then out := f :: !out
  done;
  List.rev !out

(* upstream chain_region(edges, np, eps, tol, pinch): weld
   directed-edge endpoints at tol, cancel duplicates/
   opposites, with pinch part loops touching at a point
   (part_pinches), walk loops.  eps is triangulate_loops'
   ignored _eps upstream. *)
let chain_scratch_pts = ref [||]
let chain_scratch_de = ref [||]
let chain_scratch_rest = ref [||]
let chain_scratch_keys = ref [||]
let chain_scratch_ord = ref [||]
let chain_scratch_next = ref [||]
let chain_scratch_indeg = ref [||]
let chain_scratch_used = ref [||]
let chain_scratch_head = ref [||]
let chain_scratch_enext = ref [||]
let chain_active = ref false
let chain_dummy_grid =
  { gh = 1.; head = [|-1|]; mask = 0; e_next = [|-1|]; e_n = 0 }
let chain_region_gen_flat2 edges_a na edges_b nb np _eps tol pinch =
  if !chain_active then
    failwith "chain_region: reentered (scratch buffers live)";
  chain_active := true;
  Fun.protect ~finally:(fun () -> chain_active := false)
  (fun () ->
  let ne = na + nb in
  let few = pinch && ne < 64 in
  (* joined points <= 2*ne, pinch copies <= ne more *)
  let pts = scratch_v3s chain_scratch_pts
      (max 16 ((if pinch then 3 else 2) * ne)) in
  let npts = ref 0 in
  (* no grid at all on the few path *)
  let grid =
    if few then chain_dummy_grid
    else begin
      let cap = ref 16 in
      while !cap < ne * 2 do cap := !cap * 2 done;
      let head = scratch_ints chain_scratch_head !cap in
      Array.fill head 0 !cap (-1);
      { gh = (let h = tol *. 64. in if h > 0. then h else 1.);
        head; mask = !cap - 1;
        e_next = scratch_ints chain_scratch_enext (2 * ne);
        e_n = 0 }
    end in
  let tol2 = tol *. tol in
  let id_of p =
    if few then begin
      let found = ref (-1) in
      for i = 0 to !npts - 1 do
        if !found < 0 then begin
          let dx = pts.(i).x -. p.x and dy = pts.(i).y -. p.y in
          let dz = pts.(i).z -. p.z in
          if dx *. dx +. dy *. dy +. dz *. dz <= tol2
          then found := i
        end
      done;
      if !found < 0 then begin
        found := !npts; pts.(!npts) <- p; incr npts
      end;
      !found
    end else pgrid_join grid pts npts tol p in
  (* directed edges stride-2, input order (upstream de0);
     two input segments (face_region segs then edges) *)
  let de = scratch_ints chain_scratch_de (2 * ne) and nd = ref 0 in
  for e = 0 to ne - 1 do
    let (ea, eb) =
      if e < na then (edges_a.(2 * e), edges_a.(2 * e + 1))
      else (edges_b.(2 * (e - na)), edges_b.(2 * (e - na) + 1)) in
    let ia = id_of ea and ib = id_of eb in
    if ia <> ib then begin
      de.(2 * !nd) <- ia; de.(2 * !nd + 1) <- ib; incr nd
    end
  done;
  let nd = !nd in
  let keys = scratch_ints chain_scratch_keys nd in
  for i = 0 to nd - 1 do
    keys.(i) <- (de.(2 * i) lsl 32) lor de.(2 * i + 1)
  done;
  let ord = scratch_ints chain_scratch_ord nd in
  for i = 0 to nd - 1 do ord.(i) <- i done;
  radix_ord_n keys ord nd;
  (* dedup directed edges (first of each key in ord order
     survives), drop opposite pairs *)
  let has_key k =
    let lo = ref 0 and hi = ref nd in
    while !lo < !hi do
      let mid = (!lo + !hi) / 2 in
      if keys.(ord.(mid)) < k then lo := mid + 1 else hi := mid
    done;
    !lo < nd && keys.(ord.(!lo)) = k in
  let rest = scratch_ints chain_scratch_rest (2 * nd)
  and nr = ref 0 in
  let prev_key = ref (-1) in
  for q = 0 to nd - 1 do
    let i = ord.(q) in
    let a = de.(2 * i) and b = de.(2 * i + 1) in
    let dup = keys.(i) = !prev_key in
    if not dup then prev_key := keys.(i);
    if not dup && not (has_key ((b lsl 32) lor a)) then begin
      rest.(2 * !nr) <- a; rest.(2 * !nr + 1) <- b; incr nr
    end
  done;
  let nr = !nr in
  (* upstream part_pinches: each edge into a point several
     leave gets a copy of the point, with the edge out that
     bounds the same corner of the region *)
  if pinch then begin
      let nd = nr in
      for i = 0 to nd - 1 do
        let a = rest.(2 * i) and v = rest.(2 * i + 1) in
        let pt = pts.(v) in
        let ux = pts.(a).x -. pt.x and uy = pts.(a).y -. pt.y in
        let uz = pts.(a).z -. pt.z in
        let lu = sqrt (ux *. ux +. uy *. uy +. uz *. uz) in
        let best = ref 0. and out_i = ref 0 and outs = ref 0 in
        for j = 0 to nd - 1 do
          let from = rest.(2 * j) and to_ = rest.(2 * j + 1) in
          if from = v then begin
            let dx = pts.(to_).x -. pt.x in
            let dy = pts.(to_).y -. pt.y in
            let dz = pts.(to_).z -. pt.z in
            let c = (dx *. ux +. dy *. uy +. dz *. uz)
                    /. (sqrt (dx *. dx +. dy *. dy +. dz *. dz)
                        *. lu) in
            let t = if np.x *. (dy *. uz -. dz *. uy)
                       +. np.y *. (dz *. ux -. dx *. uz)
                       +. np.z *. (dx *. uy -. dy *. ux) > 0.
                    then 1. -. c else 3. +. c in
            if !outs = 0 || t < !best then begin
              best := t; out_i := j
            end;
            incr outs
          end
        done;
        if !outs > 1 then begin
          let c = !npts in
          pts.(c) <- pt; incr npts;
          rest.(2 * !out_i) <- c;
          rest.(2 * i + 1) <- c
        end
      done
  end;
  let nv = !npts in
  let next = scratch_ints chain_scratch_next nv in
  Array.fill next 0 nv (-1);
  let indeg = scratch_ints chain_scratch_indeg nv in
  Array.fill indeg 0 nv 0;
  let simple = ref true in
  for i = 0 to nr - 1 do
    let a = rest.(2 * i) and b = rest.(2 * i + 1) in
    if next.(a) >= 0 then simple := false;
    next.(a) <- b; indeg.(b) <- indeg.(b) + 1
  done;
  for i = 0 to nr - 1 do
    if indeg.(rest.(2 * i)) <> 1 then simple := false
  done;
  if not !simple then None
  else begin
    let used = scratch_bools chain_scratch_used nv in
    Array.fill used 0 nv false;
    let loops = ref [] and ok = ref true in
    for ri = 0 to nr - 1 do
      let a = rest.(2 * ri) in
      if !ok && not used.(a) then begin
        let loop = ref [] and cur = ref a in
        let walking = ref true in
        while !walking do
          if !cur < 0 || used.(!cur) then begin
            ok := false; walking := false
          end else begin
            used.(!cur) <- true;
            loop := pts.(!cur) :: !loop;
            cur := next.(!cur);
            if !cur = a then walking := false
          end
        done;
        loops := List.rev !loop :: !loops
      end
    done;
    if not !ok then None
    else begin
      let loops = List.rev !loops in
      match loops with
      | [loop] when List.length loop >= 3 ->
        let n, convex = ring_shape loop in
        if dot n np > 0.5 && convex then Some loops
        else triangulate_loops loops np
      | _ -> triangulate_loops loops np
    end
  end
  )
let chain_region_gen_flat edges ne np eps tol pinch =
  chain_region_gen_flat2 edges ne [||] 0 np eps tol pinch

let chain_region_gen edges np eps tol pinch =
  let ne = List.length edges in
  let flat = Array.make (2 * ne) zero and at = ref 0 in
  List.iter (fun (a, b) ->
    flat.(!at) <- a; flat.(!at + 1) <- b; at := !at + 2) edges;
  chain_region_gen_flat flat ne np eps tol pinch

let chain_region edges np tol = chain_region_gen edges np tol tol false

(* upstream face_region *)
let fr_cands = pbuf_create ()
let fr_segs = pbuf_create ()
let fr_along = pbuf_create ()
let fr_edges = pbuf_create ()
let fr_pv = ref [||]
let fr_en = ref [||]
let fr_ins : (float * v3) list array ref = ref [||]
let fr_active = ref false
let face_region_gen p crossing keep_outside keep_same keep_opp ray eps tol sides flush =
  if !fr_active then
    failwith "face_region: reentered (scratch buffers live)";
  fr_active := true;
  Fun.protect ~finally:(fun () -> fr_active := false)
  (fun () ->
  let np = p.n in
  let k = List.length p.v in
  let pv = scratch_v3s fr_pv k in
  List.iteri (fun i v -> pv.(i) <- v) p.v;
  (* edge planes, 4 floats per edge in one array *)
  let en = scratch_floats fr_en (4 * k) in
  for i = 0 to k - 1 do
    let a = pv.(i) and b = pv.((i + 1) mod k) in
    let ex = b.x -. a.x and ey = b.y -. a.y and ez = b.z -. a.z in
    let nx = ey *. np.z -. ez *. np.y in
    let ny = ez *. np.x -. ex *. np.z in
    let nz = ex *. np.y -. ey *. np.x in
    let l = sqrt (nx *. nx +. ny *. ny +. nz *. nz) in
    let inv = if l < 1e-300 then 0. else 1. /. l in
    en.(4 * i) <- nx *. inv;
    en.(4 * i + 1) <- ny *. inv;
    en.(4 * i + 2) <- nz *. inv;
    en.(4 * i + 3) <- en.(4 * i) *. a.x +. en.(4 * i + 1) *. a.y
                      +. en.(4 * i + 2) *. a.z
  done;
  let centroid_p = lazy (centroid_poly p) in
  let segs = fr_segs in segs.pn <- 0;
  let along = fr_along in along.pn <- 0;
  let ins =
    if Array.length !fr_ins < k then
      fr_ins := Array.make (max k (2 * Array.length !fr_ins)) [];
    Array.fill !fr_ins 0 k [];
    !fr_ins in
  let cands = fr_cands in cands.pn <- 0;
  let cover = ref None in
  let caps_rev = ref [] in
  List.iter (fun q ->
    let d_of v = np.x *. v.x +. np.y *. v.y +. np.z *. v.z -. p.w in
    let rec any_off = function
      | [] -> false
      | v :: tl -> abs_float (d_of v) > eps || any_off tl in
    if not (any_off q.v) then begin
      (* coplanar: q's edges bound the overlap, fate fixed *)
      let same = dot q.n np > 0. in
      let keep = if same then keep_same else keep_opp in
      caps_rev := q :: !caps_rev;
      if pt_in_convex (Lazy.force centroid_p) q.v np tol then
        cover := Some keep;
      let fwd = same = keep in
      (match q.v with
       | [] -> ()
       | first :: rest ->
         let rec go a = function
           | b :: tl ->
             if fwd then pbuf_push cands a b
             else pbuf_push cands b a;
             go b tl
           | [] ->
             if fwd then pbuf_push cands a first
             else pbuf_push cands first a in
         go first rest)
    end else begin
      let pts = ref [] in
      (match q.v with
       | [] -> ()
       | first :: rest ->
         let rec go a da = function
           | b :: tl ->
             let db = d_of b in
             let a_up = da > eps and b_up = db > eps in
             if a_up <> b_up then begin
               let pt =
                 if a_up then
                   (if abs_float db <= eps then b
                    else
                      let t = da /. (da -. db) in
                      { x = a.x +. (b.x -. a.x) *. t;
                        y = a.y +. (b.y -. a.y) *. t;
                        z = a.z +. (b.z -. a.z) *. t })
                 else if abs_float da <= eps then a
                 else
                   let t = da /. (da -. db) in
                   { x = a.x +. (b.x -. a.x) *. t;
                     y = a.y +. (b.y -. a.y) *. t;
                     z = a.z +. (b.z -. a.z) *. t } in
               pts := pt :: !pts
             end;
             go b db tl
           | [] ->
             let db = d_of first in
             let a_up = da > eps and b_up = db > eps in
             if a_up <> b_up then begin
               let pt =
                 if a_up then
                   (if abs_float db <= eps then first
                    else
                      let t = da /. (da -. db) in
                      { x = a.x +. (first.x -. a.x) *. t;
                        y = a.y +. (first.y -. a.y) *. t;
                        z = a.z +. (first.z -. a.z) *. t })
                 else if abs_float da <= eps then a
                 else
                   let t = da /. (da -. db) in
                   { x = a.x +. (first.x -. a.x) *. t;
                     y = a.y +. (first.y -. a.y) *. t;
                     z = a.z +. (first.z -. a.z) *. t } in
               pts := pt :: !pts
             end in
         go first (d_of first) rest);
      match !pts with
      | [s1; s0] ->
        let dirx = q.n.y *. np.z -. q.n.z *. np.y in
        let diry = q.n.z *. np.x -. q.n.x *. np.z in
        let dirz = q.n.x *. np.y -. q.n.y *. np.x in
        let sgn = if keep_outside then 1. else -1. in
        if ((s1.x -. s0.x) *. (dirx *. sgn)
            +. (s1.y -. s0.y) *. (diry *. sgn)
            +. (s1.z -. s0.z) *. (dirz *. sgn)) < 0.
        then pbuf_push cands s1 s0 else pbuf_push cands s0 s1
      | _ -> ()
    end) crossing;
  for ci = 0 to cands.pn - 1 do
    let s0 = cands.pa.(2 * ci) and s1 = cands.pa.(2 * ci + 1) in
    let t0 = ref 0. and t1 = ref 1. in
    let dvx = s1.x -. s0.x and dvy = s1.y -. s0.y in
    let dvz = s1.z -. s0.z in
    let empty = ref false in
    let e = ref 0 in
    while not !empty && !e < k do
      let f0 = en.(4 * !e) *. s0.x +. en.(4 * !e + 1) *. s0.y
               +. en.(4 * !e + 2) *. s0.z -. en.(4 * !e + 3) in
      let fd = en.(4 * !e) *. dvx +. en.(4 * !e + 1) *. dvy
               +. en.(4 * !e + 2) *. dvz in
      if abs_float fd < 1e-300 then begin
        if f0 > tol then empty := true
      end else begin
        let t = -.f0 /. fd in
        if fd > 0. then (if t < !t1 then t1 := t)
        else if t > !t0 then t0 := t
      end;
      incr e
    done;
    if not !empty && !t1 -. !t0 > 0. then begin
      let a = { x = s0.x +. dvx *. !t0; y = s0.y +. dvy *. !t0;
                z = s0.z +. dvz *. !t0 } in
      let b = { x = s0.x +. dvx *. !t1; y = s0.y +. dvy *. !t1;
                z = s0.z +. dvz *. !t1 } in
      let abx = b.x -. a.x and aby = b.y -. a.y and abz = b.z -. a.z in
      if sqrt (abx *. abx +. aby *. aby +. abz *. abz) > tol then begin
        let runs = ref false in
        for e = 0 to k - 1 do
          let ea = pv.(e) and eb = pv.((e + 1) mod k) in
          let on = ref true in
          let check qq =
            if abs_float (en.(4 * e) *. qq.x +. en.(4 * e + 1) *. qq.y
                          +. en.(4 * e + 2) *. qq.z
                          -. en.(4 * e + 3)) <= tol then begin
              let ex = eb.x -. ea.x and ey = eb.y -. ea.y in
              let ez = eb.z -. ea.z in
              let l2 = ex *. ex +. ey *. ey +. ez *. ez in
              let t = ((qq.x -. ea.x) *. ex +. (qq.y -. ea.y) *. ey
                       +. (qq.z -. ea.z) *. ez) /. l2 in
              (* with sides, not on edges going on in line *)
              if not sides
                 || t *. (1. -. t) *. l2 > -.tol *. sqrt l2
              then ins.(e) <- (t, qq) :: ins.(e)
            end else on := false in
          check a; check b;
          if !on then runs := true
        done;
        if !runs then pbuf_push along a b
        else pbuf_push segs a b
      end
    end
  done;
  let caps = List.rev !caps_rev in
  flush := !flush || along.pn > 0 || caps <> [];
  if along.pn > 0 && not sides then None
  else begin
    (* kept at c: a cap in p's plane there, else just above
       that plane (on-plane vertices count as below) *)
    let kept c =
      match List.find_opt (fun q -> pt_in_convex c q.v q.n 0.) caps with
      | Some q -> if dot q.n np > 0. then keep_same else keep_opp
      | None ->
        ray_inside ray
          { x = c.x +. np.x *. (eps *. 2.);
            y = c.y +. np.y *. (eps *. 2.);
            z = c.z +. np.z *. (eps *. 2.) } <> keep_outside in
    if segs.pn = 0 then begin
      let keep =
        match !cover with
        | Some keep when not sides -> keep
        | _ -> kept (Lazy.force centroid_p) in
      Some (if keep then [p.v] else [])
    end else begin
      let edges = fr_edges in edges.pn <- 0;
      (* with sides, whether the piece before was kept *)
      let last = ref None in
      for e = 0 to k - 1 do
        let a = pv.(e) and b = pv.((e + 1) mod k) in
        let l = match ins.(e) with
          | [] | [_] -> ins.(e)
          | _ -> List.stable_sort
                   (fun (x, _) (y, _) -> compare x y)
                   (List.rev ins.(e)) in
        let prev = ref a in
        let piece nxt is_final =
          let dx = nxt.x -. !prev.x and dy = nxt.y -. !prev.y in
          let dz = nxt.z -. !prev.z in
          if sqrt (dx *. dx +. dy *. dy +. dz *. dz) <= tol then
            (if not is_final then last := None)
          else begin
            let mid = { x = (!prev.x +. nxt.x) *. 0.5;
                        y = (!prev.y +. nxt.y) *. 0.5;
                        z = (!prev.z +. nxt.z) *. 0.5 } in
            let way = ref 0. in
            for ai = 0 to along.pn - 1 do
              let s = along.pa.(2 * ai)
              and t = along.pa.(2 * ai + 1) in
              let ddx = t.x -. s.x and ddy = t.y -. s.y in
              let ddz = t.z -. s.z in
              let mx = mid.x -. s.x and my = mid.y -. s.y in
              let mz = mid.z -. s.z in
              let cx = my *. ddz -. mz *. ddy in
              let cy = mz *. ddx -. mx *. ddz in
              let cz = mx *. ddy -. my *. ddx in
              if cx *. cx +. cy *. cy +. cz *. cz
                   <= tol *. tol
                      *. (ddx *. ddx +. ddy *. ddy +. ddz *. ddz)
                 && mx *. (mid.x -. t.x) +. my *. (mid.y -. t.y)
                    +. mz *. (mid.z -. t.z) < 0.
              then way := !way
                   +. (if ddx *. (b.x -. a.x)
                          +. ddy *. (b.y -. a.y)
                          +. ddz *. (b.z -. a.z) > 0.
                       then 1. else -1.)
            done;
            let keep =
              if !way <> 0. then !way > 0.
              else match !last with
                | Some kk -> kk
                | None ->
                  if sides then
                    kept { x = mid.x -. en.(4 * e) *. (tol *. 2.);
                           y = mid.y -. en.(4 * e + 1) *. (tol *. 2.);
                           z = mid.z -. en.(4 * e + 2) *. (tol *. 2.) }
                  else ray_inside ray mid <> keep_outside in
            if keep then pbuf_push edges !prev nxt;
            last := if sides && is_final then Some keep else None;
            prev := nxt
          end in
        let rec go = function
          | [] -> piece b true
          | (_, nxt) :: tl -> piece nxt false; go tl in
        go l
      done;
      timed "chain_region" (fun () ->
        (* segs then edges, both chronological: the order
           List.rev !segs @ List.rev !edges produced *)
        chain_region_gen_flat2 segs.pa segs.pn
          edges.pa edges.pn np eps tol true) ()
    end
  end
  )
let face_region p crossing keep_outside keep_same keep_opp ray eps tol =
  face_region_gen p crossing keep_outside keep_same keep_opp
    ray eps tol false (ref false)

(* candidate other-polys: flat-scan under the size
   threshold, upstream Grid above it; indices in source
   order, filtered by may_cross either way *)
(* flat box arrays for ps, built once per local_polys:
   candidate scan is the O(na*nb) inner loop and record /
   tuple destructuring per pair dominated it *)
let poly_boxes ps =
  let n = Array.length ps in
  let bx0 = Array.make n 0. and bx1 = Array.make n 0. in
  let by0 = Array.make n 0. and by1 = Array.make n 0. in
  let bz0 = Array.make n 0. and bz1 = Array.make n 0. in
  for j = 0 to n - 1 do
    let lo, hi = ps.(j).bx in
    bx0.(j) <- lo.x; bx1.(j) <- hi.x;
    by0.(j) <- lo.y; by1.(j) <- hi.y;
    bz0.(j) <- lo.z; bz1.(j) <- hi.z
  done;
  (bx0, bx1, by0, by1, bz0, bz1)
let local_candidates ps boxes lo_i hi_i p eps pad =
  let (bx0, bx1, by0, by1, bz0, bz1) = boxes in
  let plo, phi = p.bx in
  let x0 = plo.x -. pad and x1 = phi.x +. pad in
  let y0 = plo.y -. pad and y1 = phi.y +. pad in
  let z0 = plo.z -. pad and z1 = phi.z +. pad in
  let out = ref [] in
  for j = hi_i - 1 downto lo_i do
    if bx0.(j) <= x1 && bx1.(j) >= x0 && by0.(j) <= y1
       && by1.(j) >= y0 && bz0.(j) <= z1 && bz1.(j) >= z0
       && may_cross p ps.(j) eps then
      out := ps.(j) :: !out
  done;
  !out

(* upstream reach(): a Grid over those of the other side's
   boxes that meet this side's box, and which polys they are *)
let reach ps lo_i hi_i lo hi pad =
  let cnt = ref 0 in
  for j = lo_i to hi_i - 1 do
    let (a, b) = ps.(j).bx in
    if boxes_overlap a b lo hi pad then incr cnt
  done;
  let ids = Array.make !cnt 0 in
  let some = Array.make !cnt (zero, zero) in
  let at = ref 0 in
  for j = lo_i to hi_i - 1 do
    let bx = ps.(j).bx in
    if boxes_overlap (fst bx) (snd bx) lo hi pad then begin
      ids.(!at) <- j; some.(!at) <- bx; incr at
    end
  done;
  (grid_new some, ids)

(* upstream local_polys candidate step: grid candidates,
   retained by may_cross, then source order (sort_dedup) *)
let grid_crossing (g, ids) ps p eps pad =
  let plo, phi = p.bx in
  let n = grid_candidates g plo phi pad in
  (* filter in place to may_cross survivors, then source
     order (sort_dedup): indices are into ids, which is in
     source order, so sorting them sorts by source *)
  let m = ref 0 in
  for i = 0 to n - 1 do
    let j = g.g_buf.(i) in
    if may_cross p ps.(ids.(j)) eps then begin
      g.g_buf.(!m) <- j; incr m
    end
  done;
  if !m > 1 then begin
    (* sort the g_buf slice in place (distinct indices, so
       the order is total); no Array.sub copy *)
    let buf = g.g_buf and m = !m in
    let swap i j =
      let t = buf.(i) in buf.(i) <- buf.(j); buf.(j) <- t in
    let rec sort lo hi =
      if hi - lo > 16 then begin
        let mid = (lo + hi) / 2 in
        if buf.(mid) < buf.(lo) then swap lo mid;
        if buf.(hi) < buf.(mid) then swap mid hi;
        if buf.(mid) < buf.(lo) then swap lo mid;
        let pivot = buf.(mid) in
        swap mid (hi - 1);
        let i = ref lo and j = ref (hi - 1) in
        let rec part () =
          incr i; while buf.(!i) < pivot do incr i done;
          decr j; while buf.(!j) > pivot do decr j done;
          if !i < !j then begin swap !i !j; part () end in
        part ();
        swap !i (hi - 1);
        sort lo (!i - 1);
        sort (!i + 1) hi
      end else
        for i = lo + 1 to hi do
          let v = buf.(i) and j = ref (i - 1) in
          while !j >= lo && buf.(!j) > v do
            buf.(!j + 1) <- buf.(!j); decr j
          done;
          buf.(!j + 1) <- v
        done in
    sort 0 (m - 1);
    let out = ref [] in
    for i = m - 1 downto 0 do
      out := ps.(ids.(buf.(i))) :: !out
    done;
    !out
  end else if !m = 1 then [ps.(ids.(g.g_buf.(0)))]
  else []

(* upstream local_polys(a, b, op, ray_a, scale, relative, sides, flush) *)
let local_polys_gen (a : Mesh.mesh) (b : Mesh.mesh) op ray_a scale relative sides flush =
  let size = max (scale -. 1.) 1e-12 in
  let eps = 1e-9 *. size in
  let tol = if relative then 1e-8 *. size else eps *. 10. in
  let pad = 1e-7 *. size in
  let seps = 1e-7 *. min 1. size in
  let pa = to_polys a in
  let na = List.length pa in
  let pb = to_polys_from b na in
  let nb = List.length pb in
  (* ids are already sequential from to_polys/to_polys_from *)
  let ps = Array.make (na + nb)
      { v = []; n = zero; w = 0.; id = -1; bx = (zero, zero);
        tag = 0 } in
  let at = ref 0 in
  List.iter (fun p -> ps.(!at) <- p; incr at) pa;
  List.iter (fun p -> ps.(!at) <- p; incr at) pb;
  let boxes =
    if na * nb > grid_threshold then ([||], [||], [||], [||], [||], [||])
    else poly_boxes ps in
  let abox = Mesh.bbox a and bbox = Mesh.bbox b in
  let ray_b = timed "ray_grid" (fun () -> ray_grid_new b (fst abox) (snd abox)) () in
  let out = ref [] in
  List.iter (fun of_b ->
    let i0, i1, olo, ohi =
      if of_b then (na, Array.length ps, 0, na)
      else (0, na, na, Array.length ps) in
    let ray, (lo, hi) =
      if of_b then (ray_a, abox) else (ray_b, bbox) in
    let keep_out = if of_b then op = Union else op <> Intersect in
    let keep_same = not of_b && op <> Subtract in
    let keep_opp = not of_b && op = Subtract in
    let flip = of_b && op = Subtract in
    let (blo, bhi) = if of_b then bbox else abox in
    let grid =
      if (i1 - i0) * (ohi - olo) > grid_threshold
      then Some (reach ps olo ohi blo bhi pad) else None in
    for i = i0 to i1 - 1 do
      let p = ps.(i) in
      let plo, phi = p.bx in
      let far = not (boxes_overlap plo phi lo hi pad) in
      let crossing =
        if far then []
        else timed "candidates" (fun () -> match grid with
          | Some g -> grid_crossing g ps p eps pad
          | None -> local_candidates ps boxes olo ohi p eps pad) () in
      if crossing = [] then begin
        if (not far && ray_inside ray (centroid_poly p)) <> keep_out then
          out := { p with v = [];
                          tag = if flip then on_opp else on_none } :: !out
      end else begin
        let parts =
          match timed "face_region" (fun () ->
            face_region_gen p crossing keep_out keep_same keep_opp
              ray eps tol sides flush) () with
          | Some polys ->
            List.map (fun v ->
              { v; n = p.n; w = p.w; id = -1; bx = zero_box;
                tag = on_none }) polys
          | None ->
            List.filter (fun f ->
              match f.tag with
              | t when t = on_same -> keep_same
              | t when t = on_opp -> keep_opp
              | _ -> ray_inside ray (centroid_poly f) <> keep_out)
              (timed "split_local" (fun () ->
                 split_local p crossing eps seps) ()) in
        let parts = if flip then List.map flip_poly parts else parts in
        out := List.rev_append parts !out
      end
    done) [false; true];
  (* upstream local_polys exit: merge_fragments(out, ps, true) *)
  timed "merge_frag" (fun () ->
    merge_fragments_gen (List.rev !out) ps true) ()

(* the form ops.ml calls: relative/sides/flush off *)
let local_polys (a : Mesh.mesh) (b : Mesh.mesh) op ray_a scale =
  local_polys_gen a b op ray_a scale false false (ref false)

let is_watertight_fast (m : Mesh.mesh) =
  if m.Mesh.faces = [] then false
  else begin
    let ne = List.fold_left (fun acc f -> acc + List.length f) 0
        m.Mesh.faces in
    let ea = Array.make ne 0 and eb = Array.make ne 0 in
    let keys = Array.make ne 0 in
    let ci = ref 0 in
    List.iter (fun f ->
      match f with
      | [] -> ()
      | first :: rest ->
        let prev = ref first in
        let emit ia ib =
          ea.(!ci) <- ia; eb.(!ci) <- ib;
          keys.(!ci) <- (if ia < ib then (ia lsl 32) lor ib
                         else (ib lsl 32) lor ia);
          incr ci in
        List.iter (fun v -> emit !prev v; prev := v) rest;
        emit !prev first) m.Mesh.faces;
    let ord = Array.init ne (fun i -> i) in
    radix_ord keys ord;
    let ok = ref true and r = ref 0 in
    while !ok && !r < ne do
      let key = keys.(ord.(!r)) in
      let re = ref (!r + 1) in
      while !re < ne && keys.(ord.(!re)) = key do incr re done;
      let fwd = ref 0 in
      for q = !r to !re - 1 do
        let i = ord.(q) in
        if ea.(i) < eb.(i) then incr fwd
      done;
      if !re - !r <> 2 || !fwd <> 1 then ok := false;
      r := !re
    done;
    !ok
  end


let open_edges_fast (m : Mesh.mesh) =
  let ne = List.fold_left (fun acc f -> acc + List.length f) 0
      m.Mesh.faces in
  let ea = Array.make ne 0 and eb = Array.make ne 0 in
  let keys = Array.make ne 0 in
  let ci = ref 0 in
  List.iter (fun f ->
    match f with
    | [] -> ()
    | first :: rest ->
      let prev = ref first in
      let emit ia ib =
        ea.(!ci) <- ia; eb.(!ci) <- ib;
        keys.(!ci) <- (if ia < ib then (ia lsl 32) lor ib
                       else (ib lsl 32) lor ia);
        incr ci in
      List.iter (fun v -> emit !prev v; prev := v) rest;
      emit !prev first) m.Mesh.faces;
  let ord = Array.init ne (fun i -> i) in
  radix_ord keys ord;
  let bad = ref 0 and r = ref 0 in
  while !r < ne do
    let key = keys.(ord.(!r)) in
    let re = ref (!r + 1) in
    while !re < ne && keys.(ord.(!re)) = key do incr re done;
    let fwd = ref 0 in
    for q = !r to !re - 1 do
      let i = ord.(q) in
      if ea.(i) < eb.(i) then incr fwd
    done;
    if !re - !r <> 2 || !fwd <> 1 then incr bad;
    r := !re
  done;
  !bad

(* upstream split_nonmanifold / split_fans / pair_radial:
   solids that touch only along an edge or at a vertex share
   that edge or vertex after welding, leaving a non-manifold
   surface.  Each fan of faces around a vertex gets its own
   copy of the vertex.  Around a non-manifold edge pair_radial
   first pairs faces by the solid between them (angular order
   around the edge); the plain fan split is also tried and
   whichever leaves fewer open edges is kept.  Only applied
   when every edge is balanced (as many a->b as b->a). *)

let face_normal_of (m : Mesh.mesh) (f : int array) =
  let nx = ref 0. and ny = ref 0. and nz = ref 0. in
  let k = Array.length f in
  for i = 0 to k - 1 do
    let a = m.Mesh.verts.(f.(i)) in
    let b = m.Mesh.verts.(f.((i + 1) mod k)) in
    nx := !nx +. (a.y -. b.y) *. (a.z +. b.z);
    ny := !ny +. (a.z -. b.z) *. (a.x +. b.x);
    nz := !nz +. (a.x -. b.x) *. (a.y +. b.y)
  done;
  norm { x = !nx; y = !ny; z = !nz }

(* upstream pair_radial: corners leaving along a non-manifold
   directed edge, grouped by directed edge; for each undirected
   edge a<b, sort the faces around it by angle and, when they
   alternate in direction with no ties, join each a->b face
   with the b->a face next to it on the solid side
   (decreasing angle), at both ends of the edge. *)
let pair_radial (m : Mesh.mesh) faces_arr start dcount
    corner_fi corner_i cv cnext parent find =
  let nc = Array.length cv in
  let keys = Array.make nc 0 and cis = Array.make nc 0 in
  let nsel = ref 0 in
  for c = 0 to nc - 1 do
    if dcount.(c) > 1 then begin
      keys.(!nsel) <- (cv.(c) lsl 32) lor cv.(cnext.(c));
      cis.(!nsel) <- c;
      incr nsel
    end
  done;
  let keys = Array.sub keys 0 !nsel and cis = Array.sub cis 0 !nsel in
  let ord = Array.init !nsel (fun i -> i) in
  radix_ord keys ord;
  let sk = Array.init !nsel (fun j -> keys.(ord.(j))) in
  let sc = Array.init !nsel (fun j -> cis.(ord.(j))) in
  (* run of entries equal to k in sorted sk (binary search;
     upstream key_range is a linear scan, same result) *)
  let key_range k =
    let lo = ref 0 and hi = ref !nsel in
    while !lo < !hi do
      let mid = (!lo + !hi) / 2 in
      if sk.(mid) < k then lo := mid + 1 else hi := mid
    done;
    let first = !lo in
    hi := !nsel;
    while !lo < !hi do
      let mid = (!lo + !hi) / 2 in
      if sk.(mid) <= k then lo := mid + 1 else hi := mid
    done;
    (first, !lo) in
  let unite x y =
    let rx = find x and ry = find y in
    if rx <> ry then parent.(rx) <- ry in
  let r = ref 0 in
  while !r < !nsel do
    let (f0, f1) = key_range sk.(!r) in
    r := f1;
    let a = sk.(f0) lsr 32 and b = sk.(f0) land 0xffffffff in
    if a < b then begin
      let (b0, b1) = key_range ((b lsl 32) lor a) in
      let pa = m.Mesh.verts.(a) in
      let d = norm (sub m.Mesh.verts.(b) pa) in
      let u0 = if abs_float d.x < 0.9
        then { x = 1.; y = 0.; z = 0. }
        else { x = 0.; y = 1.; z = 0. } in
      let u = norm (sub u0 (mul d (dot u0 d))) in
      let w = cross d u in
      let nn = (f1 - f0) + (b1 - b0) in
      let ks = Array.make nn 0. in
      let cs = Array.make nn 0 and fwd = Array.make nn false in
      for j = 0 to nn - 1 do
        let is_fwd = j < f1 - f0 in
        let c = sc.(if is_fwd then f0 + j else b0 + (j - (f1 - f0))) in
        let n = face_normal_of m faces_arr.(corner_fi.(c)) in
        let t = if is_fwd then cross n d else cross d n in
        ks.(j) <- atan2 (dot t w) (dot t u);
        cs.(j) <- c; fwd.(j) <- is_fwd
      done;
      let ord = Array.init nn (fun i -> i) in
      Array.stable_sort (fun x y -> compare ks.(x) ks.(y)) ord;
      let ok = ref (nn >= 4 && nn mod 2 = 0) in
      let j = ref 0 in
      while !ok && !j < nn do
        let p = ord.(!j) and q = ord.((!j + 1) mod nn) in
        ok := fwd.(p) <> fwd.(q) && ks.(p) <> ks.(q);
        incr j
      done;
      if !ok then
        for j = 0 to nn - 1 do
          let p = ord.(j) in
          if fwd.(p) then begin
            let cf = cs.(p) in
            let cg = cs.(ord.((j + nn - 1) mod nn)) in
            let ff = corner_fi.(cf) and fi = corner_i.(cf) in
            let gf = corner_fi.(cg) and gi = corner_i.(cg) in
            let fl = Array.length faces_arr.(ff) in
            let gl = Array.length faces_arr.(gf) in
            (* corners at a, then at b *)
            unite (start.(ff) + fi)
              (start.(gf) + (gi + 1) mod gl);
            unite (start.(ff) + (fi + 1) mod fl)
              (start.(gf) + gi)
          end
        done
    end
  done

(* upstream split_fans: Fans_unbalanced when some edge is
   unbalanced; Fans_collapsed when it only closed non-manifold
   edges hardly longer than the weld distance (call again);
   else Fans_done (split mesh, non-manifold existed, mesh as
   it was before radial pairing) *)
type fans_result =
  | Fans_unbalanced
  | Fans_collapsed of Mesh.mesh
  | Fans_done of Mesh.mesh * bool * Mesh.mesh option

let split_fans_gen radial eps (m : Mesh.mesh) =
  let faces_arr = Array.of_list (List.map Array.of_list m.Mesh.faces) in
  let nf = Array.length faces_arr in
  let start = Array.make nf 0 in
  let nc = ref 0 in
  for fi = 0 to nf - 1 do
    start.(fi) <- !nc;
    nc := !nc + Array.length faces_arr.(fi)
  done;
  let nc = !nc in
  if nc = 0 then Fans_done (m, false, None)
  else begin
    let cv = Array.make nc 0 and cnext = Array.make nc 0 in
    let corner_fi = Array.make nc 0 and corner_i = Array.make nc 0 in
    let keys = Array.make nc 0 in
    for fi = 0 to nf - 1 do
      let f = faces_arr.(fi) in
      let k = Array.length f in
      for i = 0 to k - 1 do
        let c = start.(fi) + i in
        cv.(c) <- f.(i);
        cnext.(c) <- start.(fi) + (i + 1) mod k;
        corner_fi.(c) <- fi; corner_i.(c) <- i;
        let a = f.(i) and b = f.((i + 1) mod k) in
        keys.(c) <- if a < b then (a lsl 32) lor b
                    else (b lsl 32) lor a
      done
    done;
    let ord = Array.init nc (fun i -> i) in
    radix_ord keys ord;
    let dcount = Array.make nc 0 in
    let joins = ref [] in
    let short = ref [] in
    let nonman = ref false and balanced = ref true in
    let r = ref 0 in
    while !balanced && !r < nc do
      let key = keys.(ord.(!r)) in
      let re = ref (!r + 1) in
      while !re < nc && keys.(ord.(!re)) = key do incr re done;
      let a = key lsr 32 and b = key land 0xffffffff in
      if a = b then begin
        let run = !re - !r in
        for q = !r to !re - 1 do dcount.(ord.(q)) <- run done;
        if run = 1 then
          joins := (ord.(!r), cnext.(ord.(!r))) :: !joins
        else nonman := true
      end else begin
        let fw = ref 0 and cf = ref 0 and cb = ref 0 in
        for q = !r to !re - 1 do
          let c = ord.(q) in
          if cv.(c) = a then (incr fw; cf := c) else cb := c
        done;
        let bw = (!re - !r) - !fw in
        if !fw <> bw then balanced := false
        else begin
          for q = !r to !re - 1 do dcount.(ord.(q)) <- !fw done;
          if !fw = 1 then begin
            joins := (!cf, cnext.(!cb)) :: !joins;
            joins := (!cb, cnext.(!cf)) :: !joins
          end else begin
            nonman := true;
            (* upstream: a non-manifold edge hardly longer
               than the weld distance, where the angles of
               the faces say nothing, is closed first *)
            if radial then begin
              let d = sub m.Mesh.verts.(a) m.Mesh.verts.(b) in
              if dot d d <= eps *. eps *. 64. then
                short := (a, b) :: !short
            end
          end
        end
      end;
      r := !re
    done;
    if not !balanced then Fans_unbalanced
    else if !short <> [] then begin
      let faces = ref m.Mesh.faces in
      List.iter (fun (a, b) ->
        faces := List.filter_map (fun f ->
          match f with
          | [] -> None
          | _ ->
            let last0 = List.nth f (List.length f - 1) in
            let last = ref (if last0 = b then a else last0) in
            let out = ref [] in
            List.iter (fun v0 ->
              let v = if v0 = b then a else v0 in
              if v <> !last then out := v :: !out;
              last := v) f;
            let f' = List.rev !out in
            if List.length f' < 3 then None else Some f')
          !faces) (List.rev !short);
      Fans_collapsed { m with Mesh.faces = !faces }
    end
    else begin
      let parent = Array.init nc (fun i -> i) in
      let rec find i =
        if parent.(i) = i then i
        else (parent.(i) <- find parent.(i); parent.(i)) in
      if !nonman && radial then
        pair_radial m faces_arr start dcount corner_fi corner_i
          cv cnext parent find;
      List.iter (fun (x, y) ->
        let rx = find x and ry = find y in
        if rx <> ry then parent.(rx) <- ry) !joins;
      (* no vertex with two fans: mesh unchanged *)
      let first_root = Array.make (Array.length m.Mesh.verts) (-1) in
      let need_split = ref false in
      for c = 0 to nc - 1 do
        let v = cv.(c) and root = find c in
        if first_root.(v) < 0 then first_root.(v) <- root
        else if first_root.(v) <> root then need_split := true
      done;
      if not !need_split then
        Fans_done (m, !nonman,
                   if !nonman && radial then Some m else None)
      else begin
      (* one vertex copy per (vertex, fan root), in the order
         of the corners that first need it; the first fan at a
         vertex keeps the original vertex id order upstream
         makes copies only for later fans, but ids are then
         compacted by from_polys/report anyway — here every
         fan gets a fresh id in corner order, same shells *)
      let new_id = Hashtbl.create 256 in
      let verts = ref [] in
      let nv = ref 0 in
      let corner_vert = Array.make nc 0 in
      for c = 0 to nc - 1 do
        let key = (cv.(c) lsl 32) lor find c in
        corner_vert.(c) <-
          (try Hashtbl.find new_id key
           with Not_found ->
             let id = !nv in
             incr nv;
             verts := m.Mesh.verts.(cv.(c)) :: !verts;
             Hashtbl.replace new_id key id;
             id)
      done;
      let faces = List.init nf (fun fi ->
        let f = faces_arr.(fi) in
        List.init (Array.length f)
          (fun i -> corner_vert.(start.(fi) + i))) in
      Fans_done ({ Mesh.verts = Array.of_list (List.rev !verts);
                   faces },
                 !nonman,
                 if !nonman && radial then Some m else None)
      end
    end
  end

(* upstream drop_flat: corners that are none (a vertex in
   exactly two faces, entered and left by the same two
   neighbours, lying on the straight way between them or
   next to one) come out of both faces; a small loop of a
   face that starts and ends in one corner is a face of
   its own; then faces under three corners go *)
let drop_flat (m : Mesh.mesh) eps =
  let nv = Array.length m.Mesh.verts in
  let seen = Array.make nv (0, 0, 0, 0) in
  let two = ref [] and again = ref [] in
  List.iteri (fun fi f ->
    match f with
    | [] -> ()
    | _ ->
      let a = ref (List.nth f (List.length f - 1)) in
      List.iteri (fun j v ->
        let c = List.nth f ((j + 1) mod List.length f) in
        let (s0, s1, s2, s3) = seen.(v) in
        if s0 <> 0 && (if s0 = 2 then s2 else s1) = fi then
          again := fi :: !again;
        if s0 = 0 then seen.(v) <- (1, fi, !a, c)
        else if s0 = 1 && !a = s3 && c = s2 && !a <> c then begin
          seen.(v) <- (2, s1, fi, c); two := v :: !two
        end else seen.(v) <- (3, fi, 0, 0);
        a := v) f) m.Mesh.faces;
  let faces = Array.of_list m.Mesh.faces in
  let near = eps *. eps *. 64. in
  let next_to a b =
    let d = sub m.Mesh.verts.(a) m.Mesh.verts.(b) in
    dot d d <= near in
  let along a b x =
    let d = sub b a in
    let t = dot (sub x a) d /. max (dot d d) 1e-300 in
    if t >= 0. && t <= 1.
       && len (sub (add a (mul d t)) x) <= eps *. 2.
    then t else -1. in
  let some = ref false in
  List.iter (fun v ->
    let (s0, s1, s2, _) = seen.(v) in
    if s0 = 2 then begin
      let pf = faces.(s1) and qf = faces.(s2) in
      if List.length pf >= 3 && List.length qf >= 3
         && List.length pf + List.length qf >= 7 then begin
        let pa = Array.of_list pf in
        let i = ref 0 in
        while !i + 1 < Array.length pa && pa.(!i) <> v do incr i done;
        let k = Array.length pa in
        let a = pa.((!i + k - 1) mod k) and c = pa.((!i + 1) mod k) in
        if along m.Mesh.verts.(a) m.Mesh.verts.(c) m.Mesh.verts.(v) >= 0.
           || next_to a v || next_to c v then begin
          faces.(s1) <- List.filter (fun x -> x <> v) faces.(s1);
          faces.(s2) <- List.filter (fun x -> x <> v) faces.(s2);
          some := true
        end
      end
    end) (List.rev !two);
  let extra = ref [] in
  List.iter (fun i ->
    if i < Array.length faces then begin
      let f = Array.of_list faces.(i) in
      let k = ref 1 in
      while !k < Array.length f && next_to f.(!k - 1) f.(!k) do
        incr k
      done;
      let g = ref [] in
      for j = 0 to Array.length f - 1 do
        let v = f.((!k + j) mod Array.length f) in
        let ga = Array.of_list (List.rev !g) in
        let ii = ref (Array.length ga) in
        let cut = ref false in
        while not !cut && !ii > 0 && next_to ga.(!ii - 1) v do
          decr ii;
          if ga.(!ii) = v then begin
            extra := Array.to_list
              (Array.sub ga !ii (Array.length ga - !ii)) :: !extra;
            g := List.rev (Array.to_list (Array.sub ga 0 !ii));
            some := true; cut := true
          end
        done;
        g := v :: !g
      done;
      faces.(i) <- List.rev !g
    end) (List.rev !again);
  if not !some then m
  else
    { m with Mesh.faces =
        List.filter (fun f -> List.length f >= 3)
          (Array.to_list faces @ List.rev !extra) }

(* upstream split_kept / split_nonmanifold: eps from the
   original bbox, short-edge collapse retried until it
   settles, plain pairing tried on the collapsed mesh *)
let split_nonmanifold (m : Mesh.mesh) =
  let lo, hi = Mesh.bbox m in
  let eps = 1e-7 *. len (sub hi lo) in
  let rec go m =
    match split_fans_gen true eps m with
    | Fans_unbalanced -> (m, None)
    | Fans_collapsed m' -> go m'
    | Fans_done (r, _, orig) -> (r, orig) in
  let (r, orig) = go m in
  let r =
    match orig with
    | None -> r
    | Some o ->
      let o = match split_fans_gen false eps o with
        | Fans_done (o, _, _) -> o
        | _ -> o in
      let oe x = let rp = Mesh.report x in
                 rp.Mesh.boundary + rp.Mesh.nonmanifold in
      if oe o < oe r then o else r in
  drop_flat r eps

let split_fans = split_nonmanifold

(* upstream is_watertight: paired directed edges of tri_mesh
   (empty is watertight upstream: paired of no triangles) *)
let is_watertight_raw (m : Mesh.mesh) =
  (* tri_idx: same tri_mesh order, cached, no tuple list *)
  let vs, tidx = Mesh.tri_idx m in
  let nv = Array.length vs in
  let bad = ref false in
  let keys = Array.make (Array.length tidx) 0 in
  let ki = ref 0 in
  for t = 0 to Array.length tidx / 3 - 1 do
    let a = tidx.(3 * t) and b = tidx.(3 * t + 1)
    and c = tidx.(3 * t + 2) in
    if a = b || b = c || c = a || max a (max b c) >= nv
    then bad := true;
    let emit u v =
      keys.(!ki) <- ((if u < v then (u lsl 32) lor v
                      else (v lsl 32) lor u) lsl 1)
                    lor (if u < v then 0 else 1);
      incr ki in
    emit a b; emit b c; emit c a
  done;
  if !bad then false
  else begin
    let ord = Array.init !ki (fun i -> i) in
    radix_ord keys ord;
    let ok = ref true and r = ref 0 in
    while !ok && !r < !ki do
      let key = keys.(ord.(!r)) in
      (* each directed edge once, with its reverse next *)
      if key land 1 = 1 then ok := false
      else if !r + 1 >= !ki || keys.(ord.(!r + 1)) <> key lor 1
      then ok := false
      else r := !r + 2
    done;
    !ok
  end

(* upstream open_edges: report boundary + nonmanifold *)
let open_edges (m : Mesh.mesh) =
  let rp = Mesh.report m in
  rp.Mesh.boundary + rp.Mesh.nonmanifold

(* upstream shells: face groups joined through shared corners *)
let shells_raw (m : Mesh.mesh) =
  let nv = Array.length m.Mesh.verts in
  let parent = Array.init nv (fun i -> i) in
  let rec root x =
    if parent.(x) = x then x
    else (parent.(x) <- root parent.(x); parent.(x)) in
  let used = Array.make nv false in
  List.iter (fun f ->
    match f with
    | [] -> ()
    | v0 :: rest ->
      used.(v0) <- true;
      List.iter (fun v ->
        used.(v) <- true;
        parent.(root v) <- root v0) rest) m.Mesh.faces;
  let n = ref 0 in
  Array.iteri (fun i u -> if u && root i = i then incr n) used;
  !n

(* 8-entry physical-topology memo for the two predicates
   boolean_checked/settle ask repeatedly on the same meshes *)
let wt_memo : (int list list * int * bool) option array =
  Array.make 8 None
let sh_memo : (int list list * int * int) option array =
  Array.make 8 None
let memo_at = ref 0
let is_watertight (m : Mesh.mesh) =
  let nv = Array.length m.Mesh.verts in
  let found = ref None in
  for i = 0 to 7 do
    match wt_memo.(i) with
    | Some (f, n, wt) when f == m.Mesh.faces && n = nv ->
      found := Some wt
    | _ -> ()
  done;
  match !found with
  | Some wt -> wt
  | None ->
    let wt = is_watertight_raw m in
    wt_memo.(!memo_at) <- Some (m.Mesh.faces, nv, wt);
    memo_at := (!memo_at + 1) land 7; wt
let shells (m : Mesh.mesh) =
  let nv = Array.length m.Mesh.verts in
  let found = ref None in
  for i = 0 to 7 do
    match sh_memo.(i) with
    | Some (f, n, sh) when f == m.Mesh.faces && n = nv ->
      found := Some sh
    | _ -> ()
  done;
  match !found with
  | Some sh -> sh
  | None ->
    let sh = shells_raw m in
    sh_memo.(!memo_at) <- Some (m.Mesh.faces, nv, sh);
    memo_at := (!memo_at + 1) land 7; sh

let has_polygons (m : Mesh.mesh) =
  List.exists (fun f -> List.length f > 3) m.Mesh.faces

(* upstream tri_copy *)
let tri_copy (m : Mesh.mesh) =
  let vs, ts = Mesh.tri_mesh m in
  { Mesh.verts = vs;
    faces = List.map (fun (a, b, c) -> [a; b; c]) ts }

(* Cut self-crossing faces and keep regions with solid only behind them.
   On coincident faces, keep only the earliest source face. *)
let untangle (m : Mesh.mesh) =
  let lo, hi = Mesh.bbox m in
  let size = max (len (sub hi lo)) 1e-12 in
  let seps = eps *. min 1. size in
  let eps = 1e-9 *. size in
  let t = tri_copy m in
  let ps = Array.of_list (to_polys t) in
  let grid = grid_new (Array.map (fun p -> p.bx) ps) in
  let ray = ray_grid_new t lo hi in
  let near = ref [] and out = ref [] in
  Array.iteri (fun i p ->
    let low, high = p.bx in
    grid_query grid low high eps near;
    let crossing = List.filter_map (fun j ->
      if j <> i && may_cross p ps.(j) eps then Some ps.(j) else None) !near in
    List.iter (fun f ->
      let c = centroid_poly f in
      let d = mul f.n (eps *. 10.) in
      if ray_wound ray (sub c d) && not (ray_wound ray (add c d))
         && not (List.exists (fun j ->
           let q = ps.(j) in
           j < i && abs_float (dot q.n c -. q.w) < eps
           && pt_in_convex c q.v q.n 0.) !near)
      then out := f :: !out)
      (split_local p crossing eps seps)) ps;
  from_polys (merge_fragments (List.rev !out) ps)

(* upstream boolean_regions(a, b, op, relative, sides, flush) *)
let boolean_regions (a : Mesh.mesh) (b : Mesh.mesh) op relative sides flush =
  let alo, ahi = Mesh.bbox a and blo, bhi = Mesh.bbox b in
  let scale = 1. +. len (sub ahi alo) +. len (sub bhi blo) in
  let ray_a = timed "ray_grid" (fun () -> ray_grid_new a blo bhi) () in
  let polys = timed "local_polys" (fun () ->
    local_polys_gen a b op ray_a scale relative sides flush) () in
  timed "from_polys" (fun () -> from_polys polys) ()

(* upstream boolean_local *)
let boolean_local (a : Mesh.mesh) (b : Mesh.mesh) op =
  boolean_regions a b op false false (ref false)

(* upstream boolean_once: no second try, however it comes out *)
let boolean_once (a : Mesh.mesh) (b : Mesh.mesh) op =
  split_nonmanifold (boolean_local a b op)

(* BSP boolean, upstream boolean_impl *)
let boolean_bsp (a : Mesh.mesh) (b : Mesh.mesh) op =
  if a.Mesh.faces = [] then (if op = Union then b else a)
  else if b.Mesh.faces = [] then
    (if op = Intersect then Mesh.empty else a)
  else if not (bbox_overlap a b) then
    (match op with
     | Union -> Mesh.append a b
     | Subtract -> a
     | Intersect -> Mesh.empty)
  else begin
    let alo, ahi = Mesh.bbox a and blo, bhi = Mesh.bbox b in
    let scale = 1. +. len (sub ahi alo) +. len (sub bhi blo) in
    let pad = 1e-6 *. scale in
    let pa_fi = to_polys_fi a in
    let na = List.length pa_fi in
    let pb_fi = List.map (fun (p, fi) -> ({ p with id = p.id + na }, fi))
                  (to_polys_fi b) in
    let pa = List.map fst pa_fi and pb = List.map fst pb_fi in
    let originals = Array.of_list (pa @ pb) in
    let boxes_a = Array.of_list (List.map (fun p -> p.bx) pa) in
    let boxes_b = Array.of_list (List.map (fun p -> p.bx) pb) in
    let ray_b = ray_grid_new b alo ahi in
    let cand_a, in_a = timed "classify_a" (fun () ->
      classify a pa_fi boxes_a boxes_b (ray_inside ray_b) pad) () in
    let ray_a = ray_grid_new a blo bhi in
    let cand_b, in_b = timed "classify_b" (fun () ->
      classify b pb_fi boxes_b boxes_a (ray_inside ray_a) pad) () in
    let out_rev = ref [] in
    let ca = sort_out pa cand_a in_a (op = Intersect) false out_rev in
    let cb = sort_out pb cand_b in_b (op <> Union) (op = Subtract) out_rev in
    if ca <> [] || cb <> [] then begin
      let ta = timed "bsp_a" (fun () -> bsp_build pa) ()
      and tb = timed "bsp_b" (fun () -> bsp_build pb) () in
      if op <> Union then invert ta;
      if op = Intersect then invert tb;
      let flip_all = List.map flip_poly in
      let a1 = timed "clip_a" (fun () ->
        clip_polys tb (if op = Union then ca else flip_all ca)) () in
      out_rev := List.rev_append
        (if op = Union then a1 else flip_all a1) !out_rev;
      let b1 = timed "clip_b1" (fun () -> clip_polys ta cb) () in
      let b2 = timed "clip_b2" (fun () ->
        clip_polys ta (flip_all b1)) () in
      out_rev := List.rev_append
        (if op = Subtract then b2 else flip_all b2) !out_rev
    end;
    (* upstream boolean_impl exit: merge_fragments(out, originals, false) *)
    let mf = timed "merge_frag" (fun () ->
      merge_fragments_gen (List.rev !out_rev) originals false) () in
    let r = timed "from_polys" (fun () -> from_polys mf) () in
    prof_dump (); r
  end

(* upstream boolean_checked: local exact boolean first; BSP
   fallback if the local result of two closed inputs is not
   closed, after split_nonmanifold, a sides retry where
   faces lie flush, and a triangulated retry where long
   polygons cross at grazing angles.  Returns the result
   and whether it is watertight. *)
let boolean_checked (a : Mesh.mesh) (b : Mesh.mesh) op =
  if a.Mesh.faces = [] || b.Mesh.faces = []
     || not (bbox_overlap a b)
  then (boolean_bsp a b op, false)
  else begin
    let flush = ref false in
    let local = boolean_regions a b op false false flush in
    let c = is_watertight local in
    if c || not (is_watertight a && is_watertight b) then (local, c)
    else begin
      let local = split_nonmanifold local in
      if is_watertight local then (local, true)
      else begin
        let sides_r =
          if !flush then begin
            let r = boolean_regions a b op false true flush in
            if is_watertight r then Some r else None
          end else None in
        match sides_r with
        | Some r -> (r, true)
        | None ->
          let tri_r =
            if has_polygons a || has_polygons b then begin
              let r = boolean_local (tri_copy a) (tri_copy b) op in
              if is_watertight r then Some r else None
            end else None in
          (match tri_r with
           | Some r -> (r, true)
           | None ->
             let bsp = boolean_bsp a b op in
             let c = is_watertight bsp in
             if not c && open_edges local < open_edges bsp
             then (local, false)
             else (bsp, c))
      end
    end
  end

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
  let oy, oz = ray.rg_off in
  let py = p0.y +. oy and pz = p0.z +. oz in
  let laps = ref 0 in
  (* only the (y,z) cell's triangles can cover (py,pz), as in
     ray_inside; scanning all made untangle quadratic *)
  let ky = (py -. ray.rg_lo.y) /. ray.rg_cy in
  let y = if ky < 0. then 0
    else if ky >= float ray.rg_ny then ray.rg_ny - 1
    else int_of_float ky in
  let kz = (pz -. ray.rg_lo.z) /. ray.rg_cz in
  let z = if kz < 0. then 0
    else if kz >= float ray.rg_nz then ray.rg_nz - 1
    else int_of_float kz in
  let cell = z * ray.rg_ny + y in
  for k = ray.rg_start.(cell) to ray.rg_start.(cell + 1) - 1 do
    let t = ray.rg_idx.(k) in
    let a = ray.rg_vs.(ray.rg_tidx.(3 * t)) in
    let b = ray.rg_vs.(ray.rg_tidx.(3 * t + 1)) in
    let c = ray.rg_vs.(ray.rg_tidx.(3 * t + 2)) in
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
  let seps = 1e-7 *. min 1. size in
  let vs, ts = Mesh.tri_mesh m in
  let t = { Mesh.verts = vs;
            faces = List.map (fun (a, b, c) -> [a; b; c]) ts } in
  let ps = Array.of_list (to_polys t) in
  let ray = ray_grid_new t lo hi in
  (* candidate crossing polys by box grid over poly boxes *)
  let boxes = Array.map (fun p -> p.bx) ps in
  let tris = Array.map (fun p ->
    match p.v with a :: b :: c :: _ -> (a, b, c)
    | _ -> (zero, zero, zero)) ps in
  let g = tri_grid_new tris in
  let out = ref [] in
  Array.iteri (fun i p ->
    let (plo, phi) = boxes.(i) in
    let pad = v3 eps eps eps in
    let crossing = ref [] in
    tri_grid_query g (sub plo pad) (add phi pad) (fun j ->
      if j <> i && may_cross p ps.(j) eps
      then crossing := ps.(j) :: !crossing);
    List.iter (fun f ->
      let c = centroid_poly f in
      let d = mul f.n (eps *. 10.) in
      if ray_wound ray (sub c d)
         && not (ray_wound ray (add c d))
      then out := f :: !out)
      (split_local p !crossing eps seps)) ps;
  from_polys (merge_fragments !out ps)



(* upstream drop_dust: pieces and bubbles under a millionth of
   the signed volume go (offset thread grooves leave some) *)
let drop_dust (m : Mesh.mesh) =
  let vs, ts = Mesh.tri_mesh m in
  let parent = Array.init (Array.length vs) (fun i -> i) in
  let rec find i =
    if parent.(i) = i then i
    else (parent.(i) <- find parent.(i); parent.(i)) in
  List.iter (fun (a, b, c) ->
    parent.(find a) <- find b; parent.(find a) <- find c) ts;
  let size = Array.make (Array.length vs) 0. in
  let o = fst (Mesh.bbox m) in
  let all = ref 0. in
  List.iter (fun (a, b, c) ->
    let v = dot (sub vs.(a) o)
              (cross (sub vs.(b) o) (sub vs.(c) o)) in
    size.(find a) <- size.(find a) +. v;
    all := !all +. v) ts;
  { m with Mesh.faces = List.filter (fun f ->
      match f with
      | v :: _ -> abs_float size.(find v) >= 1e-6 *. !all
      | [] -> false) m.Mesh.faces }

(* upstream boolean_try: relative-tolerance retry, then the
   tool nudged by 1e-5 of its size, before leaving a hole *)
let rec boolean_try (a : Mesh.mesh) (b : Mesh.mesh) op retry =
  let r, closed = boolean_checked a b op in
  let r = split_nonmanifold r in
  if retry && not closed && not (is_watertight r)
     && is_watertight a && is_watertight b
  then begin
    let local = boolean_regions a b op true false (ref false) in
    if is_watertight local then split_nonmanifold local
    else begin
      let blo, bhi = Mesh.bbox b in
      let nudged = Mesh.translate b
        (mul (v3 0.31 0.57 0.76) (1e-5 *. len (sub bhi blo))) in
      let n = boolean_try a nudged op false in
      if is_watertight n then n else r
    end
  end else r

(* ---- upstream boolean_near and its helpers ---- *)

(* upstream drop_unused *)
let drop_unused (m : Mesh.mesh) =
  let used = Array.make (Array.length m.Mesh.verts) (-1) in
  List.iter (List.iter (fun v -> used.(v) <- 0)) m.Mesh.faces;
  let verts = ref [] and n = ref 0 in
  Array.iteri (fun i p ->
    if used.(i) = 0 then begin
      used.(i) <- !n; incr n; verts := p :: !verts
    end) m.Mesh.verts;
  { Mesh.verts = Array.of_list (List.rev !verts);
    faces = List.map (List.map (fun v -> used.(v))) m.Mesh.faces }

(* upstream open_dir: directed edges no face runs the other
   way, sorted as packed keys; false if an edge repeats *)
let open_dir faces =
  let ne = List.fold_left (fun a f -> a + List.length f) 0 faces in
  let keys = Array.make ne 0 and ki = ref 0 in
  List.iter (fun f ->
    match f with
    | [] -> ()
    | first :: rest ->
      let prev = ref first in
      let emit a b =
        keys.(!ki) <- ((if a < b then (a lsl 32) lor b
                        else (b lsl 32) lor a) lsl 1)
                      lor (if a < b then 0 else 1);
        incr ki in
      List.iter (fun v -> emit !prev v; prev := v) rest;
      emit !prev first) faces;
  let ord = Array.init ne (fun i -> i) in
  radix_ord keys ord;
  let ok = ref true and out = ref [] and r = ref 0 in
  while !ok && !r < ne do
    let e = keys.(ord.(!r)) in
    incr r;
    let next = if !r < ne then keys.(ord.(!r)) else -1 in
    if next = e then ok := false
    else if next = e lxor 1 then begin
      incr r;
      if !r < ne && keys.(ord.(!r)) = next then ok := false
    end else if e lsr 33 <> (e lsr 1) land 0xffffffff then begin
      let a = e lsr 33 and b = (e lsr 1) land 0xffffffff in
      out := (if e land 1 = 0 then (a lsl 32) lor b
              else (b lsl 32) lor a) :: !out
    end
  done;
  let out = Array.of_list !out in
  let ord = Array.init (Array.length out) (fun i -> i) in
  radix_ord out ord;
  (!ok, Array.map (fun i -> out.(i)) ord)

(* upstream pieces: twice vertices less edges plus faces,
   but for the open edges, and the number of pieces; the
   piece of each open edge goes in the low half of its pair *)
let pieces faces nv x pairs =
  let chi = ref 0 and n = ref 0 in
  let parent = Array.make nv (-1) in
  let rec root v =
    if parent.(v) = v then v
    else (parent.(v) <- root parent.(v); parent.(v)) in
  List.iter (fun f ->
    chi := !chi + 2;
    let r = ref (-1) in
    List.iter (fun v ->
      chi := !chi - 1;
      if parent.(v) < 0 then begin
        parent.(v) <- v; chi := !chi + 2; incr n
      end;
      let q = root v in
      if !r >= 0 && q <> !r then begin
        parent.(!r) <- q; decr n
      end;
      r := q) f) faces;
  Array.iteri (fun i e ->
    pairs.(i) <- (pairs.(i) lsl 32) lor root (e lsr 32)) x;
  (!chi, !n)

(* upstream same_shape *)
let same_shape a_faces b_faces nv x =
  let pairs = Array.copy x in
  let i = pieces a_faces nv x pairs in
  let j = pieces b_faces nv x pairs in
  let ord = Array.init (Array.length pairs) (fun k -> k) in
  radix_ord pairs ord;
  let sorted = Array.map (fun k -> pairs.(k)) ord in
  let uniq = ref 0 and prev = ref None in
  Array.iter (fun v ->
    if !prev <> Some v then begin incr uniq; prev := Some v end) sorted;
  i = j && snd i = !uniq

(* upstream apart: face f in front of a face of t that has
   all of t behind it *)
let apart (a : Mesh.mesh) f (t : Mesh.mesh) pad =
  let found = ref false in
  List.iter (fun g ->
    if not !found then begin
      let n = Mesh.face_normal t g in
      let w = dot n t.Mesh.verts.(List.hd g) +. pad in
      if List.for_all (fun v -> dot n a.Mesh.verts.(v) > w) f
         && Array.for_all (fun p -> dot n p <= w) t.Mesh.verts
      then found := true
    end) t.Mesh.faces;
  !found

(* upstream near_split: faces of a whose box meets a tool's
   (with same, only those not apart from it; without, also
   those touching them) move to p, outer marks the corners
   of the staying faces.  Gives p (faces in upstream pop
   order), the staying faces, and a RayGrid of the fan
   triangles a ray along +x from inside the tools' box can
   meet; None if too many faces are near. *)
let near_split (a : Mesh.mesh) tools (lo, hi) pad s outer same =
  let faces = Array.of_list a.Mesh.faces in
  let nf = Array.length faces in
  let grown = List.map (fun t ->
    let l, h = Mesh.bbox t in
    (sub l (v3 pad pad pad), add h (v3 pad pad pad))) tools in
  (* per tool, a byte of sides a corner is beyond; a face's
     box meets the tool's when its corners share no bit, and
     meets the part at +x of it when they share none but the
     last (upstream packs the bytes; here per tool) *)
  let side_bits p (l, h) =
    (if p.x < l.x then 1 else 0)
    lor (if p.y < l.y then 2 else 0)
    lor (if p.y > h.y then 4 else 0)
    lor (if p.z < l.z then 8 else 0)
    lor (if p.z > h.z then 16 else 0)
    lor (if p.x > h.x then 32 else 0) in
  (* mark: 1 = any_meet (fan tris into the ray grid),
     2 = close (moves to p) *)
  let mark = Array.make nf 0 in
  let seen = Array.make (Array.length a.Mesh.verts) false in
  let ntris = ref 0 and cnt = ref 0 in
  Array.iteri (fun fi f ->
    (* per-tool side bytes, folded without list allocation *)
    let any_meet = ref false and near = ref false in
    let rec scan gh tl_g t tl_t =
      let byte =
        let rec fold c = function
          | [] -> c
          | v :: tl -> fold (c land side_bits a.Mesh.verts.(v) gh) tl in
        fold 63 f in
      if byte land 0x1f = 0 then any_meet := true;
      if byte = 0 && not (same && apart a f t pad) then near := true;
      match tl_g, tl_t with
      | g :: gs, t :: ts -> scan g gs t ts
      | _ -> () in
    (match grown, tools with
     | g :: gs, t :: ts -> scan g gs t ts
     | _ -> ());
    if !any_meet then begin
      mark.(fi) <- 1;
      ntris := !ntris + max 0 (List.length f - 2);
      if !near then begin
        mark.(fi) <- 3; incr cnt;
        List.iter (fun v -> seen.(v) <- true) f
      end
    end) faces;
  (* exact-size fan tidx, chronological face order (the
     order the old consed list was reversed into); a
     growable buffer's doubling allocated more than the
     tuple list it replaced *)
  let tris = Array.make (3 * !ntris) 0 and tw = ref 0 in
  Array.iteri (fun fi f ->
    if mark.(fi) land 1 <> 0 then
      match f with
      | i0 :: rest ->
        let rec go = function
          | i :: (j :: _ as tl) ->
            tris.(!tw) <- i0; tris.(!tw + 1) <- i;
            tris.(!tw + 2) <- j; tw := !tw + 3;
            go tl
          | _ -> () in
        go rest
      | [] -> ()) faces;
  if not same && !cnt * 2 > nf then None
  else begin
    (* upstream near_split partition: stay faces swap to the
       front in encounter order; p.faces are the tail popped
       off the end (not simply reverse original order) *)
    let part = Array.copy faces in
    let w = ref 0 in
    for fi = 0 to nf - 1 do
      let f = part.(fi) in
      let stays = mark.(fi) land 2 = 0
        && List.for_all (fun v -> same || not seen.(v)) f in
      if stays then begin
        List.iter (fun v -> outer.(v) <- true) f;
        part.(fi) <- part.(!w); part.(!w) <- f; incr w
      end
    done;
    let stay = Array.to_list (Array.sub part 0 !w) in
    let moved = ref [] in
    for i = !w to nf - 1 do moved := part.(i) :: !moved done;
    Some (stay, !moved,
          ray_grid_build a.Mesh.verts tris !ntris lo hi s)
  end

(* upstream boolean_near(a, b, tools, op, same, sides):
   Err false = does not apply; Err true = new faces do not
   close up (a restored, stay faces first then the moved
   faces in original order, as upstream leaves it); with
   same, Err false also if it would split a or open/close
   a tunnel.  a is updated in place on Ok. *)
let boolean_near (a : Mesh.mesh ref) (b : Mesh.mesh) tools op same sides =
  let nv = Array.length !a.Mesh.verts in
  if (not same && List.length !a.Mesh.faces < 4096)
     || b.Mesh.faces = [] || op = Intersect
  then Error false
  else begin
    let alo, ahi = Mesh.bbox !a and blo, bhi = Mesh.bbox b in
    let scale = 1. +. len (sub ahi alo) +. len (sub bhi blo) in
    let outer = Array.make nv false in
    let s = len (vmax (sub ahi alo) (v3 1e-9 1e-9 1e-9)) in
    match near_split !a tools (blo, bhi) (1e-6 *. scale) s outer same with
    | None -> Error false
    | Some (stay, moved_rev, ray) ->
      let p = { !a with Mesh.faces = moved_rev } in
      let polys = local_polys_gen p b op ray scale false sides
                    (ref false) in
      (* seed corners (on staying faces) first, in p order *)
      let seed = ref [] and sv = ref [] and holes = ref [] in
      let seen = Array.make nv false in
      List.iter (List.iter (fun v ->
        if not seen.(v) then begin
          seen.(v) <- true;
          if outer.(v) then begin
            seed := v :: !seed; sv := !a.Mesh.verts.(v) :: !sv
          end else holes := v :: !holes
        end)) moved_rev;
      let seed = Array.of_list (List.rev !seed) in
      let sv = List.rev !sv in
      let holes = ref !holes in
      let d = if op = Union
              then sub (vmax ahi bhi) (vmin alo blo)
              else sub ahi alo in
      let eps = 1e-7 *. len d in
      let r = from_polys_gen polys eps sv in
      let ok_y, y = open_dir moved_rev in
      let r =
        if same then begin
          let at = Array.make nv (-1) in
          Array.iteri (fun i v -> at.(v) <- i) seed;
          let skip = Array.map (fun e ->
            let i = at.(e lsr 32) and j = at.(e land 0xffffffff) in
            (min i j lsl 32) lor max i j) y in
          let ord = Array.init (Array.length skip) (fun i -> i) in
          radix_ord skip ord;
          thread_edges_skip r eps (Array.map (fun i -> skip.(i)) ord)
        end else thread_edges r eps in
      (* upstream boolean_near: drop_flat on the patch before
         the close-up checks -- a corner within tolerance of
         the line between its neighbours, with only two faces
         around it on the patch, would otherwise be cut off
         as the same ear by both faces when triangulated *)
      let r' = drop_flat r eps in
      let loose = r' != r in
      let r = r' in
      let k = Array.length seed in
      let tri_faces =
        List.concat_map (fun f ->
          match f with
          | i0 :: rest ->
            let rec go = function
              | i :: (j :: _ as tl) -> [i0; i; j] :: go tl
              | _ -> [] in
            go rest
          | [] -> []) r.Mesh.faces in
      let ok = ref (ok_y
        && Array.length r.Mesh.verts >= k
        && (not same || fst (open_dir tri_faces))) in
      let map = Array.make (Array.length r.Mesh.verts) 0 in
      let n = ref nv in
      Array.iteri (fun j p ->
        map.(j) <-
          if j < k then begin
            if p <> !a.Mesh.verts.(seed.(j)) then ok := false;
            seed.(j)
          end else match !holes with
            | h :: tl -> holes := tl; h
            | [] -> incr n; !n - 1) r.Mesh.verts;
      let rfaces = List.map (List.map (fun v -> map.(v))) r.Mesh.faces in
      let ok_x, x = open_dir rfaces in
      let closes = !ok && ok_x && x = y in
      let ok = closes
               && (not same || same_shape rfaces moved_rev !n x) in
      if ok then begin
        let verts = Array.make !n zero in
        Array.blit !a.Mesh.verts 0 verts 0 nv;
        Array.iteri (fun j p -> verts.(map.(j)) <- p) r.Mesh.verts;
        (* upstream pushes r.faces popped: reversed *)
        let out = { Mesh.verts = verts;
                    faces = stay @ List.rev rfaces } in
        a := (if loose || !holes <> [] then drop_unused out
              else out);
        Ok ()
      end else begin
        a := { !a with Mesh.faces = stay @ List.rev moved_rev };
        Error (not closes)
      end
  end

(* upstream near_or_moved: boolean_near, sides retry, then
   the tool moved by 1e-5, 1e-4, 1e-3 of its size *)
let near_or_moved (a : Mesh.mesh ref) (b : Mesh.mesh) op =
  let blo, bhi = Mesh.bbox b in
  let e = len (sub bhi blo) in
  let r = boolean_near a b [b] op false false in
  let r = if r = Error true
          then boolean_near a b [b] op false true else r in
  let rec go r s =
    if r = Error true && s < 2e-3 *. e then begin
      let t = Mesh.translate b (mul (v3 0.31 0.57 0.76) s) in
      go (boolean_near a t [t] op false false) (s *. 10.)
    end else r in
  go r (1e-5 *. e)

(* Remove shells with less than a millionth of the signed total volume. *)
let drop_dust (m : Mesh.mesh) =
  let vs, ts = Mesh.tri_mesh m in
  let parent = Array.init (Array.length vs) Fun.id in
  let rec root i =
    let p = parent.(i) in
    if p = i then i
    else begin
      parent.(i) <- parent.(p);
      root parent.(i)
    end in
  List.iter (fun (a, b, c) ->
    parent.(root a) <- root b;
    parent.(root b) <- root c) ts;
  let volumes = Array.make (Array.length vs) 0. in
  let origin, _ = Mesh.bbox m in
  let total = List.fold_left (fun total (a, b, c) ->
    let v = dot (sub vs.(a) origin)
        (cross (sub vs.(b) origin) (sub vs.(c) origin)) in
    let i = root a in
    volumes.(i) <- volumes.(i) +. v;
    total +. v) 0. ts in
  let faces = List.filter (function
    | (a :: _ :: _ :: _) -> abs_float volumes.(root a) >= 1e-6 *. total
    | _ -> false) m.faces in
  { m with faces }

(* upstream boolean_in: near the tool it is changed in place *)
let boolean_in (a : Mesh.mesh) (b : Mesh.mesh) op =
  let a = ref a in
  let r = match near_or_moved a b op with
    | Ok () -> !a
    | Error _ ->
        let out = boolean_try !a b op true in
        let out =
          if not (is_watertight out) && is_watertight !a && is_watertight b then
            let clean = drop_dust (boolean_try (untangle !a) (untangle b) op false) in
            if clean.faces <> [] && is_watertight clean then clean else out
          else out in
        drop_unused out in
  prof_dump (); r

(* upstream boolean *)
let boolean (a : Mesh.mesh) (b : Mesh.mesh) op = boolean_in a b op

(* ---- UV soup through booleans (upstream uv.rt + csg.rt
   boolean_in/at_once/all_apart). A part's soup travels beside
   its mesh here (upstream it rides in mat.more.uv): union takes
   the tool's UVs in (uv_with, zero corners where a side had
   none); cut/intersect keep the base soup and the new corners
   look themselves up on it (Mesh.uv_soup_corners). ---- *)
let soup_nonempty = function
  | Some s -> Array.length s > 0 | None -> false

(* upstream boolean_in with soups: uv_with on union only *)
let boolean_in_uv (a, sa) (b, sb) op =
  let soup =
    if op = Union then Mesh.uv_soup_with a
                          (match sa with Some s -> s | None -> [||])
                          b
                          (match sb with Some s -> s | None -> [||])
    else sa in
  (boolean_in a b op, soup)
let boolean_uv a b op = boolean_in_uv a b op

(* upstream all_apart: boxes of up to 1024 parts, none with UVs,
   all apart (the UV clause is real now: a part with a soup is
   refused the side-by-side append, so its picture is booleaned
   in with uv_with instead of silently dropped) *)
let all_apart parts =
  let boxes = ref [] and ok = ref true and nb = ref 0 in
  List.iter (fun (p, soup) ->
    if !ok then begin
      let l, h = Mesh.bbox p in
      List.iter (fun (a, b) ->
        let pad = 1e-6 *. (1. +. len (sub h l) +. len (sub b a)) in
        if boxes_overlap l h a b pad then ok := false) !boxes;
      if !nb > 1023 || p.Mesh.faces = []
         || soup_nonempty soup
      then ok := false;
      boxes := (l, h) :: !boxes; incr nb
    end) parts;
  !ok

(* upstream union_all: balanced tree of pairwise unions;
   all-apart parts only go side by side.  Upstream reverses
   the list and pops from the end, so each round pairs the
   parts in their original order ((0,1), (2,3), ..., a lone
   last part carried over), not in reverse order. *)
let union_all_uv parts =
  match parts with
  | [] -> (Mesh.empty, None)
  | _ ->
    if List.length parts > 2 && all_apart parts then
      (Mesh.append_many (List.map fst parts), None)
    else begin
      let rec round = function
        | [] -> []
        | [a] -> [a]
        | a :: b :: rest -> boolean_in_uv a b Union :: round rest in
      let rec go = function
        | [p] -> p
        | ps -> go (round ps) in
      go parts
    end
let union_all parts =
  match parts with
  | [] -> Mesh.empty
  | _ ->
    if List.length parts > 2
       && all_apart (List.map (fun p -> (p, None)) parts) then
      Mesh.append_many parts
    else begin
      let rec round = function
        | [] -> []
        | [a] -> [a]
        | a :: b :: rest -> boolean_in a b Union :: round rest in
      let rec go = function
        | [p] -> p
        | ps -> go (round ps) in
      go parts
    end

(* upstream Step: (op, tools, script line), each tool with its
   UV soup.  Intersect may appear only for settle to run in
   order; at_once refuses it (see the wiring note at the head
   of this file). *)
type step = op * (Mesh.mesh * Mesh.uv_soup option) list * int

(* upstream at_once(m, steps): steps whose tools are apart
   done in one round per op; None if that saves nothing, the
   result is not closed, a union did not join, or a union tool
   or the base carries UVs (upstream: a batched union cannot
   take the tools' pictures in, so it refuses and settle runs
   the steps one by one through boolean_in's uv_with) *)
let at_once (m : Mesh.mesh) base_soup (steps : step list) =
  if List.length steps < 2 || not (is_watertight m)
     || List.exists (fun (op, _, _) -> op = Intersect) steps
     || List.exists (fun (op, ts, _) ->
          op = Union
          && (soup_nonempty base_soup
              || List.exists (fun (_, s) -> soup_nonempty s) ts))
          steps
  then None
  else begin
    (* each tool with its round and box; ops.(round) *)
    let tools_rev = ref [] in
    let ops_rev = ref [] and nops = ref 0 in
    List.iter (fun (op, ts, _) ->
      List.iter (fun (t, _soup) ->
        let l, h = Mesh.bbox t in
        let to_ = ref !nops in
        let i = ref !to_ in
        let stop = ref false in
        while not !stop && !i > 0 do
          decr i;
          let apart = not (List.exists (fun (r, _, a, b) ->
            r = !i
            && boxes_overlap l h a b
                 (1e-6 *. (1. +. len (sub h l) +. len (sub b a))))
            !tools_rev) in
          if List.nth !ops_rev (!nops - 1 - !i) = op then begin
            if apart then to_ := !i
          end else if not apart then stop := true
        done;
        if !to_ = !nops then begin
          ops_rev := op :: !ops_rev; incr nops
        end;
        tools_rev := (!to_, t, l, h) :: !tools_rev) ts) steps;
    let tools = ref (List.rev !tools_rev) in
    let ops = Array.of_list (List.rev !ops_rev) in
    if Array.length ops >= List.length steps then None
    else begin
      let r = ref m and failed = ref false in
      Array.iteri (fun k op ->
        if not !failed then begin
          if op = Union && shells !r <> 1 then failed := true
          else begin
            let closed = ref false in
            if List.length !r.Mesh.faces < 4096 then begin
              let all = Mesh.append_many
                (List.filter_map (fun (round, t, _, _) ->
                   if round = k then Some t else None) !tools) in
              (* with sides: a flush tool end must not be cut
                 by the planes of all the tools *)
              let o = boolean_regions !r all op false true (ref false) in
              let o = split_nonmanifold o in
              closed := is_watertight o;
              if !closed then r := o
            end;
            if not !closed then begin
              List.iter (fun (round, t, _, _) ->
                if round = k then r := boolean_in !r t op) !tools;
              closed := is_watertight !r
            end;
            if not !closed
               || (op = Union && shells !r <> 1)
            then failed := true
          end
        end) ops;
      (* only cuts can carry a soup through at_once (unions with
         UVs refused above), and a cut keeps the base soup *)
      if !failed then None else Some (!r, base_soup)
    end
  end

(* upstream lang.rt settle, with the loose-piece centre:
   at_once first, else one by one (union_all per step where
   boolean_near would not take the tools one at a time) *)
let settle_loose (m : Mesh.mesh) base_soup (steps : step list) =
  match at_once m base_soup steps with
  | Some r -> prof_dump (); (r, [])
  | None ->
    let m = ref (m, base_soup) and loose = ref None in
    (* upstream settle pieces(): when a step's line differs
       from the previous step's, a loose centre left by the
       earlier steps is told then, at the earlier line, with
       the shell count as it stands before this step; a centre
       still loose at the end is told by the caller at the
       settling statement (line 0 here) *)
    let warns = ref [] and prev_line = ref None in
    List.iter (fun (op, ts, line) ->
      (match !loose, !prev_line with
       | Some c, Some pl when line <> pl ->
           let n = shells (fst !m) in
           if n > 1 then warns := (c, pl, n) :: !warns;
           loose := None
       | _ -> ());
      prev_line := Some line;
      let ts =
        if op = Intersect then [union_all_uv ts]
        else if op = Union
                || List.length (fst !m).Mesh.faces < 4096
        then [union_all_uv ts]
        else ts in
      let nb = if op = Union then shells (fst !m) else 0 in
      List.iter (fun t ->
        m := boolean_in_uv !m t op;
        if op = Union then begin
          let n = shells (fst !m) in
          if n > nb && shells (fst t) = 1 then begin
            let lo, hi = Mesh.bbox (fst t) in
            loose := Some (lerp lo hi 0.5)
          end else if n < nb then loose := None
        end) ts) steps;
    (!m, List.rev !warns
         @ (match !loose with
            | Some c -> [(c, 0, 0)] | None -> []))

let settle (m : Mesh.mesh) base_soup (steps : step list) =
  let r = fst (settle_loose m base_soup steps) in prof_dump (); r
