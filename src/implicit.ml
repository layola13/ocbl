(* Implicit (SDF) CSG tree + multi-view silhouette fitting.
   P0-2/P0-3/P1-4..7 of the ocbl improvement list (Hark
   head-reconstruction blockers): a lazily evaluated CSG tree
   (sphere/box/capsule/ellipsoid, union/sub/smin/smax/inter)
   with BVH pruning over union leaves, marching-cubes-family
   (surface nets) export only on demand, a greedy csg_fit
   against multi-view masks (visual hull + greedy spheres +
   subtractive boxes/spheres), multiview align (yaw/pitch/
   scale coarse search + refinement), batch silhouette
   scoring with the mesh loaded once, adaptive-step
   multiview tightening (coarse-to-fine), shape-from-shading
   helpers, tangent<->camera normal conversion, MikkTSpace
   style tangents with handedness, and remesh cleanup
   (fragment filter + internal cavity shell removal).
   Pure OCaml, no new dependencies. *)

open Math

type prim =
  | Sphere of v3 * float
  | Box of v3 * v3              (* centre, half extents *)
  | Capsule of v3 * v3 * float
  | Ellipsoid of v3 * v3        (* centre, radii *)

type tree =
  | Prim of prim
  | Union of tree list
  | Inter of tree list
  | Sub of tree * tree
  | Smin of float * tree list   (* smooth union, blend k *)
  | Smax of float * tree * tree (* smooth difference *)

let prim_bbox = function
  | Sphere (c, r) -> (sub c (v3 r r r), add c (v3 r r r))
  | Box (c, h) -> (sub c h, add c h)
  | Capsule (a, b, r) ->
      (sub (vmin a b) (v3 r r r), add (vmax a b) (v3 r r r))
  | Ellipsoid (c, r) -> (sub c r, add c r)

let rec bbox = function
  | Prim p -> prim_bbox p
  | Union [] | Smin (_, []) -> (v3 0. 0. 0., v3 0. 0. 0.)
  | Union ts | Smin (_, ts) ->
      List.fold_left (fun (lo, hi) t ->
        let (l, h) = bbox t in (vmin lo l, vmax hi h))
        (bbox (List.hd ts)) (List.tl ts)
  | Inter [] -> (v3 0. 0. 0., v3 0. 0. 0.)
  | Inter ts ->
      List.fold_left (fun (lo, hi) t ->
        let (l, h) = bbox t in (vmax lo l, vmin hi h))
        (bbox (List.hd ts)) (List.tl ts)
  | Sub (a, _) | Smax (_, a, _) -> bbox a

let prim_sdf p (q : v3) =
  match p with
  | Sphere (c, r) -> len (sub q c) -. r
  | Box (c, h) ->
      Sculpt.sdf_box (c.x, c.y, c.z) (h.x, h.y, h.z)
        (q.x, q.y, q.z)
  | Capsule (a, b, r) ->
      Sculpt.sdf_capsule (a.x, a.y, a.z) (b.x, b.y, b.z) r
        (q.x, q.y, q.z)
  | Ellipsoid (c, r) ->
      Sculpt.sdf_ellipsoid (c.x, c.y, c.z) (r.x, r.y, r.z)
        (q.x, q.y, q.z)

(* Signed distance to an enclosing box bounds the signed distances
   of enclosed solids from below, including at interior samples. *)
let[@inline] bbox_lb (lo, hi) q =
  let[@inline] max (a:float) b = if a > b then a else b in
  let dx = max (lo.x -. q.x) (q.x -. hi.x) in
  let dy = max (lo.y -. q.y) (q.y -. hi.y) in
  let dz = max (lo.z -. q.z) (q.z -. hi.z) in
  let inside = max dx (max dy dz) in
  if inside <= 0. then inside
  else
    let dx = max dx 0. and dy = max dy 0. and dz = max dz 0. in
    sqrt (dx *. dx +. dy *. dy +. dz *. dz)

(* ---- BVH over the prim leaves of a union/smin ---- *)

type bvh = {
  prims : prim array;
  (* nodes: bbox, left, right/start, count (count>0 leaf) *)
  nodes : ((v3 * v3) * int * int * int) array;
  order : int array;
  boxes : (v3 * v3) array;
  bound_factor : float array;
  prim_factor : float array;
}

let bvh_build ?(ordered = false) prims =
  let n = Array.length prims in
  let order = Array.init n (fun i -> i) in
  let nodes = Array.make (2 * n + 2)
      ((zero, zero), -1, 0, 0) in
  let boxes = Array.map prim_bbox prims in
  (* For the radial ellipsoid approximation, k0/k1 >= min radius.
     Distance from an exterior point to the radial surface point is
     at most max radius * (k0-1). Scale the enclosing box bound by
     min/max radius and skip interior pruning for anisotropic leaves. *)
  let prim_factor = Array.map (function
    | Ellipsoid (_,r) -> min r.x (min r.y r.z) /. max r.x (max r.y r.z)
    | _ -> 1.) prims in
  let bound_factor = Array.make (Array.length nodes) 1. in
  let nn = ref 0 in
  let centre p =
    let (lo, hi) = prim_bbox p in mul (add lo hi) 0.5 in
  let rec build start count =
    let lo = ref (v3 1e30 1e30 1e30)
    and hi = ref (v3 (-1e30) (-1e30) (-1e30)) in
    for i = start to start + count - 1 do
      let (l, h) = boxes.(order.(i)) in
      bound_factor.(!nn) <- min bound_factor.(!nn) prim_factor.(order.(i));
      lo := vmin !lo l; hi := vmax !hi h
    done;
    let idx = !nn in incr nn;
    nodes.(idx) <- ((!lo, !hi), -1, start, count);
    if count > 8 then begin
      if not ordered then begin
        let span = sub !hi !lo in
        let axis = if span.x >= span.y && span.x >= span.z then 0
                   else if span.y >= span.z then 1 else 2 in
        let coord p =
          let c = centre p in
          [| c.x; c.y; c.z |].(axis) in
        let slice = Array.sub order start count in
        Array.sort (fun a b ->
          compare (coord prims.(a)) (coord prims.(b))) slice;
        Array.blit slice 0 order start count;
      end;
      let half = count / 2 in
      let left = build start half in
      let right = build (start + half) (count - half) in
      nodes.(idx) <- ((!lo, !hi), left, right, 0)
    end;
    idx in
  if n > 0 then ignore (build 0 n);
  { prims; nodes; order; boxes; bound_factor; prim_factor }

(* Smooth minima must visit candidates in source order: the polynomial
   blend is not associative. In either mode, later candidates can only
   decrease the accumulator, so distance >= best + k is safe to prune.
   Hard unions visit the nearer child first to prune distant nodes. *)
let bvh_fold b q k =
  let best = ref 1e30 in
  let[@inline] bound factor box =
    let d = bbox_lb box q in
    if factor = 1. then d
    else if d > 0. then d *. factor else neg_infinity in
  let[@inline] node_bound i =
    let box,_,_,_ = b.nodes.(i) in
    bound b.bound_factor.(i) box in
  let[@inline] accept d =
    if k <= 0. then (if d < !best then best := d)
    else if !best = 1e30 then best := d
    else best := Sculpt.smin k !best d in
  let rec visit node =
    let _, left, right, count = b.nodes.(node) in
    if count = 0 then begin
      let dl = node_bound left and dr = node_bound right in
      if k <= 0. && dr < dl then begin
        if dr < !best then visit right;
        if dl < !best then visit left
      end else begin
        if dl < !best +. k then visit left;
        if dr < !best +. k then visit right
      end
    end else
      for i = right to right + count - 1 do
        let j = b.order.(i) in
        match b.prims.(j) with
        | Sphere (c,r) ->
            let dx = q.x -. c.x and dy = q.y -. c.y and dz = q.z -. c.z in
            let d = sqrt (dx*.dx +. dy*.dy +. dz*.dz) -. r in
            if d < !best +. k then accept d
        | p ->
            if bound b.prim_factor.(j) b.boxes.(j) < !best +. k then
              accept (prim_sdf p q)
      done in
  if Array.length b.prims > 0 then visit 0;
  !best

let bvh_min b q = bvh_fold b q 0.

(* Flatten hard unions only. Keep every other subtree intact. *)
let rec collect_union (ps, rest) = function
  | Prim p -> (p :: ps, rest)
  | Union ts -> List.fold_left collect_union (ps, rest) ts
  | t -> (ps, t :: rest)

type compiled =
  | CPrim of prim
  | CUnionBvh of bvh
  | CUnion of compiled list
  | CInter of compiled list
  | CSub of compiled * compiled
  | CSmin of float * compiled list
  | CSminBvh of float * bvh
  | CSmax of float * compiled * compiled

let rec compile = function
  | Prim p -> CPrim p
  | Union ts ->
      let ps, rest = List.fold_left collect_union ([], []) ts in
      let cs = List.rev_map compile rest in
      (match ps with
       | [] -> CUnion cs
       | _ ->
           let leaves = CUnionBvh (bvh_build (Array.of_list ps)) in
           if cs = [] then leaves else CUnion (leaves :: cs))
  | Smin (k, ts) ->
      if k <= 0. then compile (Union ts)
      else if List.for_all (function Prim _ -> true | _ -> false) ts then
        let ps = List.map (function Prim p -> p | _ -> assert false) ts in
        CSminBvh (k, bvh_build ~ordered:true (Array.of_list ps))
      else CSmin (k, List.map compile ts)
  | Inter ts -> CInter (List.map compile ts)
  | Sub (a, b) -> CSub (compile a, compile b)
  | Smax (k, a, b) -> CSmax (k, compile a, compile b)

let rec eval_c c q =
  match c with
  | CPrim p -> prim_sdf p q
  | CUnionBvh b -> bvh_min b q
  | CUnion cs ->
      List.fold_left (fun acc c -> min acc (eval_c c q)) 1e30 cs
  | CInter cs ->
      List.fold_left (fun acc c -> max acc (eval_c c q)) (-1e30) cs
  | CSub (a, b) -> max (eval_c a q) (-. eval_c b q)
  | CSmin (k, cs) ->
      (match cs with
       | [] -> 1e30
       | c0 :: rest ->
           List.fold_left (fun acc c ->
             Sculpt.smin k acc (eval_c c q)) (eval_c c0 q) rest)
  | CSminBvh (k, b) -> bvh_fold b q k
  | CSmax (k, a, b) -> Sculpt.smax k (eval_c a q) (-. eval_c b q)

let eval t q = eval_c (compile t) q

let count_prims t =
  let rec go = function
    | Prim _ -> 1
    | Union ts | Inter ts | Smin (_, ts) ->
        List.fold_left (fun a t -> a + go t) 0 ts
    | Sub (a, b) | Smax (_, a, b) -> go a + go b in
  go t

(* export: sample the compiled tree on a grid over its bbox
   (padded) and extract the isosurface.  This is the only
   place a mesh is materialised. *)
let to_tris t ~cell =
  if cell <= 0. then invalid_arg "Implicit.to_tris: cell <= 0";
  let (lo, hi) = bbox t in
  let pad = cell *. 3. in
  let dims = Array.init 3 (fun a ->
    let span = [| hi.x -. lo.x; hi.y -. lo.y; hi.z -. lo.z |].(a) in
    int_of_float (ceil ((span +. 2. *. pad) /. cell)) + 1) in
  let total = dims.(0) * dims.(1) * dims.(2) in
  if total > 8_000_000 then
    invalid_arg (Printf.sprintf
      "Implicit.to_tris: grid %dx%dx%d too large, raise cell"
      dims.(0) dims.(1) dims.(2));
  let f = Sculpt.make ~nx:dims.(0) ~ny:dims.(1) ~nz:dims.(2)
      ~origin:(lo.x -. pad, lo.y -. pad, lo.z -. pad) ~cell in
  let c = compile t in
  Sculpt.init_sdf f (fun (x, y, z) -> eval_c c (v3 x y z));
  Sculpt.extract_mesh f

let to_mesh t ~cell =
  let tris = to_tris t ~cell in
  let n = Array.length tris / 9 in
  let verts = Array.init (n * 3) (fun i ->
    v3 tris.(i * 3) tris.(i * 3 + 1) tris.(i * 3 + 2)) in
  let faces = List.init n (fun i -> [i * 3; i * 3 + 1; i * 3 + 2]) in
  Mesh.weld { Mesh.verts; faces } (cell *. 0.01)

(* ================= multi-view masks ================= *)

type view = {
  yaw : float;        (* degrees, rotation about z *)
  pitch : float;      (* degrees, rotation about x *)
  scale : float;      (* multiplies ortho height *)
  tx : float; ty : float;  (* image-plane translation, metres *)
  mask : bool array;  (* row-major, row 0 = top *)
  w : int; h : int;
  holdout : bool;
  bright : float array option;  (* luminance 0..1, same layout *)
  light : v3 option;  (* toward light, camera frame x right,
                         y up, z toward camera *)
}

type views = {
  ortho_h : float;    (* metres covered by image height *)
  center : v3;
  albedo : float;
  list : view list;
}

(* camera frame: front view (yaw=pitch=0) looks along +y at a
   subject facing -y; image x = world x, image up = world z.
   yaw rotates the subject about z, pitch about x. *)
let project ~yaw ~pitch q =
  let a = -. yaw *. pi /. 180. and b = pitch *. pi /. 180. in
  let (ca, sa) = (cos a, sin a) and (cb, sb) = (cos b, sin b) in
  let x1 = ca *. q.x -. sa *. q.y in
  let y1 = sa *. q.x +. ca *. q.y in
  let y2 = cb *. y1 -. sb *. q.z in
  let z2 = sb *. y1 +. cb *. q.z in
  (x1, z2, y2)  (* image x, image up, depth *)

let pixel_of views v (ix, iy) =
  let oh = views.ortho_h *. v.scale in
  let px = (ix +. v.tx) /. oh *. float_of_int v.h
           +. float_of_int v.w *. 0.5 in
  let py = float_of_int v.h *. 0.5
           -. (iy +. v.ty) /. oh *. float_of_int v.h in
  (px, py)

external mv_raster_soup :
  float array -> float array -> bytes -> unit
  = "caml_mv_raster_soup"
external mv_raster_indexed :
  float array -> float array -> int array -> int array ->
  float array -> bytes -> float array -> float array -> unit
  = "caml_mv_raster_indexed_bc" "caml_mv_raster_indexed"
external mv_splat :
  float array -> float array -> float -> bytes -> unit
  = "caml_mv_splat"
external mv_normals :
  float array -> int array -> int array -> float array -> unit
  = "caml_mv_normals"

let cam_params views v =
  let a = -. v.yaw *. pi /. 180. and b = v.pitch *. pi /. 180. in
  [| views.center.x; views.center.y; views.center.z;
     cos a; sin a; cos b; sin b;
     views.ortho_h *. v.scale; v.tx; v.ty;
     float_of_int v.w; float_of_int v.h |]

(* rasterise triangle soup silhouette into a bool mask (C) *)
let silhouette views v tris =
  let mask = Bytes.make (v.w * v.h) '\000' in
  mv_raster_soup tris (cam_params views v) mask;
  Array.init (v.w * v.h) (fun i -> Bytes.get mask i <> '\000')

let iou a b =
  let inter = ref 0 and union = ref 0 in
  for i = 0 to Array.length a - 1 do
    if a.(i) && b.(i) then incr inter;
    if a.(i) || b.(i) then incr union
  done;
  if !union = 0 then 1. else float_of_int !inter /. float_of_int !union

(* mean IoU over train / holdout views; tris loaded once by
   the caller, candidates are camera offsets *)
let score_tris views tris ?(dyaw = 0.) ?(dpitch = 0.)
    ?(dscale = 1.) ?(dtx = 0.) ?(dty = 0.) ?(train_only = false) () =
  let train = ref 0. and ntr = ref 0
  and hold = ref 0. and nho = ref 0 in
  List.iter (fun v ->
    if train_only && v.holdout then () else
    let v = { v with yaw = v.yaw +. dyaw; pitch = v.pitch +. dpitch;
                      scale = v.scale *. dscale;
                      tx = v.tx +. dtx; ty = v.ty +. dty } in
    let s = iou (silhouette views v tris) v.mask in
    if v.holdout then begin hold := !hold +. s; incr nho end
    else begin train := !train +. s; incr ntr end) views.list;
  ((if !ntr = 0 then 0. else !train /. float_of_int !ntr),
   (if !nho = 0 then 0. else !hold /. float_of_int !nho))

(* P0-3 batch scoring: one mesh, many candidate cameras *)
let batch_score views tris cands =
  List.map (fun (dyaw, dpitch, dscale, dtx, dty) ->
    score_tris views tris ~dyaw ~dpitch ~dscale ~dtx ~dty ())
    cands

(* P0-3 align: coarse grid over yaw/pitch/scale (translation
   included at the refine stage), then coordinate-descent
   refinement with halving steps.  Returns the best offset
   and its train IoU. *)
let align views_full tris_full =
  (* coarse search: splat strided triangle corners as points
     on half-res masks (dense-mesh silhouette survives), final
     score on the full mesh *)
  let ntri = Array.length tris_full / 9 in
  let stride = max 1 (ntri / 20000) in
  let npts = ((ntri + stride - 1) / stride) * 3 in
  let pts = Array.make (npts * 3) 0. in
  for i = 0 to npts / 3 - 1 do
    Array.blit tris_full (i * stride * 9) pts (i * 9) 9
  done;
  let views =
    { views_full with list = List.map (fun v ->
        if v.w < 64 || v.h < 64 then v
        else begin
          let w = v.w / 2 and h = v.h / 2 in
          let mask = Array.make (w * h) false in
          for y = 0 to h - 1 do
            for x = 0 to w - 1 do
              mask.(y * w + x) <-
                v.mask.((2*y) * v.w + 2*x)
                || v.mask.((2*y) * v.w + 2*x + 1)
                || v.mask.((2*y+1) * v.w + 2*x)
                || v.mask.((2*y+1) * v.w + 2*x + 1)
            done
          done;
          { v with w; h; mask; bright = None }
        end) views_full.list } in
  let score_pts dyaw dpitch dscale dtx dty =
    let train = ref 0. and ntr = ref 0 in
    List.iter (fun v ->
      if not v.holdout then begin
        let v = { v with yaw = v.yaw +. dyaw;
                          pitch = v.pitch +. dpitch;
                          scale = v.scale *. dscale;
                          tx = v.tx +. dtx; ty = v.ty +. dty } in
        let mask = Bytes.make (v.w * v.h) '\000' in
        mv_splat pts (cam_params views v) 1. mask;
        let got = Array.init (v.w * v.h)
            (fun i -> Bytes.get mask i <> '\000') in
        train := !train +. iou got v.mask; incr ntr
      end) views.list;
    if !ntr = 0 then 0. else !train /. float_of_int !ntr in
  let best = ref (0., 0., 1., 0., 0.) and best_s = ref (-1.) in
  let try_cand (dyaw, dpitch, dscale, dtx, dty) =
    let s = score_pts dyaw dpitch dscale dtx dty in
    if s > !best_s then begin
      best_s := s; best := (dyaw, dpitch, dscale, dtx, dty)
    end;
    s in
  List.iter (fun dyaw ->
    List.iter (fun dpitch ->
      List.iter (fun dscale ->
        ignore (try_cand (dyaw, dpitch, dscale, 0., 0.)))
        [0.9; 0.95; 1.; 1.05; 1.1])
      [-10.; -5.; 0.; 5.; 10.])
    [-15.; -10.; -5.; 0.; 5.; 10.; 15.];
  let steps = ref (2.5, 2.5, 0.025, 0.01, 0.01) in
  for _round = 1 to 8 do
    let (sy, sp, ss, stx, sty) = !steps in
    let (cy, cp, cs, ctx, cty) = !best in
    let improved = ref false in
    let cand c =
      let before = !best_s in
      ignore (try_cand c);
      if !best_s > before then improved := true in
    cand (cy +. sy, cp, cs, ctx, cty);
    cand (cy -. sy, cp, cs, ctx, cty);
    cand (cy, cp +. sp, cs, ctx, cty);
    cand (cy, cp -. sp, cs, ctx, cty);
    cand (cy, cp, cs *. (1. +. ss), ctx, cty);
    cand (cy, cp, cs *. (1. -. ss), ctx, cty);
    cand (cy, cp, cs, ctx +. stx, cty);
    cand (cy, cp, cs, ctx -. stx, cty);
    cand (cy, cp, cs, ctx, cty +. sty);
    cand (cy, cp, cs, ctx, cty -. sty);
    if not !improved then
      steps := (sy *. 0.5, sp *. 0.5, ss *. 0.5,
                stx *. 0.5, sty *. 0.5)
  done;
  let (dyaw, dpitch, dscale, dtx, dty) = !best in
  let (full_s, _) = score_tris views_full tris_full ~dyaw ~dpitch
      ~dscale ~dtx ~dty () in
  (* never report an alignment worse than identity *)
  let (id_s, _) = score_tris views_full tris_full () in
  if full_s >= id_s then (!best, full_s)
  else ((0., 0., 1., 0., 0.), id_s)

(* ---- views.json loading ----
   {"ortho_h":0.44,"center":[0,0,0],"views":[
     {"yaw":0,"pitch":0,"scale":1,"tx":0,"ty":0,
      "mask":"m0.pgm","holdout":false}, ...]}
   Masks: PGM (P2/P5) or PPM (P3/P6), luminance > 45 is
   foreground (Hark's threshold), paths relative to the
   json file.  A mask may also be inline: "rows":["##.","..."] *)

let read_file path =
  let ic = open_in_bin path in
  let n = in_channel_length ic in
  let s = Bytes.create n in
  really_input ic s 0 n;
  close_in ic;
  Bytes.to_string s

let find_num_after s key default =
  let pat = "\"" ^ key ^ "\"" in
  let lp = String.length pat and ls = String.length s in
  let rec search i =
    if i + lp > ls then None
    else if String.sub s i lp = pat then Some (i + lp)
    else search (i + 1) in
  match search 0 with
  | None -> default
  | Some i ->
      let j = ref i in
      while !j < ls && (s.[!j] = ' ' || s.[!j] = ':' || s.[!j] = '\t'
                        || s.[!j] = '\n' || s.[!j] = '\r') do incr j done;
      let k = ref !j in
      while !k < ls && (match s.[!k] with
        | '0'..'9' | '-' | '+' | '.' | 'e' | 'E' -> true
        | _ -> false) do incr k done;
      if !k = !j then default
      else (try float_of_string (String.sub s !j (!k - !j))
            with _ -> default)

let find_str_after s key =
  let pat = "\"" ^ key ^ "\"" in
  let lp = String.length pat and ls = String.length s in
  let rec search i =
    if i + lp > ls then None
    else if String.sub s i lp = pat then Some (i + lp)
    else search (i + 1) in
  match search 0 with
  | None -> None
  | Some i ->
      let j = ref i in
      while !j < ls && s.[!j] <> '"' do incr j done;
      if !j >= ls then None
      else begin
        incr j;
        let k = ref !j in
        while !k < ls && s.[!k] <> '"' do incr k done;
        Some (String.sub s !j (!k - !j))
      end

let load_pnm_lum path =
  let data = read_file path in
  let ls = String.length data in
  if ls < 2 || data.[0] <> 'P' then
    invalid_arg ("Implicit: mask not PNM: " ^ path);
  let kind = data.[1] in
  let pos = ref 2 in
  let next_int () =
    let rec skip () =
      if !pos < ls then
        match data.[!pos] with
        | ' ' | '\t' | '\n' | '\r' -> incr pos; skip ()
        | '#' -> while !pos < ls && data.[!pos] <> '\n' do incr pos done;
                 skip ()
        | _ -> () in
    skip ();
    let start = !pos in
    while !pos < ls && data.[!pos] >= '0' && data.[!pos] <= '9' do
      incr pos
    done;
    int_of_string (String.sub data start (!pos - start)) in
  let w = next_int () and h = next_int () in
  let maxv = next_int () in
  let chans = if kind = '3' || kind = '6' then 3 else 1 in
  let mask = Array.make (w * h) false in
  let lum_arr = Array.make (w * h) 0. in
  if kind = '5' || kind = '6' then begin
    incr pos; (* single whitespace after maxval *)
    let bytes_per = if maxv > 255 then 2 else 1 in
    for i = 0 to w * h - 1 do
      let o = !pos + i * chans * bytes_per in
      let sample o =
        if bytes_per = 2
        then Char.code data.[o] * 256 + Char.code data.[o + 1]
        else Char.code data.[o] in
      let lum =
        if chans = 1 then sample o
        else (sample o + sample (o + bytes_per)
              + sample (o + 2 * bytes_per)) / 3 in
      lum_arr.(i) <- float_of_int lum /. float_of_int (max 1 maxv);
      mask.(i) <- lum * 255 / max 1 maxv > 45
    done
  end else begin
    for i = 0 to w * h - 1 do
      let lum =
        if chans = 1 then next_int ()
        else (next_int () + next_int () + next_int ()) / 3 in
      lum_arr.(i) <- float_of_int lum /. float_of_int (max 1 maxv);
      mask.(i) <- lum * 255 / max 1 maxv > 45
    done
  end;
  (w, h, mask, lum_arr)

let load_pnm path =
  let (w, h, mask, _) = load_pnm_lum path in (w, h, mask)


let vec_after text key =
  let pat = "\"" ^ key ^ "\"" in
  let lp = String.length pat and ls = String.length text in
  let rec search i =
    if i + lp > ls then None
    else if String.sub text i lp = pat then Some (i + lp)
    else search (i + 1) in
  match search 0 with
  | None -> None
  | Some i ->
      let j = ref i in
      while !j < ls && text.[!j] <> '[' do incr j done;
      if !j >= ls then None
      else begin
        let seg = String.sub text !j (min 80 (ls - !j)) in
        let nums = ref [] in
        let k = ref 0 in
        while !k < String.length seg && List.length !nums < 3 do
          (match seg.[!k] with
           | '0'..'9' | '-' ->
               let st = !k in
               while !k < String.length seg
                     && (match seg.[!k] with
                         | '0'..'9' | '-' | '+' | '.' | 'e' | 'E' -> true
                         | _ -> false) do incr k done;
               (try nums := float_of_string
                      (String.sub seg st (!k - st)) :: !nums
                with _ -> ())
           | _ -> incr k)
        done;
        match List.rev !nums with
        | [x; y; z] -> Some (v3 x y z)
        | _ -> None
      end


(* PNG luminance decode for old-format views sheets
   (pos/look/tile/roi + PNG mask); inflate ported from
   uv.ml, which compiles after this module *)
let png_byte b i = if i >= 0 && i < Bytes.length b then Char.code (Bytes.get b i) else 0
let png_bytela b i = if i >= 0 && i < Array.length b then b.(i) else 0

let png_be b i =
  let n = ref 0 in
  for k = 0 to 3 do n := !n * 256 + png_byte b (i + k) done;
  !n

let png_bits b i n =
  let v = ref 0 and k = ref n in
  while !k > 0 do
    decr k;
    let at = !i + !k in
    v := !v * 2 + (png_byte b (at / 8) lsr (at mod 8) land 1)
  done;
  i := !i + n;
  !v

let png_code lens out =
  for l = 0 to 15 do
    let cnt = ref 0 in
    Array.iter (fun x -> if x = l && l > 0 then incr cnt) lens;
    out := !cnt :: !out
  done;
  for l = 1 to 15 do
    Array.iteri (fun i x -> if x = l then out := i :: !out) lens
  done

let png_pick x i = if i >= 0 && i < Array.length x then x.(i) else 999

let png_symbol c at b i =
  let code_ = ref 0 and first = ref 0 and from = ref (at + 16) in
  let result = ref 999 in
  let l = ref at in
  while !result = 999 && !l < at + 16 do
    let n = png_pick c !l in
    if !code_ < !first + n then
      result := png_pick c (!from + !code_ - !first)
    else begin
      from := !from + n;
      first := (!first + n) * 2;
      code_ := !code_ * 2 + png_bits b i 1;
      incr l
    end
  done;
  !result

let png_lbase = [|3;4;5;6;7;8;9;10;11;13;15;17;19;23;27;31;35;43;51;59;67;83;99;115;131;163;195;227;258|]
let png_dbase = [|1;2;3;4;5;7;9;13;17;25;33;49;65;97;129;193;257;385;513;769;1025;1537;2049;3073;4097;6145;8193;12289;16385;24577|]

let png_extra i per =
  if per > 2 && i > 27 then 0 else max (min i 29 / max per 2) 1 - 1

let png_adler data =
  let a = ref 1 and b = ref 0 in
  Array.iter (fun x ->
    a := (!a + x) mod 65521;
    b := (!b + !a) mod 65521) data;
  (!b lsl 16) lor !a

(* Unpacks [size] bytes of zlib data (RFC 1950, 1951). *)
let png_inflate b size =
  let out = Bytes.make (max 1 size) '\000' in
  let out_len = ref 0 in
  let push v =
    if !out_len < size then
      Bytes.set out !out_len (Char.chr (v land 255));
    incr out_len in
  let out_arr () =
    Array.init (min !out_len size)
      (fun i -> Char.code (Bytes.get out i)) in
  let i = ref 16 in
  let more () = !out_len < size && !i / 8 <= Bytes.length b in
  while more () do
    let kind = png_bits b i 3 / 2 in
    if kind = 0 then begin
      i := (!i + 7) / 8 * 8;
      let n = png_bits b i 32 land 65535 in
      for _ = 1 to n do push (png_bits b i 8 land 255) done
    end else begin
      let nl = ref 288 and all = ref 320 in
      let lens = ref [] in
      if kind = 1 then begin
        while List.length !lens < !all do
          let k = List.length !lens in
          lens := (if k < 144 then 8 else if k < 256 then 9
                   else if k < 280 then 7 else if k < 288 then 8 else 5)
                  :: !lens
        done;
        lens := List.rev !lens
      end else begin
        nl := png_bits b i 5 + 257;
        all := png_bits b i 5 + 1 + !nl;
        let n = png_bits b i 4 + 4 in
        let order = [3;17;15;13;11;9;7;5;4;6;8;10;12;14;16;18;0;1;2] in
        (* order is the inverse permutation: lens.(j) is the field
           at position order.(j) in the stream *)
        let tmp = Array.of_list (List.map (fun k ->
          if k < n then begin
            let j = ref (!i + k * 3) in png_bits b j 3 land 7
          end else 0) order) in
        i := !i + n * 3;
        let c = ref [] in
        png_code tmp c;
        let c = Array.of_list (List.rev !c) in
        let acc = ref [] and acc_len = ref 0 in
        while !acc_len < !all do
          let s = png_symbol c 0 b i in
          let n = if s < 16 then 1
                  else if s = 16 then png_bits b i 2 + 3
                  else if s = 17 then png_bits b i 3 + 3
                  else png_bits b i 7 + 11 in
          let v = if s < 16 then s land 15
                  else if s = 16 then (match !acc with x :: _ -> x | [] -> 0)
                  else 0 in
          for _ = 1 to n do acc := v :: !acc; incr acc_len done
        done;
        lens := List.rev !acc
      end;
      let lens_a = Array.of_list !lens in
      let c = ref [] in
      png_code (Array.sub lens_a 0 (min !nl (Array.length lens_a))) c;
      let c1 = List.rev !c in
      let far = List.length c1 in
      let c2 = ref [] in
      let rest = if !all > !nl && Array.length lens_a > !nl
                 then Array.sub lens_a !nl
                        (min (!all - !nl) (Array.length lens_a - !nl))
                 else [||] in
      png_code rest c2;
      let c = Array.of_list (c1 @ List.rev !c2) in
      let stop = ref false in
      while more () && not !stop do
        let s = png_symbol c 0 b i in
        if s < 256 then push (s land 255)
        else if s = 256 || s > 285 then stop := true
        else begin
          let n = png_bytela png_lbase (s - 257) + png_bits b i (png_extra (s - 257) 4) in
          let s2 = png_symbol c far b i in
          let back = (if s2 < Array.length png_dbase then png_dbase.(s2) else 999)
                     + png_bits b i (png_extra s2 2) in
          for _ = 1 to n do
            let idx = !out_len - back in
            let v = if idx >= 0 && idx < size
                    then Char.code (Bytes.get out idx) else 0 in
            push v
          done
        end
      done
    end
  done;
  out_arr ()


let load_png_lum path =
  let data = Bytes.of_string (read_file path) in
  let byte i = png_byte data i in
  if Bytes.length data < 29 || byte 0 <> 0x89
     || Bytes.sub_string data 1 3 <> "PNG" then
    invalid_arg ("Implicit: mask not PNG/PNM: " ^ path);
  let w = png_be data 16 and h = png_be data 20 in
  let depth = byte 24 and kind = byte 25 in
  let size = depth / 8 in
  let ch = [|1;0;3;1;2;0;4|].(kind) in
  let bpp = ch * size in
  let row = w * bpp + 1 in
  let z = Buffer.create 1024 and pal = ref (-1) and i = ref 8 in
  while !i + 8 <= Bytes.length data do
    let n = png_be data !i in
    let tag = Bytes.sub_string data (!i + 4) 4 in
    i := !i + 8;
    if tag = "IDAT" then
      Buffer.add_subbytes z data !i
        (min n (Bytes.length data - !i))
    else if tag = "PLTE" then pal := !i;
    i := !i + n + 4
  done;
  let z = Bytes.of_string (Buffer.contents z) in
  let d = png_inflate z (row * h) in
  if bpp = 0 || depth <> size * 8 || size > 2 || byte 28 <> 0
     || w <= 0 || h <= 0 || Array.length d <> row * h then
    invalid_arg ("Implicit: unsupported PNG mask: " ^ path);
  (* unfilter *)
  for i = 0 to Array.length d - 1 do
    let x = i mod row in
    if x <> 0 then begin
      let left = if x > bpp then bpp else Array.length d + row in
      let f = png_bytela d (i - x) in
      let a = png_bytela d (i - left) in
      let u = png_bytela d (i - row) in
      let c = png_bytela d (i - row - left) in
      let p = abs (u - c) and q = abs (a - c)
      and s = abs (a + u - c * 2) in
      let v = if f = 0 then 0 else if f = 1 then a
              else if f = 2 then u
              else if f = 3 then (a + u) / 2
              else if p <= q && p <= s then a
              else if q <= s then u else c in
      d.(i) <- (png_bytela d i + v) land 255
    end
  done;
  let lum = Array.make (w * h) 0. in
  let maxv = if size = 2 then 65535. else 255. in
  for i = 0 to w * h - 1 do
    let at = row * (i / w) + 1 + (i mod w) * bpp in
    let chan k =
      if size = 2
      then float_of_int (png_bytela d (at + k * 2) * 256
                         + png_bytela d (at + k * 2 + 1))
      else float_of_int (png_bytela d (at + k)) in
    lum.(i) <- (if kind = 3 && !pal >= 0 then begin
        let o = !pal + png_bytela d at * 3 in
        (float_of_int (byte o) +. float_of_int (byte (o+1))
         +. float_of_int (byte (o+2))) /. 3. /. 255.
      end else if ch >= 3 then
        (chan 0 +. chan 1 +. chan 2) /. 3. /. maxv
      else chan 0 /. maxv)
  done;
  (w, h, lum)

let nums_after text key count =
  let pat = "\"" ^ key ^ "\"" in
  let lp = String.length pat and ls = String.length text in
  let rec search i =
    if i + lp > ls then None
    else if String.sub text i lp = pat then Some (i + lp)
    else search (i + 1) in
  match search 0 with
  | None -> []
  | Some i ->
      let j = ref i in
      while !j < ls && text.[!j] <> '[' do incr j done;
      if !j >= ls then []
      else begin
        let seg = String.sub text !j (min 120 (ls - !j)) in
        let nums = ref [] in
        let k = ref 0 in
        while !k < String.length seg
              && List.length !nums < count do
          (match seg.[!k] with
           | '0'..'9' | '-' ->
               let st = !k in
               while !k < String.length seg
                     && (match seg.[!k] with
                         | '0'..'9' | '-' | '+' | '.' | 'e' | 'E'
                           -> true
                         | _ -> false) do incr k done;
               (try nums := float_of_string
                      (String.sub seg st (!k - st)) :: !nums
                with _ -> ())
           | _ -> incr k)
        done;
        List.rev !nums
      end

let load_views path =
  let text = read_file path in
  let dir = Filename.dirname path in
  let ortho_h = find_num_after text "ortho_h" 0.44 in
  (* centre: first [x,y,z] after "center" *)
  let center =
    let pat = "\"center\"" in
    let lp = String.length pat and ls = String.length text in
    let rec search i =
      if i + lp > ls then None
      else if String.sub text i lp = pat then Some (i + lp)
      else search (i + 1) in
    match search 0 with
    | None -> zero
    | Some i ->
        let j = ref i in
        while !j < ls && text.[!j] <> '[' do incr j done;
        let seg = String.sub text !j (min 80 (ls - !j)) in
        let nums = ref [] in
        let k = ref 0 in
        while !k < String.length seg && List.length !nums < 3 do
          (match seg.[!k] with
           | '0'..'9' | '-' ->
               let st = !k in
               while !k < String.length seg
                     && (match seg.[!k] with
                         | '0'..'9' | '-' | '+' | '.' | 'e' | 'E' -> true
                         | _ -> false) do incr k done;
               (try nums := float_of_string
                      (String.sub seg st (!k - st)) :: !nums
                with _ -> ())
           | _ -> incr k)
        done;
        (match List.rev !nums with
         | [x; y; z] -> v3 x y z
         | _ -> zero) in
  (* split view objects: every {...} after "views" that
     contains a mask or rows key *)
  let objs = ref [] in
  let ls = String.length text in
  let depth = ref 0 and start = ref (-1) in
  for i = 0 to ls - 1 do
    match text.[i] with
    | '{' -> if !depth = 1 then start := i; incr depth
    | '}' ->
        decr depth;
        if !depth = 1 && !start >= 0 then begin
          objs := String.sub text !start (i - !start + 1) :: !objs;
          start := -1
        end
    | _ -> ()
  done;
  let png_cache = Hashtbl.create 4 in
  let load_png_cached p =
    match Hashtbl.find_opt png_cache p with
    | Some v -> v
    | None -> let v = load_png_lum p in
              Hashtbl.replace png_cache p v; v in
  let view_of obj =
    (* old format: pos/look camera instead of yaw/pitch.
       yaw is camera azimuth: front camera (0,-d,0) yaw 0,
       camera at +x yaw +90; yaw = atan2(dx,-dy),
       pitch = atan2(dz, hypot dx dy).  New-format yaw uses
       the same convention (project rotates by -yaw). *)
    let (yaw, pitch) =
      match vec_after obj "pos", vec_after obj "look" with
      | Some pos, Some look ->
          let d = sub pos look in
          let r = sqrt (d.x *. d.x +. d.y *. d.y) in
          (atan2 d.x (-. d.y) *. 180. /. pi,
           atan2 d.z r *. 180. /. pi)
      | _ -> (find_num_after obj "yaw" 0.,
              find_num_after obj "pitch" 0.) in
    let scale =
      let s0 = find_num_after obj "scale" 1. in
      let vo = find_num_after obj "ortho_h" 0. in
      if vo > 0. && ortho_h > 0. then s0 *. vo /. ortho_h
      else s0 in
    let tx = ref (find_num_after obj "tx" 0.) in
    let ty = ref (find_num_after obj "ty" 0.) in
    let scale = ref scale in
    let holdout =
      let pat = "\"holdout\"" in
      let lp = String.length pat and lo = String.length obj in
      let rec search i =
        if i + lp > lo then false
        else if String.sub obj i lp = pat then
          let rest = String.sub obj (i + lp) (min 12 (lo - i - lp)) in
          let rec has j =
            j + 4 <= String.length rest
            && (String.sub rest j 4 = "true" || has (j + 1)) in
          has 0
        else search (i + 1) in
      search 0 in
    let (w, h, mask, crop_lum) =
      match find_str_after obj "mask" with
      | Some rel ->
          let p = if Filename.is_relative rel
                  then Filename.concat dir rel else rel in
          let is_png =
            let lp = String.length p in
            lp >= 4 && String.lowercase_ascii
                         (String.sub p (lp - 4) 4) = ".png" in
          if is_png then begin
            let (iw, ih, lum) = load_png_cached p in
            (* old format: tile [cols,rows,idx1] sheet +
               roi [x,y,w,h] crop inside the tile *)
            let (tx0, ty0, tw, th) =
              match nums_after obj "tile" 3 with
              | [cols; rows; idx] ->
                  let cols = max 1 (int_of_float cols)
                  and rows = max 1 (int_of_float rows) in
                  let idx = max 1 (int_of_float idx) - 1 in
                  let tw = iw / cols and th = ih / rows in
                  ((idx mod cols) * tw, (idx / cols) * th, tw, th)
              | _ -> (0, 0, iw, ih) in
            let (rx, ry, rw, rh) =
              match nums_after obj "roi" 4 with
              | [x; y; w; h] ->
                  (int_of_float x, int_of_float y,
                   int_of_float w, int_of_float h)
              | _ -> (0, 0, tw, th) in
            let x0 = max 0 (min (iw - 1) (tx0 + rx))
            and y0 = max 0 (min (ih - 1) (ty0 + ry)) in
            let w = max 1 (min rw (iw - x0))
            and h = max 1 (min rh (ih - y0)) in
            (* roi crop: ortho_h covers the whole tile, so
               the crop covers ortho_h*rh/tile_h and its centre
               is offset from the tile centre *)
            (match nums_after obj "roi" 4 with
             | [_; _; _; _] ->
                 let vo = find_num_after obj "ortho_h" ortho_h in
                 let px_m = vo /. float_of_int th in
                 scale := !scale *. float_of_int rh
                          /. float_of_int th;
                 tx := !tx -. (float_of_int rx
                   +. float_of_int rw *. 0.5
                   -. float_of_int tw *. 0.5) *. px_m;
                 ty := !ty -. (float_of_int th *. 0.5
                   -. (float_of_int ry
                       +. float_of_int rh *. 0.5)) *. px_m
             | _ -> ());
            let mask = Array.make (w * h) false in
            let cl = Array.make (w * h) 0. in
            for yy = 0 to h - 1 do
              for xx = 0 to w - 1 do
                let v = lum.((y0 + yy) * iw + (x0 + xx)) in
                cl.(yy * w + xx) <- v;
                mask.(yy * w + xx) <- v *. 255. > 45.
              done
            done;
            (w, h, mask, Some cl)
          end else begin
            let (w, h, mask) = load_pnm p in
            (w, h, mask, None)
          end
      | None ->
          (* inline rows of #/. *)
          let rows = ref [] in
          let lo = String.length obj in
          let i = ref 0 in
          while !i < lo do
            if obj.[!i] = '"' then begin
              let j = ref (!i + 1) in
              while !j < lo && obj.[!j] <> '"' do incr j done;
              let s = String.sub obj (!i + 1) (!j - !i - 1) in
              if String.length s > 0
                 && String.for_all (fun c -> c = '#' || c = '.') s
              then rows := s :: !rows;
              i := !j + 1
            end else incr i
          done;
          let rows = List.rev !rows in
          (match rows with
           | [] -> invalid_arg "Implicit.load_views: view without mask"
           | r0 :: _ ->
               let w = String.length r0 and h = List.length rows in
               let mask = Array.make (w * h) false in
               List.iteri (fun y r ->
                 String.iteri (fun x c ->
                   if x < w then mask.(y * w + x) <- (c = '#')) r) rows;
               (w, h, mask, None)) in
    let bright =
      match crop_lum with
      | Some cl -> Some cl
      | None ->
      (match find_str_after obj "image" with
      | Some rel ->
          let p = if Filename.is_relative rel
                  then Filename.concat dir rel else rel in
          let (iw, ih, _, lum) = load_pnm_lum p in
          if iw = w && ih = h then Some lum
          else invalid_arg
            "Implicit.load_views: image size != mask size"
      | None -> None) in
    let light = vec_after obj "light" in
    { yaw; pitch; scale = !scale; tx = !tx; ty = !ty;
      mask; w; h; holdout;
      bright; light } in
  let list = List.rev_map view_of !objs in
  if list = [] then invalid_arg "Implicit.load_views: no views";
  let center =
    if center = zero then
      (match !objs with
       | _ :: _ ->
           (match vec_after text "look" with
            | Some l -> l | None -> center)
       | [] -> center)
    else center in
  { ortho_h; center;
    albedo = find_num_after text "albedo" 1.; list }

(* ================= csg_fit (P0-2) ================= *)

type visual_hull = {
  side : int;
  spacing : float;
  inside : bool array;
  occupied : int array;
}

(* Keep the original grid registration across all fitting modes. Views
   reserved for evaluation never enter the vote count, even with misses. *)
let visual_hull ?(misses=0) views ~cell =
  if not (Float.is_finite cell && cell > 0. && Float.is_finite views.ortho_h
          && views.ortho_h > 0.) then
    invalid_arg "csg_fit: cell and ortho_h must be finite and positive";
  let train = List.filter (fun v -> not v.holdout) views.list in
  if train = [] then invalid_arg "Implicit.csg_fit: no train views";
  if misses < 0 || misses >= List.length train then
    invalid_arg "csg_fit: misses must be nonnegative and smaller than train count";
  if views.ortho_h /. cell > 220. then
    invalid_arg "Implicit.csg_fit: cell too small for ortho_h";
  let half = views.ortho_h *. 0.5 in
  let n = max 8 (int_of_float (ceil (views.ortho_h /. cell))) in
  let total = n * n * n in
  let idx x y z = (z * n + y) * n + x in
  let wx x = views.center.x -. half +. (float_of_int x +. 0.5) *. cell in
  let wy y = views.center.y -. half +. (float_of_int y +. 0.5) *. cell in
  let wz z = views.center.z -. half +. (float_of_int z +. 0.5) *. cell in
  (* per-view projection coefficients, inlined in the hull
     loop: px = (ca*qx - sa*qy + tx) * k + w/2,
     py = h/2 - (sb*(sa*qx+ca*qy) + cb*qz + ty) * k *)
  let vcoef = Array.of_list (List.map (fun v ->
    let a = -. v.yaw *. pi /. 180. and b = v.pitch *. pi /. 180. in
    let k = float_of_int v.h /. (views.ortho_h *. v.scale) in
    (cos a, sin a, sin b, cos b, k,
     v.tx *. k +. float_of_int v.w *. 0.5,
     float_of_int v.h *. 0.5 -. v.ty *. k,
     v.w, v.h, v.mask)) train) in
  let nv = Array.length vcoef in
  (* visual hull *)
  let hull = Array.make total false in
  let hull_list = Array.make total 0 in
  let hull_count = ref 0 in
  for z = 0 to n - 1 do
    let qz = wz z -. views.center.z in
    for y = 0 to n - 1 do
      let qy = wy y -. views.center.y in
      for x = 0 to n - 1 do
        let qx = wx x -. views.center.x in
        let rejected = ref 0 and vi = ref 0 in
        while !rejected <= misses && !vi < nv do
          let (ca, sa, sb, cb, k, ox, oy, w, h, mask) =
            vcoef.(!vi) in
          let px = int_of_float (floor
            ((ca *. qx -. sa *. qy) *. k +. ox)) in
          let py = int_of_float (floor
            (oy -. (sb *. (sa *. qx +. ca *. qy) +. cb *. qz) *. k)) in
          if px < 0 || px >= w || py < 0 || py >= h
             || not mask.(py * w + px)
          then incr rejected;
          incr vi
        done;
        if !rejected <= misses then begin
          let i = idx x y z in
          hull.(i) <- true;
          hull_list.(!hull_count) <- i;
          incr hull_count
        end
      done
    done
  done;
  if !hull_count = 0 then invalid_arg "csg_fit: empty training hull";
  { side = n; spacing = cell; inside = hull;
    occupied = Array.sub hull_list 0 !hull_count }

(* Fit only against training occupancy. Keep the final edit order:
   a later addition can legitimately refill a previous cut. *)
let fit_hull ?(mixed=false) views vh ~max_spheres ~min_radius =
  if max_spheres <= 0 || not (Float.is_finite min_radius && min_radius > 0.)
  then invalid_arg "csg_fit: spheres and min_radius must be positive";
  let train = List.filter (fun v -> not v.holdout) views.list in
  let cell = vh.spacing and n = vh.side in
  let hull = vh.inside and hull_list = vh.occupied in
  let total = Array.length hull and hull_count = Array.length hull_list in
  let half = views.ortho_h *. 0.5 in
  let idx x y z = (z * n + y) * n + x in
  let wx x = views.center.x -. half +. (float_of_int x +. 0.5) *. cell in
  let wy y = views.center.y -. half +. (float_of_int y +. 0.5) *. cell in
  let wz z = views.center.z -. half +. (float_of_int z +. 0.5) *. cell in
  let world x y z = v3 (wx x) (wy y) (wz z) in
  (* chamfer distance to hull boundary (in cells), iterated
     over hull voxels only *)
  let dist = Array.make total 0. in
  for j = 0 to hull_count - 1 do dist.(hull_list.(j)) <- 1e6 done;
  let dmax = ref 1. in
  let chamfer_pass forward =
    let step j = if forward then j else hull_count - 1 - j in
    for jj = 0 to hull_count - 1 do
      let i = hull_list.(step jj) in
      let x = i mod n and y = (i / n) mod n and z = i / (n * n) in
      let m = ref dist.(i) in
      let nb cond j =
        if cond then m := min !m 1.
        else m := min !m (dist.(j) +. 1.) in
      nb (x = 0) (i - 1); nb (x = n - 1) (i + 1);
      nb (y = 0) (i - n); nb (y = n - 1) (i + n);
      nb (z = 0) (i - n * n); nb (z = n - 1) (i + n * n);
      dist.(i) <- !m;
      if !m > !dmax && !m < 1e5 then dmax := !m
    done in
  chamfer_pass true; chamfer_pass false; chamfer_pass true;
  (* occupancy + incremental IoU bookkeeping: no occupancy
     copies, candidate evaluation counts only the delta
     inside the candidate bbox *)
  let occ = Array.make total false in
  let inter = ref 0 and occ_count = ref 0 in
  let iou_of i o =
    let u = hull_count + o - i in
    if u = 0 then 1. else float_of_int i /. float_of_int u in
  let cur = ref (iou_of 0 0) in
  (* dynamic sets with position maps: uncovered hull voxels
     (candidate centres) and occupied voxels (subtractive
     scans), swap-remove *)
  let unc = Array.sub hull_list 0 hull_count in
  let unc_pos = Array.make total (-1) in
  for j = 0 to hull_count - 1 do unc_pos.(unc.(j)) <- j done;
  let unc_n = ref hull_count in
  let occ_list = Array.make total 0 in
  let occ_pos = Array.make total (-1) in
  let remove_from arr pos count i =
    let p = pos.(i) in
    if p >= 0 then begin
      decr count;
      let last = arr.(!count) in
      arr.(p) <- last; pos.(last) <- p; pos.(i) <- -1
    end in
  let add_to arr pos count i =
    arr.(!count) <- i; pos.(i) <- !count; incr count in
  let occ_n = ref 0 in
  let to_cell v = int_of_float (floor ((v +. half) /. cell)) in
  let sphere_ranges c r =
    (max 0 (to_cell (c.x -. r -. views.center.x)),
     min (n - 1) (to_cell (c.x +. r -. views.center.x)),
     max 0 (to_cell (c.y -. r -. views.center.y)),
     min (n - 1) (to_cell (c.y +. r -. views.center.y)),
     max 0 (to_cell (c.z -. r -. views.center.z)),
     min (n - 1) (to_cell (c.z +. r -. views.center.z))) in
  (* delta IoU of adding a sphere, bbox only *)
  let eval_add c r =
    let (x0, x1, y0, y1, z0, z1) = sphere_ranges c r in
    let di = ref 0 and do_ = ref 0 in
    let r2 = r *. r in
    for z = z0 to z1 do
      let dz = wz z -. c.z in
      for y = y0 to y1 do
        let dy = wy y -. c.y in
        let dyz = dy *. dy +. dz *. dz in
        if dyz <= r2 then
          for x = x0 to x1 do
            let dx = wx x -. c.x in
            if dx *. dx +. dyz <= r2 then begin
              let i = idx x y z in
              if not occ.(i) then begin
                incr do_;
                if hull.(i) then incr di
              end
            end
          done
      done
    done;
    iou_of (!inter + !di) (!occ_count + !do_) in
  let apply_add c r =
    let (x0, x1, y0, y1, z0, z1) = sphere_ranges c r in
    let r2 = r *. r in
    for z = z0 to z1 do
      let dz = wz z -. c.z in
      for y = y0 to y1 do
        let dy = wy y -. c.y in
        let dyz = dy *. dy +. dz *. dz in
        if dyz <= r2 then
          for x = x0 to x1 do
            let dx = wx x -. c.x in
            if dx *. dx +. dyz <= r2 then begin
              let i = idx x y z in
              if not occ.(i) then begin
                occ.(i) <- true;
                incr occ_count;
                add_to occ_list occ_pos occ_n i;
                if hull.(i) then begin
                  incr inter;
                  remove_from unc unc_pos unc_n i
                end
              end
            end
          done
      done
    done;
    cur := iou_of !inter !occ_count in
  (* Extra candidates use contiguous X spans, with the same iterator
     for scoring and replay. Capsules here are axis-aligned. *)
  let iter_extra prim visit =
    let lo,hi = prim_bbox prim in
    let a,b,r = match prim with
      | Ellipsoid (c,r) -> c,c,r
      | Capsule (a,b,r) -> a,b,v3 r r r
      | _ -> invalid_arg "expected ellipsoid or axial capsule" in
    let gap v lo hi = max 0. (max (lo -. v) (v -. hi)) in
    let first v c = max 0 (to_cell (v -. c)) in
    let last v c = min (n-1) (to_cell (v -. c)) in
    for z = first lo.z views.center.z to last hi.z views.center.z do
      let dz = gap (wz z) a.z b.z /. r.z in
      for y = first lo.y views.center.y to last hi.y views.center.y do
        let dy = gap (wy y) a.y b.y /. r.y in
        let rr = 1. -. dz*.dz -. dy*.dy in
        if rr >= 0. then begin
          let dx = r.x *. sqrt rr in
          let x0 = max 0 (int_of_float (ceil ((a.x -. dx -. views.center.x +. half) /. cell -. 0.5))) in
          let x1 = min (n-1) (int_of_float (floor ((b.x +. dx -. views.center.x +. half) /. cell -. 0.5))) in
          for x = x0 to x1 do
            let i = idx x y z in
            if not occ.(i) then visit i
          done
        end
      done
    done in
  let extra_score prim =
    let di = ref 0 and count = ref 0 in
    iter_extra prim (fun i -> incr count; if hull.(i) then incr di);
    (* A large low-precision first primitive can engulf the entire face
       and make a greedy search irrecoverable. Reject mostly extraneous
       proposals before comparing their IoU gain. *)
    if !di * 4 < !count * 3 then 0.
    else iou_of (!inter + !di) (!occ_count + !count) in
  let apply_extra prim =
    iter_extra prim (fun i ->
      occ.(i) <- true;
      incr occ_count;
      add_to occ_list occ_pos occ_n i;
      if hull.(i) then begin
        incr inter;
        remove_from unc unc_pos unc_n i
      end);
    cur := iou_of !inter !occ_count in
  let n_ell = ref 0 and n_cap = ref 0 in
  let eval_sub_sphere c r =
    let (x0, x1, y0, y1, z0, z1) = sphere_ranges c r in
    let di = ref 0 and do_ = ref 0 in
    let r2 = r *. r in
    for z = z0 to z1 do
      let dz = wz z -. c.z in
      for y = y0 to y1 do
        let dy = wy y -. c.y in
        let dyz = dy *. dy +. dz *. dz in
        if dyz <= r2 then
          for x = x0 to x1 do
            let dx = wx x -. c.x in
            if dx *. dx +. dyz <= r2 then begin
              let i = idx x y z in
              if occ.(i) then begin
                incr do_;
                if hull.(i) then incr di
              end
            end
          done
      done
    done;
    iou_of (!inter - !di) (!occ_count - !do_) in
  let apply_sub_voxel i =
    if occ.(i) then begin
      occ.(i) <- false;
      decr occ_count;
      remove_from occ_list occ_pos occ_n i;
      if hull.(i) then begin
        decr inter;
        add_to unc unc_pos unc_n i
      end
    end in
  let apply_sub_sphere c r =
    let (x0, x1, y0, y1, z0, z1) = sphere_ranges c r in
    let r2 = r *. r in
    for z = z0 to z1 do
      let dz = wz z -. c.z in
      for y = y0 to y1 do
        let dy = wy y -. c.y in
        let dyz = dy *. dy +. dz *. dz in
        if dyz <= r2 then
          for x = x0 to x1 do
            let dx = wx x -. c.x in
            if dx *. dx +. dyz <= r2 then
              apply_sub_voxel (idx x y z)
          done
      done
    done;
    cur := iou_of !inter !occ_count in
  let pending = ref [] and cuts = ref 0 and result = ref (Union []) in
  let flush () =
    if !pending <> [] then begin
      result := (match !result with
        | Union [] -> Union (List.rev !pending)
        | prev -> Union (prev :: List.rev !pending));
      pending := []
    end in
  let cut p = flush (); result := Sub (!result, Prim p); incr cuts in
  (* deterministic LCG for candidate sampling *)
  let rng = ref 0x2545F491 in
  let rand () =
    rng := (!rng * 1103515245 + 12345) land 0x7fffffff;
    float_of_int !rng /. 2147483648. in
  let added = ref 0 and stall = ref 0 in
  while !added < max_spheres && !stall < 8 && !unc_n > 0 do
    (* sample uncovered centres weighted by dist^2
       (rejection against dmax), keep the best few *)
    let cands = ref [] in
    let tries = ref 0 in
    let want = 20 + 60 * !stall in
    while List.length !cands < want && !tries < want * 20 do
      incr tries;
      (* centres from uncovered voxels, plus occupied hull
         voxels near the shell (their spheres reach into the
         uncovered shell with less excess) *)
      let i = unc.(int_of_float (rand () *. float_of_int !unc_n)
                   mod !unc_n) in
      if hull.(i) then begin
        let w = dist.(i) /. !dmax in
        if rand () < w *. w || !tries > want * 15 then
          cands := i :: !cands
      end
    done;
    let best_gain = ref 0. and best_op = ref None in
    let consider op score =
      if score -. !cur > !best_gain then begin
        best_gain := score -. !cur;
        best_op := Some op
      end in
    let sphere c r = consider (Sphere (c,r)) (eval_add c r) in
    let extra p = consider p (extra_score p) in
    let propose c r =
      extra (Ellipsoid (c,r));
      let ax,rx,ry,rz =
        if r.x >= r.y && r.x >= r.z then v3 1. 0. 0.,r.x,r.y,r.z
        else if r.y >= r.z then v3 0. 1. 0.,r.y,r.x,r.z
        else v3 0. 0. 1.,r.z,r.x,r.y in
      let rad = max min_radius (sqrt (ry *. rz)) in
      if rx > rad +. cell then begin
        let delta = mul ax (rx -. rad) in
        extra (Capsule (sub c delta, add c delta, rad))
      end in
    if mixed && !added = 0 then begin
      (* The first fit can span the whole hull. A centred proposal also
         covers the case where the object is already a single primitive. *)
      let lo = ref (v3 infinity infinity infinity)
      and hi = ref (v3 neg_infinity neg_infinity neg_infinity) in
      Array.iter (fun i ->
        let p = world (i mod n) ((i/n) mod n) (i/(n*n)) in
        lo := vmin !lo p; hi := vmax !hi p) hull_list;
      let c = mul (add !lo !hi) 0.5 in
      let r = mul (add (sub !hi !lo) (v3 cell cell cell)) 0.5 in
      let radius = max min_radius (min r.x (min r.y r.z)) in
      if eval_add c radius >= 0.75 then sphere c radius;
      propose c (vmax r (v3 min_radius min_radius min_radius))
    end;
    List.iteri (fun rank i ->
      let x = i mod n and y = (i / n) mod n and z = i / (n * n) in
      let c = world x y z in
      let d = dist.(i) *. cell in
      List.iter (fun f -> sphere c (max min_radius (d *. f)))
        [0.7; 0.9; 1.0; 1.2];
      if mixed && rank < 6 then begin
        (* Axial runs through an uncovered voxel give local aspect ratios.
           Bound the run length to avoid reaching unrelated anatomy. *)
        let limit = max 3 (int_of_float (3. *. dist.(i))) in
        let extent coord stride =
          let run dir bound =
            let count = ref 0 in
            while !count < min bound limit &&
                  hull.(i + (!count+1)*stride*dir) do incr count done;
            float !count in
          let l = run (-1) coord and h = run 1 (n-1-coord) in
          ((h -. l) *. cell *. 0.5, max min_radius ((l+.h+.1.) *. cell *. 0.5)) in
        let dx,rx = extent x 1 and dy,ry = extent y n and dz,rz = extent z (n*n) in
        propose (add c (v3 dx dy dz)) (v3 rx ry rz)
      end) !cands;
    match !best_op with
    | None -> incr stall
    | Some p ->
        (match p with
         | Sphere (c,r) -> apply_add c r
         | Ellipsoid _ -> incr n_ell; apply_extra p
         | Capsule _ -> incr n_cap; apply_extra p
         | Box _ -> assert false);
        pending := Prim p :: !pending;
        incr added; stall := 0;
        (* every 10: try subtracting a box over the excess
           bbox (scanned from the occupied set, not the grid) *)
        if !added mod 10 = 0 then begin
          let lo = ref (v3 1e30 1e30 1e30)
          and hi = ref (v3 (-1e30) (-1e30) (-1e30))
          and cnt = ref 0 in
          for j = 0 to !occ_n - 1 do
            let i = occ_list.(j) in
            if not hull.(i) then begin
              let q = world (i mod n) ((i / n) mod n) (i / (n * n)) in
              lo := vmin !lo q; hi := vmax !hi q; incr cnt
            end
          done;
          if !cnt > 0 then begin
            let centre = mul (add !lo !hi) 0.5 in
            let hext = mul (sub !hi !lo) 0.5 in
            let di = ref 0 and do_ = ref 0 in
            let victims = ref [] in
            for j = 0 to !occ_n - 1 do
              let i = occ_list.(j) in
              let q = world (i mod n) ((i / n) mod n) (i / (n * n)) in
              if abs_float (q.x -. centre.x) <= hext.x
                 && abs_float (q.y -. centre.y) <= hext.y
                 && abs_float (q.z -. centre.z) <= hext.z then begin
                incr do_;
                if hull.(i) then incr di;
                victims := i :: !victims
              end
            done;
            if iou_of (!inter - !di) (!occ_count - !do_) >= !cur
            then begin
              List.iter apply_sub_voxel !victims;
              cut (Box (centre, hext));
              cur := iou_of !inter !occ_count
            end
          end
        end
  done;
  (* fine subtractive spheres over excess, a few rounds:
     sample an excess voxel from the occupied set *)
  for _round = 1 to 8 do
    let found = ref (-1) and tries = ref 0 in
    while !found < 0 && !tries < 200 && !occ_n > 0 do
      incr tries;
      let i = occ_list.(int_of_float (rand () *. float_of_int !occ_n)
                        mod !occ_n) in
      if not hull.(i) then found := i
    done;
    if !found >= 0 then begin
      let i = !found in
      let c = world (i mod n) ((i / n) mod n) (i / (n * n)) in
      let r = max min_radius (cell *. 2.) in
      if eval_sub_sphere c r >= !cur then begin
        apply_sub_sphere c r;
        cut (Sphere (c, r))
      end
    end
  done;
  flush ();
  let tree = !result in
  (* silhouette IoU of the voxel occupancy (occupied set
     only), train/holdout *)
  let score v =
    let rendered = Array.make (v.w * v.h) false in
    let oh = views.ortho_h *. v.scale in
    let rad = max 1 (int_of_float (ceil
      (cell /. oh *. float_of_int v.h *. 0.5))) in
    for j = 0 to !occ_n - 1 do
      let i = occ_list.(j) in
      let q = world (i mod n) ((i / n) mod n) (i / (n * n)) in
      let (ix, iy, _) = project ~yaw:v.yaw ~pitch:v.pitch
          (sub q views.center) in
      let (px, py) = pixel_of views v (ix, iy) in
      let cx = int_of_float px and cy = int_of_float py in
      for dy = -rad to rad do
        for dx = -rad to rad do
          let (xx, yy) = (cx + dx, cy + dy) in
          if xx >= 0 && xx < v.w && yy >= 0 && yy < v.h
          then rendered.(yy * v.w + xx) <- true
        done
      done
    done;
    iou rendered v.mask in
  let mean vs =
    if vs = [] then 0.
    else List.fold_left (fun a v -> a +. score v) 0. vs
         /. float_of_int (List.length vs) in
  let tr = mean train in
  let ho = mean (List.filter (fun v -> v.holdout) views.list) in
  let kinds =
    if mixed then Printf.sprintf "%d spheres, %d ellipsoids, %d capsules"
      (!added - !n_ell - !n_cap) !n_ell !n_cap
    else Printf.sprintf "%d spheres" !added in
  (tree, occ, Printf.sprintf
     "csg_fit: %s, %d subtractive, hull %d voxels, \
      voxel IoU %.4f, voxel silhouette train %.4f holdout %.4f"
     kinds !cuts hull_count !cur tr ho)

let csg_fit views ~cell ~max_spheres ~min_radius =
  let tree, _, report =
    fit_hull views (visual_hull views ~cell) ~max_spheres ~min_radius in
  (tree, report)

(* Put occupancy on the same cell centres as the silhouette votes.
   The positive collar closes the base where a bust meets the image edge.
   A hybrid retains the fitted indicator away from disagreement voxels. *)
let hull_field ?base ?(residual=1.) views vh ~smooth =
  if smooth < 0 || smooth > 32 then invalid_arg "csg_fit: smooth must be 0..32";
  if not (residual >= 0. && residual <= 1.) then
    invalid_arg "csg_fit: residual must be in [0,1]";
  let cell = vh.spacing and n = vh.side and pad = 2 in
  let m = n + 2 * pad in
  let origin v = v -. views.ortho_h *. 0.5 +. (0.5 -. float pad) *. cell in
  let c = views.center in
  let f = Sculpt.make ~nx:m ~ny:m ~nz:m ~cell
      ~origin:(origin c.x, origin c.y, origin c.z) in
  let d = f.d in
  Array.fill d 0 (Array.length d) 1.;
  let sign yes = if yes then -1. else 1. in
  for z = 0 to n-1 do
    for y = 0 to n-1 do
      let start = Sculpt.index f pad (y+pad) (z+pad) in
      for x = 0 to n-1 do
        let i = (z*n+y)*n+x in
        let target = sign vh.inside.(i) in
        d.(start+x) <- (match base with
          | None -> target
          | Some occ ->
              let a = sign occ.(i) in
              a +. residual *. (target -. a))
      done
    done
  done;
  (* Separable binomial blur. A rolling sample keeps this in-place. *)
  let line start stride =
    let prev = ref d.(start) in
    for j = 1 to m-2 do
      let i = start + j * stride in
      let v = d.(i) in
      d.(i) <- (!prev +. 2. *. v +. d.(i+stride)) *. 0.25;
      prev := v
    done in
  for _round = 1 to smooth do
    for a = 1 to m-2 do
      for b = 1 to m-2 do
        line ((a*m+b)*m) 1;
        line (a*m*m+b) m;
        line (a*m+b) (m*m)
      done
    done
  done;
  f

(* Surface nets emits four faces around an edge for a checkerboard
   plaquette. Erode only its weaker negative sample. One-way changes
   terminate and never create a bridge between disjoint solids. *)
let resolve_diagonals (f : Sculpt.field) =
  let d = f.d and m = f.nx in
  let changed = ref 0 in
  let face i a b =
    let u = i+a and v = i+b and w = i+a+b in
    if (d.(i) < 0.) <> (d.(u) < 0.) &&
       (d.(i) < 0.) = (d.(w) < 0.) && (d.(u) < 0.) = (d.(v) < 0.) then begin
      let p, q = if d.(i) < 0. then i,w else u,v in
      let j = if d.(p) > d.(q) then p else q in
      d.(j) <- -. d.(j);
      incr changed
    end in
  let rec pass () =
    let old = !changed in
    for z = 1 to m-2 do
      for y = 1 to m-2 do
        for x = 1 to m-2 do
          let i = (z*m+y)*m+x in
          face i 1 m; face i 1 (m*m); face i m (m*m)
        done
      done
    done;
    if !changed <> old then pass () in
  pass (); !changed

(* Convert the smoothed indicator to distances in metres for subsequent
   sculpt/carve operations. Seed at sub-cell zero crossings and extend
   distances with upwind sweeps of the discrete Eikonal equation. *)
let redistance (f : Sculpt.field) =
  let d = f.d and m = f.nx in
  let mm = m*m in
  let dist = Array.make (Array.length d) 1e6 in
  let edge i j =
    let a = d.(i) and b = d.(j) in
    if (a < 0.) <> (b < 0.) then begin
      let t = max 0.04 (min 0.96 (a /. (a -. b))) in
      dist.(i) <- min dist.(i) t;
      dist.(j) <- min dist.(j) (1. -. t)
    end in
  for z = 0 to m-2 do
    for y = 0 to m-2 do
      for x = 0 to m-2 do
        let i = z*mm+y*m+x in
        edge i (i+1); edge i (i+m); edge i (i+mm)
      done
    done
  done;
  let update i a b c =
    let a,b = min a b, max a b in
    let b,c = min b c, max b c in
    let a,b = min a b, max a b in
    if a < dist.(i) then begin
      let ab = b -. a in
      let t = if ab >= 1. then a +. 1.
        else (a +. b +. sqrt (2. -. ab *. ab)) *. 0.5 in
      let t = if t <= c then t else
        let ac = c -. a and bc = c -. b in
        (a +. b +. c +. sqrt (max 0. (3. -. ab*.ab -. ac*.ac -. bc*.bc))) /. 3. in
      dist.(i) <- min dist.(i) t
    end in
  let last = Array.length d - 1 in
  for pass = 0 to 3 do
    for j = 0 to last do
      let i = if pass mod 2 = 0 then j else last-j in
      if dist.(i) >= 1. then begin
        let x = i mod m and y = (i/m) mod m in
        let near k lo hi =
          min (if lo then 1e6 else dist.(i-k))
              (if hi then 1e6 else dist.(i+k)) in
        update i (near 1 (x=0) (x=m-1)) (near m (y=0) (y=m-1))
          (near mm (i<mm) (i>last-mm))
      end
    done
  done;
  Array.iteri (fun i v ->
    d.(i) <- (if v < 0. then -.f.cell else f.cell) *. dist.(i)) d

(* Optional for single-piece clay jobs. Keep separate pieces by default. *)
let keep_largest (f : Sculpt.field) =
  let m = f.nx and d = f.d in
  let labels = Array.make (Array.length d) 0 in
  let q = Queue.create () in
  let label = ref 0 and winner = ref 0 and largest = ref 0 in
  let enqueue j =
    if d.(j) < 0. && labels.(j) = 0 then begin
      labels.(j) <- !label;
      Queue.add j q
    end in
  Array.iteri (fun i v ->
    if v < 0. && labels.(i) = 0 then begin
      incr label;
      enqueue i;
      let count = ref 0 in
      while not (Queue.is_empty q) do
        let j = Queue.take q in
        incr count;
        (* hull_field guarantees a positive border on the six sides *)
        enqueue (j-1); enqueue (j+1); enqueue (j-m); enqueue (j+m);
        enqueue (j-m*m); enqueue (j+m*m)
      done;
      if !count > !largest then (largest := !count; winner := !label)
    end) d;
  Array.iteri (fun i l -> if l <> 0 && l <> !winner then d.(i) <- 1.) labels;
  (* Interior air pockets are separate closed shells even when the
     occupied volume is connected. Flood the exterior using the same
     label buffer, and fill only unreachable background samples. *)
  let air j =
    if d.(j) >= 0. && labels.(j) <> -1 then begin
      labels.(j) <- -1; Queue.add j q
    end in
  air 0;
  while not (Queue.is_empty q) do
    let j = Queue.take q in
    let x = j mod m and y = j/m mod m and z = j/(m*m) in
    if x > 0 then air (j-1);
    if x < m-1 then air (j+1);
    if y > 0 then air (j-m);
    if y < m-1 then air (j+m);
    if z > 0 then air (j-m*m);
    if z < m-1 then air (j+m*m)
  done;
  Array.iteri (fun i l -> if l <> -1 && d.(i) >= 0. then d.(i) <- -1.) labels;
  max 0 (!label - 1)

let finish_hull ?(largest=false) f =
  let fixed = resolve_diagonals f in
  if largest then ignore (keep_largest f);
  if not (Array.exists (fun v -> v < 0.) f.Sculpt.d) then
    invalid_arg "csg_fit: empty surface after smoothing, reduce smooth";
  redistance f;
  fixed

(* ================= multiview tighten (P1-5) ================= *)

(* Move vertices along their normals toward silhouette
   agreement: a vertex projecting outside every train mask
   that sees it pulls in; a boundary vertex (normal nearly
   perpendicular to view dir) projecting inside pushes out.
   Step halving on rejection, displacement smoothing
   coarse-to-fine.  Accepts only mean-IoU improvements. *)

(* camera-frame light (x right, y up, z toward camera) to
   world: rows of the project rotation *)
let light_world v =
  match v.light with
  | None -> None
  | Some l ->
      let a = -. v.yaw *. pi /. 180. and b = v.pitch *. pi /. 180. in
      let (ca, sa) = (cos a, sin a) and (cb, sb) = (cos b, sin b) in
      (* camera depth axis points away from camera: -z_cam *)
      Some (norm (add (add (mul (v3 ca (-. sa) 0.) l.x)
                           (mul (v3 (sb *. sa) (sb *. ca) cb) l.y))
                      (mul (v3 (cb *. sa) (cb *. ca) (-. sb))
                         (-. l.z))))

let has_shading views =
  List.exists (fun v -> v.bright <> None && v.light <> None)
    views.list

(* mean squared brightness residual over mesh vertices
   projecting inside train masks: (b - albedo*max(0,n.l))^2 *)
let shading_rmse views (m : Mesh.mesh) =
  (* visible surface only: z-buffer raster with interpolated
     normals; nan (loudly invalid) when no view has both a
     brightness channel and a light, or brightness is flat *)
  let nv = Array.length m.Mesh.verts in
  let verts = Array.make (nv * 3) 0. in
  Array.iteri (fun i q ->
    verts.(i*3) <- q.x; verts.(i*3+1) <- q.y;
    verts.(i*3+2) <- q.z) m.Mesh.verts;
  let fidx = ref [] and foff = ref [0] and nc = ref 0 in
  List.iter (fun f ->
    List.iter (fun i -> fidx := i :: !fidx; incr nc) f;
    foff := !nc :: !foff) m.Mesh.faces;
  let fidx = Array.of_list (List.rev !fidx) in
  let foff = Array.of_list (List.rev !foff) in
  let normals = Array.make (nv * 3) 0. in
  mv_normals verts fidx foff normals;
  let acc = ref 0. and cnt = ref 0 in
  let bsum = ref 0. and bsq = ref 0. in
  List.iter (fun v ->
    match v.bright, light_world v with
    | Some bright, Some lw when not v.holdout ->
        let mask = Bytes.make (v.w * v.h) '\000' in
        let depth = Array.make (v.w * v.h) 1e30 in
        let nrm = Array.make (v.w * v.h * 3) 0. in
        mv_raster_indexed verts normals fidx foff
          (cam_params views v) mask depth nrm;
        for i = 0 to v.w * v.h - 1 do
          if Bytes.get mask i <> '\000' && v.mask.(i) then begin
            let n = v3 nrm.(i*3) nrm.(i*3+1) nrm.(i*3+2) in
            let pred = views.albedo
                       *. max 0. (dot (norm n) lw) in
            let d = bright.(i) -. pred in
            acc := !acc +. d *. d; incr cnt;
            bsum := !bsum +. bright.(i);
            bsq := !bsq +. bright.(i) *. bright.(i)
          end
        done
    | _ -> ()) views.list;
  if !cnt = 0 then nan
  else begin
    let mean = !bsum /. float_of_int !cnt in
    let var = !bsq /. float_of_int !cnt -. mean *. mean in
    if var < 1e-8 then nan
    else sqrt (!acc /. float_of_int !cnt)
  end

let tighten ?(shade = 0.5) views (m : Mesh.mesh) ~steps =
  let verts = Array.copy m.Mesh.verts in
  let tris_of vs =
    let flat = ref [] in
    List.iter (fun f ->
      match f with
      | a :: b :: rest ->
          let rec fan prev = function
            | [] -> ()
            | c :: tl ->
                flat := vs.(c) :: vs.(prev) :: vs.(a) :: !flat;
                fan c tl in
          fan b rest
      | _ -> ()) m.Mesh.faces;
    let arr = Array.make (List.length !flat * 3) 0. in
    List.iteri (fun i q ->
      arr.(i * 3) <- q.x; arr.(i * 3 + 1) <- q.y;
      arr.(i * 3 + 2) <- q.z) (List.rev !flat);
    arr in
  let score vs =
    fst (score_tris views (tris_of vs) ()) in
  let normals vs =
    let ns = Array.make (Array.length vs) zero in
    List.iter (fun f ->
      match f with
      | a :: b :: rest ->
          let rec fan prev = function
            | [] -> ()
            | c :: tl ->
                let nrm = cross (sub vs.(prev) vs.(a))
                            (sub vs.(c) vs.(a)) in
                ns.(a) <- add ns.(a) nrm;
                ns.(prev) <- add ns.(prev) nrm;
                ns.(c) <- add ns.(c) nrm;
                fan c tl in
          fan b rest
      | _ -> ()) m.Mesh.faces;
    Array.map norm ns in
  let adjacency =
    let adj = Array.make (Array.length verts) [] in
    List.iter (fun f ->
      List.iter (fun a ->
        List.iter (fun b ->
          if a <> b && not (List.mem b adj.(a))
          then adj.(a) <- b :: adj.(a)) f) f) m.Mesh.faces;
    adj in
  let train = List.filter (fun v -> not v.holdout) views.list in
  let cur = ref (score verts) in
  let accepted = ref 0 in
  let step = ref (views.ortho_h *. 0.01) in
  for _s = 1 to steps do
    let ns = normals verts in
    let disp = Array.make (Array.length verts) 0. in
    Array.iteri (fun i q ->
      let votes = ref 0. and total = ref 0. in
      List.iter (fun v ->
        let (ix, iy, _) = project ~yaw:v.yaw ~pitch:v.pitch
            (sub q views.center) in
        let (px, py) = pixel_of views v (ix, iy) in
        let (pxi, pyi) = (int_of_float (floor px),
                          int_of_float (floor py)) in
        if pxi >= 0 && pxi < v.w && pyi >= 0 && pyi < v.h then begin
          total := !total +. 1.;
          if v.mask.(pyi * v.w + pxi) then begin
            (* inside: push out only near the silhouette edge,
               i.e. normal sideways to the view direction *)
            let a = -. v.yaw *. pi /. 180. in
            let view_dir = v3 (-. sin a) (-. cos a) 0. in
            if abs_float (dot ns.(i) view_dir) < 0.35 then
              votes := !votes +. 1.;
            (* shape-from-shading: brighter than the normal
               predicts -> push out, darker -> pull in *)
            (match v.bright, light_world v with
             | Some bright, Some lw when shade > 0. ->
                 let pred = views.albedo
                            *. max 0. (dot ns.(i) lw) in
                 let resid = (bright.(pyi * v.w + pxi) -. pred)
                             /. max 1e-9 views.albedo in
                 let resid = max (-1.) (min 1. resid) in
                 votes := !votes +. shade *. resid;
                 total := !total +. shade
             | _ -> ())
          end
          else votes := !votes -. 1.
        end) train;
      if !total > 0. then disp.(i) <- !votes /. !total) verts;
    (* coarse-to-fine smoothing of the displacement field *)
    List.iter (fun rounds ->
      for _ = 1 to rounds do
        let old = Array.copy disp in
        Array.iteri (fun i _ ->
          match adjacency.(i) with
          | [] -> ()
          | ns' ->
              let avg = List.fold_left (fun a j -> a +. old.(j))
                  0. ns' /. float_of_int (List.length ns') in
              disp.(i) <- (old.(i) +. avg) *. 0.5) disp
      done) [8; 4; 2; 1];
    let rec try_step s halvings =
      if halvings > 6 then false
      else begin
        let cand = Array.mapi (fun i q ->
          add q (mul ns.(i) (disp.(i) *. s))) verts in
        let sc = score cand in
        let shade_ok =
          shade > 0. && has_shading views
          && sc >= !cur -. 0.0005
          && shading_rmse views { m with Mesh.verts = cand }
             < shading_rmse views { m with Mesh.verts = verts } in
        if sc > !cur || shade_ok then begin
          Array.blit cand 0 verts 0 (Array.length verts);
          if sc > !cur then cur := sc;
          incr accepted; step := s; true
        end else try_step (s *. 0.5) (halvings + 1)
      end in
    if not (try_step !step 0) then step := !step *. 0.5
  done;
  ({ m with Mesh.verts = verts },
   Printf.sprintf
     "multiview: train IoU %.4f, %d/%d steps accepted, \
      shading RMSE %.4f"
     !cur !accepted steps
     (shading_rmse views { m with Mesh.verts = verts }))

(* ================= shading / normals (P1-6, P1-7) ================= *)

(* brightness = albedo * max(0, n.l): with known light dir
   and albedo, recover the cone of possible normals; pick
   the one closest to [hint] (e.g. view-facing). *)
let normal_from_shading ~brightness ~albedo ~light_dir ~hint =
  let l = norm light_dir in
  let c = max (-1.) (min 1. (brightness /. max 1e-9 albedo)) in
  let h = norm hint in
  let perp = sub h (mul l (dot h l)) in
  let perp = if len perp < 1e-9
             then norm (cross l (v3 0. 0. 1.)) else norm perp in
  norm (add (mul l c) (mul perp (sqrt (max 0. (1. -. c *. c)))))

(* estimate a dominant light direction from (normal,
   brightness) samples by least squares on n.l = b/albedo *)
let estimate_light samples =
  (* normal equations 3x3 *)
  let a = Array.make_matrix 3 3 0. and b = Array.make 3 0. in
  List.iter (fun (n, bright) ->
    let nv = [| n.x; n.y; n.z |] in
    for i = 0 to 2 do
      for j = 0 to 2 do
        a.(i).(j) <- a.(i).(j) +. nv.(i) *. nv.(j)
      done;
      b.(i) <- b.(i) +. nv.(i) *. bright
    done) samples;
  (* gaussian elimination with partial pivot *)
  let m = Array.init 3 (fun i ->
    [| a.(i).(0); a.(i).(1); a.(i).(2); b.(i) |]) in
  for col = 0 to 2 do
    let piv = ref col in
    for r = col + 1 to 2 do
      if abs_float m.(r).(col) > abs_float m.(!piv).(col)
      then piv := r
    done;
    let tmp = m.(col) in m.(col) <- m.(!piv); m.(!piv) <- tmp;
    let d = m.(col).(col) in
    if abs_float d > 1e-12 then
      for r = 0 to 2 do
        if r <> col then begin
          let f = m.(r).(col) /. d in
          for k = col to 3 do
            m.(r).(k) <- m.(r).(k) -. f *. m.(col).(k)
          done
        end
      done
  done;
  norm (v3 (m.(0).(3) /. m.(0).(0)) (m.(1).(3) /. m.(1).(1))
          (m.(2).(3) /. m.(2).(2)))

(* tangent-space normal (OpenGL, +y up in UV) to world/camera
   space given the surface frame; and the inverse.  This is
   the conversion the normal channel was missing. *)
let tangent_to_world ~tangent ~bitangent ~normal nt =
  norm (add (add (mul tangent nt.x) (mul bitangent nt.y))
          (mul normal nt.z))

let world_to_tangent ~tangent ~bitangent ~normal nw =
  norm (v3 (dot nw tangent) (dot nw bitangent) (dot nw normal))

(* MikkTSpace-style per-vertex tangents: accumulate the
   UV-gradient tangent/bitangent per face, orthogonalise
   against the vertex normal (Gram-Schmidt), handedness
   w = sign(dot(cross(N,T), B)).  Returns (tangent, w) per
   vertex.  uv is per-corner in face order. *)
let mikk_tangents (m : Mesh.mesh) uv =
  let nv = Array.length m.Mesh.verts in
  let tan = Array.make nv zero and bit = Array.make nv zero in
  let corner = ref 0 in
  List.iter (fun f ->
    let idx = Array.of_list f in
    let k = Array.length idx in
    if k >= 3 && !corner + k <= List.length uv then begin
      let uvs = Array.of_list
          (List.filteri (fun i _ ->
             i >= !corner && i < !corner + k) uv) in
      for t = 1 to k - 2 do
        let (i0, i1, i2) = (idx.(0), idx.(t), idx.(t + 1)) in
        let (p0, p1, p2) =
          (m.Mesh.verts.(i0), m.Mesh.verts.(i1), m.Mesh.verts.(i2)) in
        let (u0, v0) = uvs.(0) and (u1, v1) = uvs.(t)
        and (u2, v2) = uvs.(t + 1) in
        let e1 = sub p1 p0 and e2 = sub p2 p0 in
        let (du1, dv1) = (u1 -. u0, v1 -. v0) in
        let (du2, dv2) = (u2 -. u0, v2 -. v0) in
        let det = du1 *. dv2 -. du2 *. dv1 in
        if abs_float det > 1e-12 then begin
          let r = 1. /. det in
          let tt = mul (sub (mul e1 dv2) (mul e2 dv1)) r in
          let bb = mul (sub (mul e2 du1) (mul e1 du2)) r in
          let angle_at p q r =
            let a = norm (sub q p) and b = norm (sub r p) in
            acos (max (-1.) (min 1. (dot a b))) in
          List.iter (fun (i, w) ->
            tan.(i) <- add tan.(i) (mul tt w);
            bit.(i) <- add bit.(i) (mul bb w))
            [(i0, angle_at p0 p1 p2); (i1, angle_at p1 p2 p0);
             (i2, angle_at p2 p0 p1)]
        end
      done
    end;
    corner := !corner + k) m.Mesh.faces;
  let normals = Array.make nv zero in
  List.iter (fun f ->
    let nrm = Mesh.face_normal m f in
    List.iter (fun i -> normals.(i) <- add normals.(i) nrm) f)
    m.Mesh.faces;
  Array.init nv (fun i ->
    let n = norm normals.(i) in
    let t = sub tan.(i) (mul n (dot n tan.(i))) in
    let t = if len t < 1e-12
            then norm (cross n (v3 0. 0. 1.)) else norm t in
    let w = if dot (cross n t) bit.(i) < 0. then -1. else 1. in
    (t, w))

(* ================= remesh cleanup (P1-4) ================= *)

(* Drop fragment shells (components far smaller than the
   largest) and internal cavity shells (negative signed
   volume inside the largest shell's bbox).  Returns the
   cleaned mesh and a report.  Genus is reported, not
   silently altered: cutting handles is topology surgery
   the caller opts into via [max_genus] which removes the
   smallest-area faces bridging... see note in RESULT. *)
(* Genus reduction by morphological closing on the sparse
   narrow-band field: blur passes fill tunnels narrower
   than the blur radius (the small MC handles near
   shoulders/hairline), re-extract, and keep the weakest
   blur that reaches max_genus watertight.  Returns the
   mesh and blur passes used (-1 = could not reach). *)
let cut_handles ~max_genus (m0 : Mesh.mesh) =
  let genus0 = (Mesh.report m0).Mesh.genus in
  if genus0 <= max_genus then (m0, 0)
  else begin
    let (lo, hi) = Mesh.bbox m0 in
    let diag = len (sub hi lo) in
    let cell = diag /. (match Sys.getenv_opt "OCBL_CELL_DIV" with
      | Some v -> float_of_string v | None -> 96.) in
    let tris =
      let acc = ref [] in
      List.iter (fun f ->
        match f with
        | a :: b :: rest ->
            let rec fan prev = function
              | [] -> ()
              | c :: tl ->
                  List.iter (fun i ->
                    let q = m0.Mesh.verts.(i) in
                    acc := q.z :: q.y :: q.x :: !acc) [a; prev; c];
                  fan c tl in
            fan b rest
        | _ -> ()) m0.Mesh.faces;
      Array.of_list (List.rev !acc) in
    let best = ref None in
    let f = Sculpt.sparse_of_tris tris ~cell in
    let extract () =
      let out = Sculpt.sparse_extract f in
      let nv = Array.length out / 9 in
      let verts = Array.init (nv * 3) (fun i ->
        v3 out.(i*3) out.(i*3+1) out.(i*3+2)) in
      let faces = List.init nv (fun i -> [i*3; i*3+1; i*3+2]) in
      Mesh.weld { Mesh.verts; faces } (cell *. 0.01) in
    let rec try_passes total = function
      | [] -> (match !best with Some (m, p) -> (m, p) | None -> (m0, -1))
      | add :: rest ->
          if add > 0 then Sculpt.sparse_blur f add;
          let total = total + add in
          let m = extract () in
          let rep = Mesh.report m in
          if Sys.getenv_opt "OCBL_DEBUG" <> None then
            Printf.eprintf
              "closing passes %d genus %d wt %b shells %d tris %d vol %.6f\n%!"
              total rep.Mesh.genus rep.Mesh.watertight
              rep.Mesh.shells rep.Mesh.tris rep.Mesh.volume;
          if rep.Mesh.watertight && rep.Mesh.genus < genus0 then
            best := Some (m, total);
          if rep.Mesh.watertight && rep.Mesh.genus <= max_genus
             && total > 0
          then (m, total)
          else try_passes total rest in
    try_passes 0 [0; 2; 2; 4; 8; 16; 32]
  end

let cleanup ?(min_frac = 0.01) ?max_genus (m : Mesh.mesh) =
  let nv = Array.length m.Mesh.verts in
  let parent = Array.init nv (fun i -> i) in
  let rec find i =
    if parent.(i) = i then i
    else begin
      let r = find parent.(i) in parent.(i) <- r; r
    end in
  let union a b =
    let (ra, rb) = (find a, find b) in
    if ra <> rb then parent.(ra) <- rb in
  List.iter (fun f ->
    match f with
    | a :: rest -> List.iter (union a) rest
    | [] -> ()) m.Mesh.faces;
  let comp_faces = Hashtbl.create 16 in
  List.iter (fun f ->
    match f with
    | a :: _ ->
        let r = find a in
        let l = try Hashtbl.find comp_faces r with Not_found -> [] in
        Hashtbl.replace comp_faces r (f :: l)
    | [] -> ()) m.Mesh.faces;
  let comps = Hashtbl.fold (fun _ fs acc -> fs :: acc) comp_faces [] in
  let comps = List.sort (fun a b ->
    compare (List.length b) (List.length a)) comps in
  match comps with
  | [] -> (m, "cleanup: empty")
  | largest :: rest ->
      let threshold =
        max 4 (int_of_float (float_of_int (List.length largest)
                             *. min_frac)) in
      let vol_of fs =
        List.fold_left (fun acc f ->
          match f with
          | a :: b :: c :: _ ->
              let (pa, pb, pc) =
                (m.Mesh.verts.(a), m.Mesh.verts.(b), m.Mesh.verts.(c)) in
              acc +. dot pa (cross pb pc) /. 6.
          | _ -> acc) 0. fs in
      let (llo, lhi) = Mesh.bbox { m with Mesh.faces = largest } in
      let kept = ref largest and dropped_frag = ref 0
      and dropped_cavity = ref 0 in
      List.iter (fun fs ->
        if List.length fs < threshold then
          dropped_frag := !dropped_frag + List.length fs
        else begin
          let (lo, hi) = Mesh.bbox { m with Mesh.faces = fs } in
          let inside =
            lo.x >= llo.x && lo.y >= llo.y && lo.z >= llo.z
            && hi.x <= lhi.x && hi.y <= lhi.y && hi.z <= lhi.z in
          if inside && vol_of fs < 0. then
            dropped_cavity := !dropped_cavity + List.length fs
          else kept := fs @ !kept
        end) rest;
      let out = { m with Mesh.faces = !kept } in
      let (out, cuts) = match max_genus with
        | Some g -> cut_handles ~max_genus:g out
        | None -> (out, 0) in
      let rep = Mesh.report out in
      (out, Printf.sprintf
         "cleanup: %d components, dropped %d fragment faces, \
          %d cavity faces, genus %d, watertight %b, handle cuts %d"
         (List.length comps) !dropped_frag !dropped_cavity
         rep.Mesh.genus rep.Mesh.watertight cuts)

(* ================= shade comparison + landmarks =================
   mv_score shade=true: inside mask intersection, fit per-view
   order-2 spherical harmonics (9 coeff, albedo absorbed) to
   reference brightness by least squares over model normals,
   re-shade, then NCC / SSIM / gradient-direction consistency
   (primary).  Relighting changes the fitted coefficients, not
   the score.  Landmarks give regions (eyes/nose/mouth/chin),
   reprojection RMSE and reference-vs-model dz. *)

type landmarks = {
  lm_points : (string * v3) list;
  lm_reference : (string * v3) list;
  lm_model : (string * v3) list;
  lm_obs : (int * string * float * float) list;
  lm_regions : (string * string list) list;
}

let scan_named_vecs text =
  (* every "name": [n, n, ...] occurrence *)
  let ls = String.length text in
  let out = ref [] in
  let i = ref 0 in
  while !i < ls do
    if text.[!i] = '"' then begin
      let j = ref (!i + 1) in
      while !j < ls && text.[!j] <> '"' do incr j done;
      let name = String.sub text (!i + 1) (!j - !i - 1) in
      let k = ref (!j + 1) in
      while !k < ls && (text.[!k] = ' ' || text.[!k] = ':'
                        || text.[!k] = '\t' || text.[!k] = '\n')
        do incr k done;
      if !k < ls && text.[!k] = '[' then begin
        let seg = String.sub text !k (min 160 (ls - !k)) in
        let nums = ref [] and q = ref 1 in
        while !q < String.length seg && seg.[!q] <> ']' do
          (match seg.[!q] with
           | '0'..'9' | '-' ->
               let st = !q in
               while !q < String.length seg
                     && (match seg.[!q] with
                         | '0'..'9' | '-' | '+' | '.' | 'e' | 'E'
                           -> true | _ -> false) do incr q done;
               (try nums := float_of_string
                      (String.sub seg st (!q - st)) :: !nums
                with _ -> ())
           | _ -> incr q)
        done;
        out := (name, List.rev !nums) :: !out;
        i := !k + !q
      end else i := !j + 1
    end else incr i
  done;
  List.rev !out

let section_text text key =
  (* {...} or [...] following "key", brace-matched *)
  let pat = "\"" ^ key ^ "\"" in
  let lp = String.length pat and ls = String.length text in
  let rec search i =
    if i + lp > ls then None
    else if String.sub text i lp = pat then Some (i + lp)
    else search (i + 1) in
  match search 0 with
  | None -> None
  | Some i ->
      let j = ref i in
      while !j < ls && text.[!j] <> '{' && text.[!j] <> '['
        do incr j done;
      if !j >= ls then None
      else begin
        let depth = ref 0 and k = ref !j in
        let stop = ref false in
        while !k < ls && not !stop do
          (match text.[!k] with
           | '{' | '[' -> incr depth
           | '}' | ']' -> decr depth; if !depth = 0 then stop := true
           | _ -> ());
          incr k
        done;
        Some (String.sub text !j (!k - !j))
      end

let vecs_of_section text key =
  match section_text text key with
  | None -> []
  | Some seg ->
      List.filter_map (fun (n, ns) -> match ns with
        | [x; y; z] -> Some (n, v3 x y z) | _ -> None)
        (scan_named_vecs seg)

let load_landmarks path =
  let text = read_file path in
  let check_dup label pts =
    let seen = Hashtbl.create 16 in
    List.iter (fun (n, _) ->
      if Hashtbl.mem seen n then
        invalid_arg ("Implicit.load_landmarks: duplicate "
                     ^ label ^ " landmark " ^ n
                     ^ " (permutation?)");
      Hashtbl.add seen n ()) pts in
  let points = vecs_of_section text "points" in
  let reference = vecs_of_section text "reference" in
  let model = vecs_of_section text "model" in
  check_dup "points" points;
  check_dup "reference" reference;
  check_dup "model" model;
  if reference <> [] && model <> [] then begin
    let names l = List.sort compare (List.map fst l) in
    if names reference <> names model then
      invalid_arg "Implicit.load_landmarks: reference/model                    landmark name sets differ (permutation?)"
  end;
  let points =
    if points <> [] then points
    else if model <> [] then model
    else List.filter_map (fun (n, ns) -> match ns with
      | [x; y; z] -> Some (n, v3 x y z) | _ -> None)
      (scan_named_vecs text) in
  (* per-view 2D observations: "views":[{"points":{"eye":[x,y]}}] *)
  let obs = ref [] in
  (match section_text text "views" with
   | None -> ()
   | Some seg ->
       let objs = ref [] in
       let depth = ref 0 and start = ref (-1) in
       for i = 0 to String.length seg - 1 do
         match seg.[i] with
         | '{' -> if !depth = 1 then start := i; incr depth
         | '}' -> decr depth;
             if !depth = 1 && !start >= 0 then begin
               objs := String.sub seg !start (i - !start + 1)
                       :: !objs;
               start := -1
             end
         | _ -> ()
       done;
       List.iteri (fun vi obj ->
         List.iter (fun (n, ns) -> match ns with
           | [x; y] -> obs := (vi, n, x, y) :: !obs
           | [x; y; conf] when conf >= 0.5 ->
               obs := (vi, n, x, y) :: !obs
           | _ -> ()) (scan_named_vecs obj))
         (List.rev !objs));
  let regions =
    match section_text text "regions" with
    | Some seg ->
        (* "eyes": ["eye_l", "eye_r"] *)
        let ls = String.length seg in
        let out = ref [] and i = ref 0 in
        while !i < ls do
          if seg.[!i] = '"' then begin
            let j = ref (!i + 1) in
            while !j < ls && seg.[!j] <> '"' do incr j done;
            let name = String.sub seg (!i + 1) (!j - !i - 1) in
            let k = ref (!j + 1) in
            while !k < ls && (seg.[!k] = ' ' || seg.[!k] = ':')
              do incr k done;
            if !k < ls && seg.[!k] = '[' then begin
              let e = ref !k in
              while !e < ls && seg.[!e] <> ']' do incr e done;
              let inner = String.sub seg !k (!e - !k) in
              let names = ref [] and q = ref 0 in
              while !q < String.length inner do
                if inner.[!q] = '"' then begin
                  let e2 = ref (!q + 1) in
                  while !e2 < String.length inner
                        && inner.[!e2] <> '"' do incr e2 done;
                  names := String.sub inner (!q + 1)
                             (!e2 - !q - 1) :: !names;
                  q := !e2 + 1
                end else incr q
              done;
              out := (name, List.rev !names) :: !out;
              i := !e + 1
            end else i := !j + 1
          end else incr i
        done;
        List.rev !out
    | None -> [] in
  let regions =
    if regions <> [] then regions
    else begin
      let has sub n =
        let ln = String.length n and lsub = String.length sub in
        let rec go i =
          i + lsub <= ln
          && (String.sub n i lsub = sub || go (i + 1)) in
        go 0 in
      let pick subs =
        List.filter_map (fun (n, _) ->
          if List.exists (fun s -> has s n) subs then Some n
          else None) points in
      List.filter (fun (_, ns) -> ns <> [])
        [ ("eyes", pick ["eye"; "brow"]);
          ("nose", pick ["nose"; "tip"; "nasion"; "ala"; "sub"]);
          ("mouth", pick ["lip"; "mouth"]);
          ("chin", pick ["chin"; "jaw"]) ]
    end in
  { lm_points = points; lm_reference = reference;
    lm_model = model; lm_obs = List.rev !obs;
    lm_regions = regions }

let landmark_report views lm =
  let lines = ref [] in
  (* reference vs model dz / distance, per point and region *)
  if lm.lm_reference <> [] && lm.lm_model <> [] then begin
    List.iter (fun (n, r) ->
      match List.assoc_opt n lm.lm_model with
      | Some m ->
          lines := Printf.sprintf
            "landmark %s dz %.1fmm dist %.1fmm" n
            ((m.z -. r.z) *. 1000.)
            (len (sub m r) *. 1000.) :: !lines
      | None -> ()) lm.lm_reference;
    List.iter (fun (region, names) ->
      let dzs = List.filter_map (fun n ->
        match List.assoc_opt n lm.lm_reference,
              List.assoc_opt n lm.lm_model with
        | Some r, Some m -> Some ((m.z -. r.z) *. 1000.)
        | _ -> None) names in
      if dzs <> [] then
        lines := Printf.sprintf "region %s mean dz %.1fmm"
          region
          (List.fold_left (+.) 0. dzs
           /. float_of_int (List.length dzs)) :: !lines)
      lm.lm_regions
  end;
  (* reprojection RMSE against 2D observations *)
  if lm.lm_obs <> [] then begin
    let se = ref 0. and semm = ref 0. and cnt = ref 0 in
    let per_name = Hashtbl.create 16 in
    List.iter (fun (vi, n, ox, oy) ->
      match List.nth_opt views.list vi,
            List.assoc_opt n lm.lm_points with
      | Some v, Some p ->
          let (ix, iy, _) = project ~yaw:v.yaw ~pitch:v.pitch
              (sub p views.center) in
          let (px, py) = pixel_of views v (ix, iy) in
          let dx = px -. ox and dy = py -. oy in
          let e2 = dx *. dx +. dy *. dy in
          se := !se +. e2;
          let mm = sqrt e2 *. (views.ortho_h *. v.scale)
                   /. float_of_int v.h *. 1000. in
          semm := !semm +. mm *. mm; incr cnt;
          let (a, c) = try Hashtbl.find per_name n
                       with Not_found -> (0., 0) in
          Hashtbl.replace per_name n (a +. e2, c + 1)
      | _ -> ()) lm.lm_obs;
    if !cnt > 0 then begin
      lines := Printf.sprintf
        "landmarks reprojection RMSE %.2fpx %.2fmm (n=%d)"
        (sqrt (!se /. float_of_int !cnt))
        (sqrt (!semm /. float_of_int !cnt)) !cnt :: !lines;
      Hashtbl.iter (fun n (a, c) ->
        lines := Printf.sprintf "landmark %s RMSE %.2fpx" n
          (sqrt (a /. float_of_int c)) :: !lines) per_name
    end
  end;
  List.rev !lines

(* ---- PNG writer (stored deflate) ---- *)
let crc32_table =
  Array.init 256 (fun n ->
    let c = ref n in
    for _ = 1 to 8 do
      c := if !c land 1 <> 0
           then 0xEDB88320 lxor (!c lsr 1) else !c lsr 1
    done;
    !c)

let write_png_rgb path w h rgb =
  let crc data =
    let c = ref 0xFFFFFFFF in
    Bytes.iter (fun ch ->
      c := crc32_table.((!c lxor Char.code ch) land 255)
           lxor (!c lsr 8)) data;
    !c lxor 0xFFFFFFFF in
  let chunk oc tag data =
    let n = Bytes.length data in
    output_byte oc (n lsr 24 land 255);
    output_byte oc (n lsr 16 land 255);
    output_byte oc (n lsr 8 land 255);
    output_byte oc (n land 255);
    output_string oc tag;
    output_bytes oc data;
    let td = Bytes.create (4 + n) in
    Bytes.blit_string tag 0 td 0 4;
    Bytes.blit data 0 td 4 n;
    let c = crc td in
    output_byte oc (c lsr 24 land 255);
    output_byte oc (c lsr 16 land 255);
    output_byte oc (c lsr 8 land 255);
    output_byte oc (c land 255) in
  let raw = Bytes.create (h * (1 + w * 3)) in
  for y = 0 to h - 1 do
    Bytes.set raw (y * (1 + w * 3)) '\000';
    Bytes.blit rgb (y * w * 3) raw (y * (1 + w * 3) + 1) (w * 3)
  done;
  let z = Buffer.create (Bytes.length raw + 1024) in
  Buffer.add_string z "\120\001";
  let pos = ref 0 in
  while !pos < Bytes.length raw do
    let n = min 65535 (Bytes.length raw - !pos) in
    let last = if !pos + n >= Bytes.length raw then 1 else 0 in
    Buffer.add_char z (Char.chr last);
    Buffer.add_char z (Char.chr (n land 255));
    Buffer.add_char z (Char.chr (n lsr 8 land 255));
    let nn = n lxor 0xFFFF in
    Buffer.add_char z (Char.chr (nn land 255));
    Buffer.add_char z (Char.chr (nn lsr 8 land 255));
    Buffer.add_subbytes z raw !pos n;
    pos := !pos + n
  done;
  let a = ref 1 and b = ref 0 in
  Bytes.iter (fun ch ->
    a := (!a + Char.code ch) mod 65521;
    b := (!b + !a) mod 65521) raw;
  let adler = (!b lsl 16) lor !a in
  List.iter (fun sh ->
    Buffer.add_char z (Char.chr (adler lsr sh land 255)))
    [24; 16; 8; 0];
  let oc = open_out_bin path in
  output_string oc "\137PNG\r\n\026\n";
  let ihdr = Bytes.create 13 in
  let put32 o v =
    for k = 0 to 3 do
      Bytes.set ihdr (o + k)
        (Char.chr (v lsr (24 - 8 * k) land 255))
    done in
  put32 0 w; put32 4 h;
  Bytes.set ihdr 8 '\008'; Bytes.set ihdr 9 '\002';
  chunk oc "IHDR" ihdr;
  chunk oc "IDAT" (Bytes.of_string (Buffer.contents z));
  chunk oc "IEND" (Bytes.create 0);
  close_out oc

let sh_basis nx ny nz =
  [| 1.; nx; ny; nz; nx *. ny; ny *. nz; nz *. nx;
     nx *. nx -. ny *. ny; 3. *. nz *. nz -. 1. |]

let solve_linear a b =
  let n = Array.length b in
  let m = Array.init n (fun i ->
    Array.append (Array.copy a.(i)) [| b.(i) |]) in
  for col = 0 to n - 1 do
    let piv = ref col in
    for r = col + 1 to n - 1 do
      if abs_float m.(r).(col) > abs_float m.(!piv).(col)
      then piv := r
    done;
    if !piv <> col then begin
      let tmp = m.(col) in
      m.(col) <- m.(!piv); m.(!piv) <- tmp
    end;
    let d = m.(col).(col) in
    if abs_float d > 1e-300 then
      for r = 0 to n - 1 do
        if r <> col then begin
          let f = m.(r).(col) /. d in
          if f <> 0. then
            for k = col to n do
              m.(r).(k) <- m.(r).(k) -. f *. m.(col).(k)
            done
        end
      done
  done;
  Array.init n (fun i ->
    if abs_float m.(i).(i) > 1e-300
    then m.(i).(n) /. m.(i).(i) else 0.)

(* Triangulate sparse surface observations from training views only.
   Work relative to views.center. Pair consensus rejects bad matches
   before the least-squares solve. Parallel cameras supply no depth. *)
let marker_targets views obs ~cell =
  let cams = Array.of_list views.list in
  let groups = Hashtbl.create 32 in
  List.iter (fun (vi,id,u,v) ->
    if vi < 0 || vi >= Array.length cams then invalid_arg "csg_fit: bad view index";
    let cam = cams.(vi) in
    if not cam.holdout then begin
      let tracks = Option.value (Hashtbl.find_opt groups id) ~default:[] in
      if List.exists (fun (j,_,_,_,_) -> vi = j) tracks then
        invalid_arg ("csg_fit: duplicate marker " ^ id);
      let p = cam_params views cam in
      let ca,sa,cb,sb = p.(3),p.(4),p.(5),p.(6) in
      let right = v3 ca (-.sa) 0. and up = v3 (sb*.sa) (sb*.ca) cb in
      let pixel = views.ortho_h *. cam.scale /. float cam.h in
      let x = (u -. float cam.w *. 0.5) *. pixel -. cam.tx in
      let y = (float cam.h *. 0.5 -. v) *. pixel -. cam.ty in
      Hashtbl.replace groups id ((vi,right,up,x,y)::tracks)
    end) obs;
  let solve tracks =
    let a = Array.make_matrix 3 3 0. and b = Array.make 3 0. in
    let row dir value =
      let d = [|dir.x;dir.y;dir.z|] in
      for i=0 to 2 do
        b.(i) <- b.(i) +. d.(i) *. value;
        for j=0 to 2 do
          a.(i).(j) <- a.(i).(j) +. d.(i) *. d.(j)
        done
      done in
    List.iter (fun (_,r,u,x,y) -> row r x; row u y) tracks;
    let q = solve_linear a b in
    v3 q.(0) q.(1) q.(2) in
  let residual p (_,r,u,x,y) = (dot r p -. x) ** 2. +. (dot u p -. y) ** 2. in
  let best tracks =
    let inliers = ref [] and score = ref infinity in
    let limit = (3. *. cell) ** 2. in
    List.iter (fun ((i,r,u,_,_) as a) ->
      List.iter (fun ((j,s,v,_,_) as b) ->
        if i < j && abs_float (dot (cross r u) (cross s v)) < 0.95 then begin
          let p = solve [a;b] in
          let good = List.filter (fun t -> residual p t <= limit) tracks in
          let err = List.fold_left (fun x t -> x +. residual p t) 0. good in
          let n = List.length good and was = List.length !inliers in
          if List.memq a good && List.memq b good &&
             (n > was || (n = was && err < !score)) then
            (inliers := good; score := err)
        end) tracks) tracks;
    let count = List.length !inliers in
    if count >= 3 && count * 2 > List.length tracks then
      Some (add views.center (solve !inliers))
    else None in
  let targets = Hashtbl.fold (fun id tracks acc ->
    match best tracks with None -> acc | Some p -> (id,p)::acc) groups [] in
  List.sort compare targets, Hashtbl.length groups

(* Compact, bounded zero-level corrections. Evaluate all offsets on
   the unedited field and normalize overlapping brushes once. *)
let fit_surface_markers views obs (f : Sculpt.field) ~largest =
  let cell = f.cell in
  let targets,total = marker_targets views obs ~cell in
  let sample p = Sculpt.sample f (p.x,p.y,p.z) in
  let usable = List.filter (fun (_,p) -> abs_float (sample p) <= 4. *. cell) targets in
  if usable = [] then invalid_arg "csg_fit: no reliable training surface markers";
  let mean_abs () =
    List.fold_left (fun a (_,p) -> a +. abs_float (sample p)) 0. usable /.
    float (List.length usable) in
  let before = mean_abs () in
  let edits = Hashtbl.create 4096 in
  let ox,oy,oz = f.origin in
  List.iter (fun (id,p) ->
    let offset = max (-2. *. cell) (min (2. *. cell) (sample p)) in
    let radius = match id.[0] with 'B' -> 8 | 'G' -> 10 | _ -> 6 in
    let rr = (float radius *. cell) ** 2. in
    let range x o =
      let j = int_of_float (floor ((x -. o) /. cell)) in
      max 1 (j-radius), min (f.nx-2) (j+radius+1) in
    let x0,x1 = range p.x ox and y0,y1 = range p.y oy and z0,z1 = range p.z oz in
    for z=z0 to z1 do for y=y0 to y1 do for x=x0 to x1 do
      let u,v,w = Sculpt.world f x y z in
      let t = 1. -. len2 (sub (v3 u v w) p) /. rr in
      if t > 0. then begin
        let i = Sculpt.index f x y z in
        let a,b = Option.value (Hashtbl.find_opt edits i) ~default:(0.,0.) in
        let weight = t *. t *. t in
        Hashtbl.replace edits i (a +. weight *. offset, b +. weight)
      end
    done done done) usable;
  Hashtbl.iter (fun i (a,b) -> f.d.(i) <- f.d.(i) -. a /. max 1. b) edits;
  ignore (finish_hull ~largest f);
  Printf.sprintf "training surface markers %d/%d, mean |field| %.2f -> %.2f mm"
    (List.length usable) total (1000. *. before) (1000. *. mean_abs ())

type shade_metrics = {
  sh_ncc : float; sh_ssim : float; sh_grad : float;
  sh_rmse : float; sh_views : int;
  sh_regions : (string * float * float * float) list;
  (* region, ncc, grad, rmse *)
}

let mesh_flat (m : Mesh.mesh) =
  let nv = Array.length m.Mesh.verts in
  let verts = Array.make (nv * 3) 0. in
  Array.iteri (fun i q ->
    verts.(i*3) <- q.x; verts.(i*3+1) <- q.y;
    verts.(i*3+2) <- q.z) m.Mesh.verts;
  let nf = List.length m.Mesh.faces in
  let nc = List.fold_left (fun a f -> a + List.length f) 0
      m.Mesh.faces in
  let fidx = Array.make nc 0 and foff = Array.make (nf + 1) 0 in
  let fi = ref 0 and ci = ref 0 in
  List.iter (fun f ->
    foff.(!fi) <- !ci; incr fi;
    List.iter (fun i -> fidx.(!ci) <- i; incr ci) f) m.Mesh.faces;
  foff.(nf) <- !ci;
  (verts, fidx, foff)

(* shade comparison; optionally write triptych heatmap PNG
   (ref | reshade | diff) and/or overlay PNG (ref green,
   model red, overlap yellow, landmarks cyan crosses) *)
let shade_score ?landmarks ?heatmap ?overlay
    ?(shared_light = true) ?only_holdout views (m : Mesh.mesh) =
  let views = match only_holdout with
    | None -> views
    | Some ho -> { views with list =
        List.filter (fun v -> v.holdout = ho) views.list } in
  let (verts, fidx, foff) = mesh_flat m in
  let normals = Array.make (Array.length verts) 0. in
  mv_normals verts fidx foff normals;
  (* shared lighting: one SH coefficient set for all views
     (albedo fixed 1, absorbed); per-view independent light
     can mask shape error, so shared is the default *)
  let shared_coeff =
    if not shared_light then None
    else begin
      let ata = Array.make_matrix 9 9 0. in
      let atb = Array.make 9 0. in
      List.iter (fun v ->
        match v.bright with
        | None -> ()
        | Some bright ->
            let mask = Bytes.make (v.w * v.h) '\000' in
            let depth = Array.make (v.w * v.h) 1e30 in
            let nrm = Array.make (v.w * v.h * 3) 0. in
            mv_raster_indexed verts normals fidx foff
              (cam_params views v) mask depth nrm;
            for i = 0 to v.w * v.h - 1 do
              if Bytes.get mask i <> '\000' && v.mask.(i) then begin
                let nx = nrm.(i*3) and ny = nrm.(i*3+1)
                and nz = nrm.(i*3+2) in
                let l = sqrt (nx*.nx +. ny*.ny +. nz*.nz) in
                if l > 1e-9 then begin
                  let basis = sh_basis (nx/.l) (ny/.l) (nz/.l) in
                  for a = 0 to 8 do
                    atb.(a) <- atb.(a) +. basis.(a) *. bright.(i);
                    for b = 0 to 8 do
                      ata.(a).(b) <- ata.(a).(b)
                                     +. basis.(a) *. basis.(b)
                    done
                  done
                end
              end
            done) views.list;
      for a = 0 to 8 do
        ata.(a).(a) <- ata.(a).(a) +. 1e-6
                       *. max 1. ata.(a).(a)
      done;
      Some (solve_linear ata atb)
    end in
  let nviews = List.length views.list in
  let maxw = List.fold_left (fun a v -> max a v.w) 0 views.list in
  let maxh = List.fold_left (fun a v -> max a v.h) 0 views.list in
  let heat = match heatmap with
    | Some _ -> Some (Bytes.make (maxw * 3 * maxh * nviews * 3)
                        '\000')
    | None -> None in
  let over = match overlay with
    | Some _ -> Some (Bytes.make (maxw * maxh * nviews * 3)
                        '\000')
    | None -> None in
  (* global accumulators *)
  let g_n = ref 0 and g_sx = ref 0. and g_sy = ref 0.
  and g_sxx = ref 0. and g_syy = ref 0. and g_sxy = ref 0.
  and g_se = ref 0. in
  let grad_num = ref 0. and grad_den = ref 0. in
  let region_acc = Hashtbl.create 8 in
  let region_get name =
    try Hashtbl.find region_acc name
    with Not_found ->
      let r = (ref 0, ref 0., ref 0., ref 0., ref 0., ref 0.,
               ref 0., ref 0., ref 0.) in
      Hashtbl.add region_acc name r; r in
  let used = ref 0 in
  List.iteri (fun vi v ->
    match v.bright with
    | None -> ()
    | Some bright ->
        incr used;
        let mask = Bytes.make (v.w * v.h) '\000' in
        let depth = Array.make (v.w * v.h) 1e30 in
        let nrm = Array.make (v.w * v.h * 3) 0. in
        mv_raster_indexed verts normals fidx foff
          (cam_params views v) mask depth nrm;
        let inside i =
          Bytes.get mask i <> '\000' && v.mask.(i) in
        (* SH least squares over intersection *)
        let ata = Array.make_matrix 9 9 0. in
        let atb = Array.make 9 0. in
        for i = 0 to v.w * v.h - 1 do
          if inside i then begin
            let nx = nrm.(i*3) and ny = nrm.(i*3+1)
            and nz = nrm.(i*3+2) in
            let l = sqrt (nx*.nx +. ny*.ny +. nz*.nz) in
            if l > 1e-9 then begin
              let basis = sh_basis (nx/.l) (ny/.l) (nz/.l) in
              for a = 0 to 8 do
                atb.(a) <- atb.(a) +. basis.(a) *. bright.(i);
                for b = 0 to 8 do
                  ata.(a).(b) <- ata.(a).(b)
                                 +. basis.(a) *. basis.(b)
                done
              done
            end
          end
        done;
        for a = 0 to 8 do
          ata.(a).(a) <- ata.(a).(a) +. 1e-6
                         *. max 1. ata.(a).(a)
        done;
        let coeff = match shared_coeff with
          | Some c -> c
          | None -> solve_linear ata atb in
        let pred = Array.make (v.w * v.h) 0. in
        for i = 0 to v.w * v.h - 1 do
          if Bytes.get mask i <> '\000' then begin
            let nx = nrm.(i*3) and ny = nrm.(i*3+1)
            and nz = nrm.(i*3+2) in
            let l = sqrt (nx*.nx +. ny*.ny +. nz*.nz) in
            if l > 1e-9 then begin
              let basis = sh_basis (nx/.l) (ny/.l) (nz/.l) in
              let s = ref 0. in
              for a = 0 to 8 do
                s := !s +. coeff.(a) *. basis.(a)
              done;
              pred.(i) <- !s
            end
          end
        done;
        (* region pixel sets: disks around projected landmarks *)
        let region_of_pixel = Array.make (v.w * v.h) "" in
        (match landmarks with
         | None -> ()
         | Some lm ->
             let px_per_m = float_of_int v.h
                            /. (views.ortho_h *. v.scale) in
             let radius = max 2 (int_of_float (0.035 *. px_per_m)) in
             List.iter (fun (region, names) ->
               List.iter (fun n ->
                 match List.assoc_opt n lm.lm_points with
                 | None -> ()
                 | Some p ->
                     let (ix, iy, _) = project ~yaw:v.yaw
                         ~pitch:v.pitch (sub p views.center) in
                     let (px, py) = pixel_of views v (ix, iy) in
                     let cx = int_of_float px
                     and cy = int_of_float py in
                     for y = max 0 (cy - radius)
                         to min (v.h - 1) (cy + radius) do
                       for x = max 0 (cx - radius)
                           to min (v.w - 1) (cx + radius) do
                         let dx = x - cx and dy = y - cy in
                         if dx*dx + dy*dy <= radius*radius then
                           region_of_pixel.(y * v.w + x) <- region
                       done
                     done) names) lm.lm_regions);
        for i = 0 to v.w * v.h - 1 do
          if inside i then begin
            let x = bright.(i) and y = pred.(i) in
            incr g_n;
            g_sx := !g_sx +. x; g_sy := !g_sy +. y;
            g_sxx := !g_sxx +. x *. x;
            g_syy := !g_syy +. y *. y;
            g_sxy := !g_sxy +. x *. y;
            g_se := !g_se +. (x -. y) *. (x -. y);
            let region = region_of_pixel.(i) in
            if region <> "" then begin
              let (n, sx, sy, sxx, syy, sxy, se, _, _) =
                region_get region in
              incr n;
              sx := !sx +. x; sy := !sy +. y;
              sxx := !sxx +. x *. x; syy := !syy +. y *. y;
              sxy := !sxy +. x *. y;
              se := !se +. (x -. y) *. (x -. y)
            end
          end
        done;
        (* gradient direction consistency (Sobel, interior of
           intersection) *)
        let grad_at img x y =
          let gx = (img.((y-1)*v.w+x+1) +. 2. *. img.(y*v.w+x+1)
                    +. img.((y+1)*v.w+x+1))
                   -. (img.((y-1)*v.w+x-1)
                       +. 2. *. img.(y*v.w+x-1)
                       +. img.((y+1)*v.w+x-1)) in
          let gy = (img.((y+1)*v.w+x-1)
                    +. 2. *. img.((y+1)*v.w+x)
                    +. img.((y+1)*v.w+x+1))
                   -. (img.((y-1)*v.w+x-1)
                       +. 2. *. img.((y-1)*v.w+x)
                       +. img.((y-1)*v.w+x+1)) in
          (gx, gy) in
        for y = 1 to v.h - 2 do
          for x = 1 to v.w - 2 do
            let i = y * v.w + x in
            if inside i && inside (i-1) && inside (i+1)
               && inside (i-v.w) && inside (i+v.w)
               && inside (i-v.w-1) && inside (i-v.w+1)
               && inside (i+v.w-1) && inside (i+v.w+1) then begin
              let (ax, ay) = grad_at bright x y in
              let (bx, by) = grad_at pred x y in
              let la = sqrt (ax*.ax +. ay*.ay)
              and lb = sqrt (bx*.bx +. by*.by) in
              if la > 1e-4 && lb > 1e-4 then begin
                let wgt = min la lb in
                let cosang = (ax*.bx +. ay*.by) /. (la *. lb) in
                grad_num := !grad_num +. wgt *. cosang;
                grad_den := !grad_den +. wgt;
                let region = region_of_pixel.(i) in
                if region <> "" then begin
                  let (_, _, _, _, _, _, _, gn, gd) =
                    region_get region in
                  gn := !gn +. wgt *. cosang;
                  gd := !gd +. wgt
                end
              end
            end
          done
        done;
        (* images *)
        let clamp255 x =
          Char.chr (max 0 (min 255 (int_of_float (x *. 255.)))) in
        (match heat with
         | None -> ()
         | Some canvas ->
             let cw = maxw * 3 in
             for y = 0 to v.h - 1 do
               for x = 0 to v.w - 1 do
                 let i = y * v.w + x in
                 let row = vi * maxh + y in
                 let set panel r g b =
                   let o = (row * cw + panel * maxw + x) * 3 in
                   Bytes.set canvas o r;
                   Bytes.set canvas (o+1) g;
                   Bytes.set canvas (o+2) b in
                 let refv = if v.mask.(i) then bright.(i) else 0. in
                 set 0 (clamp255 refv) (clamp255 refv)
                   (clamp255 refv);
                 let pv = if Bytes.get mask i <> '\000'
                          then pred.(i) else 0. in
                 set 1 (clamp255 pv) (clamp255 pv) (clamp255 pv);
                 let d = if inside i
                         then abs_float (bright.(i) -. pred.(i))
                         else 0. in
                 (* heat: black->red->yellow *)
                 let t = min 1. (d *. 3.) in
                 set 2 (clamp255 t)
                   (clamp255 (max 0. (t -. 0.5) *. 2.))
                   '\000'
               done
             done);
        (match over with
         | None -> ()
         | Some canvas ->
             for y = 0 to v.h - 1 do
               for x = 0 to v.w - 1 do
                 let i = y * v.w + x in
                 let o = ((vi * maxh + y) * maxw + x) * 3 in
                 let model = Bytes.get mask i <> '\000' in
                 let (r, g, b) =
                   if model && v.mask.(i) then (200, 200, 60)
                   else if v.mask.(i) then (40, 220, 60)
                   else if model then (230, 50, 50)
                   else (0, 0, 0) in
                 Bytes.set canvas o (Char.chr r);
                 Bytes.set canvas (o+1) (Char.chr g);
                 Bytes.set canvas (o+2) (Char.chr b)
               done
             done;
             (match landmarks with
              | None -> ()
              | Some lm ->
                  List.iter (fun (_, p) ->
                    let (ix, iy, _) = project ~yaw:v.yaw
                        ~pitch:v.pitch (sub p views.center) in
                    let (px, py) = pixel_of views v (ix, iy) in
                    let cx = int_of_float px
                    and cy = int_of_float py in
                    for d = -4 to 4 do
                      List.iter (fun (x, y) ->
                        if x >= 0 && x < v.w && y >= 0 && y < v.h
                        then begin
                          let o = ((vi * maxh + y) * maxw + x) * 3 in
                          Bytes.set canvas o '\000';
                          Bytes.set canvas (o+1) '\255';
                          Bytes.set canvas (o+2) '\255'
                        end) [(cx + d, cy); (cx, cy + d)]
                    done) lm.lm_points)))
    views.list;
  (match heatmap, heat with
   | Some path, Some canvas ->
       write_png_rgb path (maxw * 3) (maxh * nviews) canvas
   | _ -> ());
  (match overlay, over with
   | Some path, Some canvas ->
       write_png_rgb path maxw (maxh * nviews) canvas
   | _ -> ());
  let ncc_of n sx sy sxx syy sxy =
    if n = 0 then 0.
    else begin
      let nf = float_of_int n in
      let cov = sxy -. sx *. sy /. nf in
      let vx = sxx -. sx *. sx /. nf in
      let vy = syy -. sy *. sy /. nf in
      if vx <= 0. || vy <= 0. then 0.
      else cov /. sqrt (vx *. vy)
    end in
  let ncc = ncc_of !g_n !g_sx !g_sy !g_sxx !g_syy !g_sxy in
  let ssim =
    if !g_n = 0 then 0.
    else begin
      let nf = float_of_int !g_n in
      let mx = !g_sx /. nf and my = !g_sy /. nf in
      let vx = max 0. (!g_sxx /. nf -. mx *. mx) in
      let vy = max 0. (!g_syy /. nf -. my *. my) in
      let cov = !g_sxy /. nf -. mx *. my in
      let c1 = 0.0001 and c2 = 0.0009 in
      (2. *. mx *. my +. c1) *. (2. *. cov +. c2)
      /. ((mx *. mx +. my *. my +. c1) *. (vx +. vy +. c2))
    end in
  let regions =
    Hashtbl.fold (fun name (n, sx, sy, sxx, syy, sxy, se, gn, gd)
        acc ->
      (name, ncc_of !n !sx !sy !sxx !syy !sxy,
       (if !gd > 0. then !gn /. !gd else 0.),
       (if !n > 0 then sqrt (!se /. float_of_int !n) else 0.))
      :: acc) region_acc [] in
  let bright_var =
    if !g_n = 0 then 0.
    else !g_sxx /. float_of_int !g_n
         -. (!g_sx /. float_of_int !g_n) ** 2. in
  let degenerate = bright_var < 1e-8 in
  { sh_ncc = (if degenerate then nan else ncc);
    sh_ssim = (if degenerate then nan else ssim);
    sh_grad = (if degenerate then nan
               else if !grad_den > 0.
               then !grad_num /. !grad_den else 0.);
    sh_rmse = (if !g_n > 0
               then sqrt (!g_se /. float_of_int !g_n) else 0.);
    sh_views = !used;
    sh_regions = List.sort (fun (a,_,_,_) (b,_,_,_) ->
                   compare a b) regions }

let shade_report met =
  let lines =
    if met.sh_ncc <> met.sh_ncc then
      [Printf.sprintf
        "shade: views %d no brightness variation inside mask          (binary mask sheet?); supply shaded image= per view"
        met.sh_views]
    else [Printf.sprintf
    "shade: views %d NCC %.4f SSIM %.4f grad %.4f RMSE %.4f"
    met.sh_views met.sh_ncc met.sh_ssim met.sh_grad met.sh_rmse] in
  if met.sh_ncc <> met.sh_ncc then lines
  else lines @ List.map (fun (name, ncc, grad, rmse) ->
    Printf.sprintf "shade region %s NCC %.4f grad %.4f RMSE %.4f"
      name ncc grad rmse) met.sh_regions

(* scalar shade loss for fit_params: gradient consistency is
   primary, NCC secondary *)
let shade_loss met =
  (1. -. met.sh_grad) +. 0.5 *. (1. -. met.sh_ncc)

(* ================= fit_params (P2-1) =================
   Fit CSG primitive parameters to multi-view masks:
   soft-silhouette IoU loss (projected disk/ellipse/capsule
   signed distance, sigmoid edge, smin/smax composition)
   + shade loss (per-view SH refit, gradient consistency)
   + landmark centre targets + deep-overlap penalty
   + regularisation, optimised by L-BFGS-B (projected
   two-loop quasi-Newton, numeric gradient) with k
   continuation (blend radius annealed k0 -> k0/4). *)

type fit_prim = {
  fp_kind : int;      (* 0 sphere 1 ellipsoid 2 capsule 3 box *)
  fp_c : v3;
  fp_r : v3;          (* radii; sphere/box use fp_r.x *)
  fp_b : v3;          (* capsule second endpoint *)
  fp_sign : float;    (* +1 union, -1 subtract *)
}

let lbfgsb ~f ~x0 ~lo ~hi ~iters =
  let n = Array.length x0 in
  let x = Array.copy x0 in
  let clamp x =
    Array.mapi (fun i v -> max lo.(i) (min hi.(i) v)) x in
  let grad x fx =
    Array.init n (fun i ->
      if hi.(i) -. lo.(i) < 1e-12 then 0.
      else begin
        let h = 1e-6 *. max 1. (abs_float x.(i)) in
        let xp = Array.copy x in
        xp.(i) <- min hi.(i) (x.(i) +. h);
        let h = xp.(i) -. x.(i) in
        if h <= 0. then 0. else (f xp -. fx) /. h
      end) in
  let fx = ref (f x) in
  let g = ref (grad x !fx) in
  let s_hist = ref [] and y_hist = ref [] in
  let evals = ref (1 + n) in
  for _iter = 1 to iters do
    (* two-loop recursion for -H g *)
    let q = Array.copy !g in
    let alphas = ref [] in
    List.iter2 (fun s y ->
      let ys = Array.fold_left (+.) 0.
          (Array.mapi (fun i v -> v *. s.(i)) y) in
      let alpha = if ys = 0. then 0.
        else Array.fold_left (+.) 0.
               (Array.mapi (fun i v -> v *. q.(i)) s) /. ys in
      alphas := alpha :: !alphas;
      for i = 0 to n - 1 do q.(i) <- q.(i) -. alpha *. y.(i) done)
      !s_hist !y_hist;
    let gamma = match !s_hist, !y_hist with
      | s :: _, y :: _ ->
          let ys = Array.fold_left (+.) 0.
              (Array.mapi (fun i v -> v *. s.(i)) y) in
          let yy = Array.fold_left (+.) 0.
              (Array.map (fun v -> v *. v) y) in
          if yy > 0. then ys /. yy else 1.
      | _ -> 1. in
    let r = Array.map (fun v -> gamma *. v) q in
    List.iter2 (fun s y ->
      let alpha = match !alphas with a :: tl ->
        alphas := tl; a | [] -> 0. in
      let ys = Array.fold_left (+.) 0.
          (Array.mapi (fun i v -> v *. s.(i)) y) in
      let beta = if ys = 0. then 0.
        else Array.fold_left (+.) 0.
               (Array.mapi (fun i v -> v *. r.(i)) y) /. ys in
      for i = 0 to n - 1 do
        r.(i) <- r.(i) +. s.(i) *. (alpha -. beta)
      done) (List.rev !s_hist) (List.rev !y_hist);
    let d = Array.map (fun v -> -. v) r in
    (* projected backtracking line search *)
    let step = ref 1. and accepted = ref false in
    let x_new = ref x and f_new = ref !fx in
    while not !accepted && !step > 1e-10 do
      let cand = clamp (Array.mapi (fun i v ->
        v +. !step *. d.(i)) x) in
      let fc = f cand in
      incr evals;
      let dec = Array.fold_left (+.) 0.
          (Array.mapi (fun i v -> v *. (cand.(i) -. x.(i))) !g) in
      if fc <= !fx +. 1e-4 *. dec || fc < !fx then begin
        accepted := true; x_new := cand; f_new := fc
      end else step := !step *. 0.5
    done;
    if !accepted then begin
      let g_new = grad !x_new !f_new in
      evals := !evals + n;
      let s = Array.mapi (fun i v -> v -. x.(i)) !x_new in
      let y = Array.mapi (fun i v -> v -. !g.(i)) g_new in
      let ys = Array.fold_left (+.) 0.
          (Array.mapi (fun i v -> v *. s.(i)) y) in
      if ys > 1e-12 then begin
        s_hist := s :: List.filteri (fun i _ -> i < 9) !s_hist;
        y_hist := y :: List.filteri (fun i _ -> i < 9) !y_hist
      end;
      Array.blit !x_new 0 x 0 n;
      fx := !f_new; g := g_new
    end else begin
      s_hist := []; y_hist := []
    end
  done;
  (x, !fx, !evals)

let fit_params ?landmarks ?(k0 = 0.02) ?(iters = 25)
    ?(w_shade = 0.5) ?(w_lm = 1.) ?(w_overlap = 0.1)
    ?(w_reg = 0.001) views prims =
  let np = List.length prims in
  if np = 0 then invalid_arg "Implicit.fit_params: no prims";
  let prims = Array.of_list prims in
  (* downsampled views *)
  let dviews = List.map (fun v ->
    let f = max 1 (v.w / 64) in
    let w = v.w / f and h = v.h / f in
    let mask = Array.make (w * h) false in
    let bright = Option.map (fun b ->
      Array.init (w * h) (fun i ->
        b.((i / w * f) * v.w + (i mod w * f)))) v.bright in
    for y = 0 to h - 1 do
      for x = 0 to w - 1 do
        mask.(y * w + x) <- v.mask.((y * f) * v.w + x * f)
      done
    done;
    { v with w; h; mask; bright }) views.list in
  let views = { views with list = dviews } in
  (* parameter vector: per prim cx cy cz logrx logry logrz
     bx by bz, plus log k *)
  let dim = np * 9 + 1 in
  let x0 = Array.make dim 0. in
  let lo = Array.make dim 0. and hi = Array.make dim 0. in
  let c0 = views.center and oh = views.ortho_h in
  Array.iteri (fun i p ->
    let o = i * 9 in
    x0.(o) <- p.fp_c.x; x0.(o+1) <- p.fp_c.y;
    x0.(o+2) <- p.fp_c.z;
    x0.(o+3) <- log (max 1e-4 p.fp_r.x);
    x0.(o+4) <- log (max 1e-4 p.fp_r.y);
    x0.(o+5) <- log (max 1e-4 p.fp_r.z);
    x0.(o+6) <- p.fp_b.x; x0.(o+7) <- p.fp_b.y;
    x0.(o+8) <- p.fp_b.z;
    for a = 0 to 2 do
      lo.(o+a) <- [| c0.x; c0.y; c0.z |].(a) -. oh;
      hi.(o+a) <- [| c0.x; c0.y; c0.z |].(a) +. oh;
      lo.(o+3+a) <- log 0.002; hi.(o+3+a) <- log 0.3;
      lo.(o+6+a) <- [| c0.x; c0.y; c0.z |].(a) -. oh;
      hi.(o+6+a) <- [| c0.x; c0.y; c0.z |].(a) +. oh
    done;
    if p.fp_kind <> 2 then
      for a = 0 to 2 do
        lo.(o+6+a) <- x0.(o+6+a); hi.(o+6+a) <- x0.(o+6+a)
      done) prims;
  x0.(dim - 1) <- log k0;
  lo.(dim - 1) <- log 0.001; hi.(dim - 1) <- log 0.1;
  let lm_targets = match landmarks with
    | None -> []
    | Some lm -> List.map snd lm.lm_points in
  let objective k_scale x =
    let k = exp x.(dim - 1) *. k_scale in
    let ps = Array.init np (fun i ->
      let o = i * 9 in
      { prims.(i) with
        fp_c = v3 x.(o) x.(o+1) x.(o+2);
        fp_r = v3 (exp x.(o+3)) (exp x.(o+4)) (exp x.(o+5));
        fp_b = v3 x.(o+6) x.(o+7) x.(o+8) }) in
    let total_loss = ref 0. and nviews = ref 0 in
    List.iter (fun v ->
      if not v.holdout then begin
        incr nviews;
        let px_per_m = float_of_int v.h
                       /. (views.ortho_h *. v.scale) in
        let k_px = max 0.5 (k *. px_per_m) in
        (* projected prim shapes *)
        let shapes = Array.map (fun p ->
          let proj q =
            let (ix, iy, _) = project ~yaw:v.yaw ~pitch:v.pitch
                (sub q views.center) in
            pixel_of views v (ix, iy) in
          let (cx, cy) = proj p.fp_c in
          let a = -. v.yaw *. pi /. 180. and b = v.pitch *. pi /. 180. in
          (* camera x/up axes in world *)
          let ux = v3 (cos a) (-. sin a) 0. in
          let uy = v3 (-. sin b *. sin a) (-. sin b *. cos a)
                      (cos b) in
          let rad u =
            sqrt ((p.fp_r.x *. u.x) ** 2.
                  +. (p.fp_r.y *. u.y) ** 2.
                  +. (p.fp_r.z *. u.z) ** 2.) *. px_per_m in
          let (bx, by) = proj p.fp_b in
          (cx, cy, max 0.5 (rad ux), max 0.5 (rad uy), bx, by,
           p.fp_r.x *. px_per_m)) ps in
        let inter = ref 0. and union = ref 0. in
        (* shade: collect normals+bright inside ref mask *)
        let shade_pts = ref [] in
        for py = 0 to v.h - 1 do
          for px = 0 to v.w - 1 do
            let i = py * v.w + px in
            let fx = float_of_int px +. 0.5
            and fy = float_of_int py +. 0.5 in
            let d = ref 1e30 and best_n = ref (0., 0., 1.) in
            Array.iteri (fun pi p ->
              let (cx, cy, rx, ry, bx, by, rr) = shapes.(pi) in
              let (dp, nrm) =
                if p.fp_kind = 2 then begin
                  let abx = bx -. cx and aby = by -. cy in
                  let l2 = abx *. abx +. aby *. aby in
                  let t = if l2 <= 0. then 0.
                    else max 0. (min 1.
                      (((fx -. cx) *. abx +. (fy -. cy) *. aby)
                       /. l2)) in
                  let qx = cx +. t *. abx and qy = cy +. t *. aby in
                  let dx = fx -. qx and dy = fy -. qy in
                  let dist = sqrt (dx *. dx +. dy *. dy) in
                  let nz = sqrt (max 0. (1. -. (dist /. rr) ** 2.)) in
                  (dist -. rr,
                   (dx /. rr, -. dy /. rr, nz))
                end else begin
                  let dx = fx -. cx and dy = fy -. cy in
                  let q = (dx /. rx) ** 2. +. (dy /. ry) ** 2. in
                  let nz = sqrt (max 0. (1. -. q)) in
                  ((sqrt q -. 1.) *. min rx ry,
                   (dx /. (rx *. rx) *. min rx ry,
                    -. dy /. (ry *. ry) *. min rx ry, nz))
                end in
              if p.fp_sign > 0. then begin
                let nd = Sculpt.smin k_px !d dp in
                if dp < !d then best_n := nrm;
                d := nd
              end else
                d := Sculpt.smax k_px !d (-. dp)) ps;
            let soft = 1. /. (1. +. exp (!d /. max 1. k_px)) in
            let y = if v.mask.(i) then 1. else 0. in
            inter := !inter +. soft *. y;
            union := !union +. soft +. y -. soft *. y;
            (match v.bright with
             | Some bright when v.mask.(i) && soft > 0.5 ->
                 shade_pts := (px, py, !best_n, bright.(i))
                              :: !shade_pts
             | _ -> ())
          done
        done;
        let iou_loss =
          if !union <= 0. then 0. else 1. -. !inter /. !union in
        (* shade loss: SH refit + gradient consistency *)
        let shade_l = ref 0. in
        (match v.bright with
         | Some bright when List.length !shade_pts > 50 ->
             let ata = Array.make_matrix 9 9 0. in
             let atb = Array.make 9 0. in
             List.iter (fun (_, _, (nx, ny, nz), br) ->
               let l = sqrt (nx*.nx +. ny*.ny +. nz*.nz) in
               if l > 1e-9 then begin
                 let basis = sh_basis (nx/.l) (ny/.l) (nz/.l) in
                 for a = 0 to 8 do
                   atb.(a) <- atb.(a) +. basis.(a) *. br;
                   for b = 0 to 8 do
                     ata.(a).(b) <- ata.(a).(b)
                                    +. basis.(a) *. basis.(b)
                   done
                 done
               end) !shade_pts;
             for a = 0 to 8 do
               ata.(a).(a) <- ata.(a).(a) +. 1e-6
                              *. max 1. ata.(a).(a)
             done;
             let coeff = solve_linear ata atb in
             let pred = Array.make (v.w * v.h) 0. in
             let inside = Array.make (v.w * v.h) false in
             List.iter (fun (px, py, (nx, ny, nz), _) ->
               let l = sqrt (nx*.nx +. ny*.ny +. nz*.nz) in
               if l > 1e-9 then begin
                 let basis = sh_basis (nx/.l) (ny/.l) (nz/.l) in
                 let s = ref 0. in
                 for a = 0 to 8 do
                   s := !s +. coeff.(a) *. basis.(a)
                 done;
                 pred.(py * v.w + px) <- !s;
                 inside.(py * v.w + px) <- true
               end) !shade_pts;
             let gn = ref 0. and gd = ref 0. in
             for py = 1 to v.h - 2 do
               for px = 1 to v.w - 2 do
                 let i = py * v.w + px in
                 if inside.(i) && inside.(i-1) && inside.(i+1)
                    && inside.(i-v.w) && inside.(i+v.w) then begin
                   let gax = bright.(i+1) -. bright.(i-1) in
                   let gay = bright.(i+v.w) -. bright.(i-v.w) in
                   let gbx = pred.(i+1) -. pred.(i-1) in
                   let gby = pred.(i+v.w) -. pred.(i-v.w) in
                   let la = sqrt (gax*.gax +. gay*.gay) in
                   let lb = sqrt (gbx*.gbx +. gby*.gby) in
                   if la > 1e-4 && lb > 1e-4 then begin
                     let wgt = min la lb in
                     gn := !gn +. wgt
                           *. (gax*.gbx +. gay*.gby) /. (la *. lb);
                     gd := !gd +. wgt
                   end
                 end
               done
             done;
             shade_l := if !gd > 0. then 1. -. !gn /. !gd else 0.
         | _ -> ());
        total_loss := !total_loss +. iou_loss
                      +. w_shade *. !shade_l
      end) views.list;
    let loss = ref (!total_loss /. float_of_int (max 1 !nviews)) in
    (* landmark centre targets *)
    List.iteri (fun i target ->
      if i < np then begin
        let d = sub ps.(i).fp_c target in
        loss := !loss +. w_lm *. (d.x*.d.x +. d.y*.d.y +. d.z*.d.z)
                /. (oh *. oh)
      end) lm_targets;
    (* deep-overlap penalty *)
    for i = 0 to np - 1 do
      for j = i + 1 to np - 1 do
        if ps.(i).fp_sign > 0. && ps.(j).fp_sign > 0. then begin
          let ri = max ps.(i).fp_r.x
              (max ps.(i).fp_r.y ps.(i).fp_r.z) in
          let rj = max ps.(j).fp_r.x
              (max ps.(j).fp_r.y ps.(j).fp_r.z) in
          let dist = len (sub ps.(i).fp_c ps.(j).fp_c) in
          let thresh = 0.5 *. (ri +. rj) in
          if dist < thresh then
            loss := !loss +. w_overlap
                    *. ((thresh -. dist) /. oh) ** 2.
        end
      done
    done;
    (* regularisation toward initial params *)
    let reg = ref 0. in
    for i = 0 to dim - 1 do
      reg := !reg +. ((x.(i) -. x0.(i)) /. oh) ** 2.
    done;
    !loss +. w_reg *. !reg in
  let x = ref x0 and evals = ref 0 and stages = ref [] in
  List.iter (fun k_scale ->
    let (x', fx, ev) = lbfgsb ~f:(objective k_scale) ~x0:!x
        ~lo ~hi ~iters in
    x := x'; evals := !evals + ev;
    stages := (k_scale, fx) :: !stages) [1.; 0.5; 0.25];
  let k_final = exp !x.(dim - 1) *. 0.25 in
  let fitted = Array.init np (fun i ->
    let o = i * 9 in
    { prims.(i) with
      fp_c = v3 !x.(o) !x.(o+1) !x.(o+2);
      fp_r = v3 (exp !x.(o+3)) (exp !x.(o+4)) (exp !x.(o+5));
      fp_b = v3 !x.(o+6) !x.(o+7) !x.(o+8) }) in
  let report = Printf.sprintf
    "fit_params: prims %d loss %.4f (k stages %s) k %.4f evals %d"
    np (objective 0.25 !x)
    (String.concat " "
       (List.rev_map (fun (ks, fx) ->
          Printf.sprintf "%.2f:%.4f" ks fx) !stages))
    k_final !evals in
  (Array.to_list fitted, k_final, report)

let tree_of_fit_prims prims k =
  let prim_tree p =
    match p.fp_kind with
    | 2 -> Prim (Capsule (p.fp_c, p.fp_b, p.fp_r.x))
    | 1 -> Prim (Ellipsoid (p.fp_c, p.fp_r))
    | 3 -> Prim (Box (p.fp_c, p.fp_r))
    | _ -> Prim (Sphere (p.fp_c, p.fp_r.x)) in
  let pos = List.filter (fun p -> p.fp_sign > 0.) prims in
  let neg = List.filter (fun p -> p.fp_sign <= 0.) prims in
  let base = match pos with
    | [] -> Prim (Sphere (zero, 0.001))
    | [p] -> prim_tree p
    | _ -> Smin (k, List.map prim_tree pos) in
  List.fold_left (fun acc p ->
    Smax (k, acc, prim_tree p)) base neg

(* ================= composite score =================
   Weights: silhouette IoU 20%, mask Chamfer 15%, landmark
   reprojection 30% (geometry primary), region gradient
   15%, region NCC 10%, region SSIM 10%.  Each term is
   normalised to [0,1]; missing terms are dropped and the
   remaining weights renormalised, with the dropped terms
   named in the report (never silently scored 0 or 1).
   Train and holdout are reported separately.  Cameras are
   frozen as loaded: mv_score never re-aligns. *)

let mask_chamfer a b w h =
  (* symmetric chamfer (px) between mask boundary sets via
     two-pass distance transform *)
  let boundary m =
    Array.init (w * h) (fun i ->
      if not m.(i) then false
      else begin
        let x = i mod w and y = i / w in
        (x = 0 || not m.(i-1)) || (x = w-1 || not m.(i+1))
        || (y = 0 || not m.(i-w)) || (y = h-1 || not m.(i+w))
      end) in
  let dt src =
    let d = Array.make (w * h) 1e9 in
    for i = 0 to w * h - 1 do if src.(i) then d.(i) <- 0. done;
    for y = 0 to h - 1 do
      for x = 0 to w - 1 do
        let i = y * w + x in
        if x > 0 then d.(i) <- min d.(i) (d.(i-1) +. 1.);
        if y > 0 then d.(i) <- min d.(i) (d.(i-w) +. 1.);
        if x > 0 && y > 0 then
          d.(i) <- min d.(i) (d.(i-w-1) +. 1.41421);
        if x < w-1 && y > 0 then
          d.(i) <- min d.(i) (d.(i-w+1) +. 1.41421)
      done
    done;
    for y = h - 1 downto 0 do
      for x = w - 1 downto 0 do
        let i = y * w + x in
        if x < w-1 then d.(i) <- min d.(i) (d.(i+1) +. 1.);
        if y < h-1 then d.(i) <- min d.(i) (d.(i+w) +. 1.);
        if x < w-1 && y < h-1 then
          d.(i) <- min d.(i) (d.(i+w+1) +. 1.41421);
        if x > 0 && y < h-1 then
          d.(i) <- min d.(i) (d.(i+w-1) +. 1.41421)
      done
    done;
    d in
  let ba = boundary a and bb = boundary b in
  let na = Array.fold_left (fun n v -> if v then n+1 else n) 0 ba in
  let nb = Array.fold_left (fun n v -> if v then n+1 else n) 0 bb in
  if na = 0 || nb = 0 then nan
  else begin
    let da = dt ba and db = dt bb in
    let sa = ref 0. and sb = ref 0. in
    for i = 0 to w * h - 1 do
      if bb.(i) then sa := !sa +. da.(i);
      if ba.(i) then sb := !sb +. db.(i)
    done;
    (!sa /. float_of_int nb +. !sb /. float_of_int na) /. 2.
  end

(* landmark geometry score + directional offsets.
   Returns (score option, report lines).  Confidence below
   0.5 observations are dropped; reprojection outliers
   beyond 3*MAD are dropped and named; if more than half
   are dropped the landmark term is invalid (None). *)
let landmark_score views lm =
  let lines = ref [] in
  let score = ref None in
  if lm.lm_obs <> [] then begin
    let errs = List.filter_map (fun (vi, name, ox, oy) ->
      match List.nth_opt views.list vi,
            List.assoc_opt name lm.lm_points with
      | Some v, Some p ->
          let (ix, iy, _) = project ~yaw:v.yaw ~pitch:v.pitch
              (sub p views.center) in
          let (px, py) = pixel_of views v (ix, iy) in
          let dx = px -. ox and dy = py -. oy in
          Some (vi, name, dx, dy, sqrt (dx*.dx +. dy*.dy), v)
      | _ -> None) lm.lm_obs in
    let sorted = List.sort compare
        (List.map (fun (_,_,_,_,e,_) -> e) errs) in
    let med = match sorted with
      | [] -> 0.
      | _ -> List.nth sorted (List.length sorted / 2) in
    let devs = List.sort compare
        (List.map (fun e -> abs_float (e -. med)) sorted) in
    let mad = match devs with
      | [] -> 0.
      | _ -> List.nth devs (List.length devs / 2) in
    let thresh = med +. 3. *. max mad 1. in
    let kept, dropped = List.partition
        (fun (_,_,_,_,e,_) -> e <= thresh) errs in
    List.iter (fun (vi, name, _, _, e, _) ->
      lines := Printf.sprintf
        "landmark outlier dropped: view %d %s err %.1fpx"
        vi name e :: !lines) dropped;
    if errs = [] || List.length dropped * 2 > List.length errs
    then lines := "landmarks: INVALID (majority outliers or \
                   no usable observations)" :: !lines
    else begin
      let se = List.fold_left (fun a (_,_,_,_,e,_) ->
        a +. e *. e) 0. kept in
      let rmse = sqrt (se /. float_of_int (List.length kept)) in
      let mean_dx = List.fold_left (fun a (_,_,dx,_,_,_) ->
        a +. dx) 0. kept /. float_of_int (List.length kept) in
      let mean_dy = List.fold_left (fun a (_,_,_,dy,_,_) ->
        a +. dy) 0. kept /. float_of_int (List.length kept) in
      let px_m = match kept with
        | (_,_,_,_,_,v) :: _ ->
            views.ortho_h *. v.scale /. float_of_int v.h
        | [] -> 0. in
      lines := Printf.sprintf
        "landmarks: reproj RMSE %.2fpx offset dx %+.2fpx \
         (%+.1fmm) dy %+.2fpx (%+.1fmm) n %d"
        rmse mean_dx (mean_dx *. px_m *. 1000.)
        mean_dy (-. mean_dy *. px_m *. 1000.)
        (List.length kept) :: !lines;
      score := Some (exp (-. rmse /. 10.))
    end
  end else if lm.lm_reference <> [] && lm.lm_model <> [] then begin
    let dists = List.filter_map (fun (n, r) ->
      match List.assoc_opt n lm.lm_model with
      | Some m -> Some (n, sub m r)
      | None -> None) lm.lm_reference in
    if dists <> [] then begin
      let mean_d = List.fold_left (fun a (_, d) ->
        a +. len d) 0. dists /. float_of_int (List.length dists) in
      let mean_dz = List.fold_left (fun a (_, d) ->
        a +. d.z) 0. dists /. float_of_int (List.length dists) in
      lines := Printf.sprintf
        "landmarks: mean dist %.1fmm mean dz %+.1fmm n %d"
        (mean_d *. 1000.) (mean_dz *. 1000.)
        (List.length dists) :: !lines;
      score := Some (exp (-. mean_d *. 1000. /. 10.))
    end
  end;
  (!score, List.rev !lines)

let composite_report views tris (m : Mesh.mesh) landmarks =
  let subset ho =
    let vs = List.filter (fun v -> v.holdout = ho) views.list in
    if vs = [] then None
    else begin
      let sils = List.map (fun v ->
        (v, silhouette views v tris)) vs in
      let ious = List.map (fun (v, sil) -> iou v.mask sil) sils in
      let iou_m = List.fold_left (+.) 0. ious
                  /. float_of_int (List.length ious) in
      let chs = List.filter_map (fun (v, sil) ->
        let c = mask_chamfer v.mask sil v.w v.h in
        if c = c then Some c else None) sils in
      let chamfer = match chs with
        | [] -> nan
        | _ -> List.fold_left (+.) 0. chs
               /. float_of_int (List.length chs) in
      let met = shade_score ?landmarks ~only_holdout:ho
          views m in
      let region_mean f global =
        match met.sh_regions with
        | [] -> if global = global then Some global else None
        | rs -> Some (List.fold_left (fun a r -> a +. f r) 0. rs
                      /. float_of_int (List.length rs)) in
      let grad = if met.sh_grad = met.sh_grad
        then region_mean (fun (_, _, g, _) -> g) met.sh_grad
        else None in
      let ncc = if met.sh_ncc = met.sh_ncc
        then region_mean (fun (_, n, _, _) -> n) met.sh_ncc
        else None in
      (* SSIM only global; region SSIM approximated by global *)
      let ssim = if met.sh_ssim = met.sh_ssim
        then Some met.sh_ssim else None in
      let lm_score = match landmarks with
        | None -> None
        | Some lm -> fst (landmark_score views lm) in
      let terms = [
        ("iou", 0.20, Some iou_m);
        ("chamfer", 0.15,
         if chamfer = chamfer
         then Some (1. /. (1. +. chamfer /. 5.)) else None);
        ("keypoint", 0.30, lm_score);
        ("grad", 0.15, grad);
        ("ncc", 0.10, ncc);
        ("ssim", 0.10, ssim);
      ] in
      let wsum = List.fold_left (fun a (_, w, v) ->
        match v with Some _ -> a +. w | None -> a) 0. terms in
      let total = List.fold_left (fun a (_, w, v) ->
        match v with Some x -> a +. w *. max 0. (min 1. x)
        | None -> a) 0. terms in
      let missing = List.filter_map (fun (n, _, v) ->
        match v with None -> Some n | Some _ -> None) terms in
      Some (Printf.sprintf
        "composite %s: %.4f (iou %.4f chamfer %s keypoint %s \
         grad %s ncc %s ssim %s%s)"
        (if ho then "holdout" else "train")
        (if wsum > 0. then total /. wsum else nan)
        iou_m
        (if chamfer = chamfer
         then Printf.sprintf "%.2fpx" chamfer else "n/a")
        (match lm_score with Some x ->
           Printf.sprintf "%.4f" x | None -> "n/a")
        (match grad with Some x ->
           Printf.sprintf "%.4f" x | None -> "n/a")
        (match ncc with Some x ->
           Printf.sprintf "%.4f" x | None -> "n/a")
        (match ssim with Some x ->
           Printf.sprintf "%.4f" x | None -> "n/a")
        (match missing with
         | [] -> ""
         | ms -> "; missing " ^ String.concat "," ms
                 ^ " (weights renormalised)"))
    end in
  List.filter_map (fun x -> x) [subset false; subset true]
