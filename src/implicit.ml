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

(* lower bound on |sdf| outside a bbox (0 inside) *)
let bbox_lb (lo, hi) q =
  let dx = max (lo.x -. q.x) (q.x -. hi.x) in
  let dy = max (lo.y -. q.y) (q.y -. hi.y) in
  let dz = max (lo.z -. q.z) (q.z -. hi.z) in
  let dx = max dx 0. and dy = max dy 0. and dz = max dz 0. in
  sqrt (dx *. dx +. dy *. dy +. dz *. dz)

(* ---- BVH over the prim leaves of a union/smin ---- *)

type bvh = {
  prims : prim array;
  (* nodes: bbox, left, right/start, count (count>0 leaf) *)
  nodes : ((v3 * v3) * int * int * int) array;
  order : int array;
}

let bvh_build prims =
  let n = Array.length prims in
  let order = Array.init n (fun i -> i) in
  let nodes = Array.make (2 * n + 2)
      ((zero, zero), -1, 0, 0) in
  let nn = ref 0 in
  let centre p =
    let (lo, hi) = prim_bbox p in mul (add lo hi) 0.5 in
  let rec build start count =
    let lo = ref (v3 1e30 1e30 1e30)
    and hi = ref (v3 (-1e30) (-1e30) (-1e30)) in
    for i = start to start + count - 1 do
      let (l, h) = prim_bbox prims.(order.(i)) in
      lo := vmin !lo l; hi := vmax !hi h
    done;
    let idx = !nn in incr nn;
    nodes.(idx) <- ((!lo, !hi), -1, start, count);
    if count > 8 then begin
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
      let half = count / 2 in
      let left = build start half in
      let right = build (start + half) (count - half) in
      nodes.(idx) <- ((!lo, !hi), left, right, 0)
    end;
    idx in
  if n > 0 then ignore (build 0 n);
  { prims; nodes; order }

(* min sdf over prims, pruned: a subtree whose bbox lower
   bound already exceeds the best sdf cannot win (sdf of a
   prim outside its bbox is >= the bbox distance). *)
let bvh_min b q =
  let best = ref 1e30 in
  if Array.length b.prims > 0 then begin
    let stack = Array.make 256 0 in
    let sp = ref 1 in
    stack.(0) <- 0;
    while !sp > 0 do
      decr sp;
      let (bb, left, right, count) = b.nodes.(stack.(!sp)) in
      if bbox_lb bb q < !best then begin
        if count > 0 then begin
          for i = right to right + count - 1 do
            let p = b.prims.(b.order.(i)) in
            if bbox_lb (prim_bbox p) q < !best then begin
              let d = prim_sdf p q in
              if d < !best then best := d
            end
          done
        end else begin
          stack.(!sp) <- left;
          stack.(!sp + 1) <- right;
          sp := !sp + 2
        end
      end
    done
  end;
  !best

let rec flatten_prims acc = function
  | Prim p -> p :: acc
  | Union ts -> List.fold_left flatten_prims acc ts
  | _ -> acc

(* compiled tree: union/smin subtrees of pure prims get a BVH *)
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
      let prims = flatten_prims [] (Union ts) in
      let others = List.filter (function
        | Prim _ | Union _ -> false | _ -> true) ts in
      (match prims, others with
       | [], _ -> CUnion (List.map compile ts)
       | _, [] -> CUnionBvh (bvh_build (Array.of_list prims))
       | _, _ -> CUnion (CUnionBvh (bvh_build (Array.of_list prims))
                         :: List.map compile others))
  | Smin (k, ts) ->
      let prims = flatten_prims [] (Union ts) in
      let others = List.filter (function
        | Prim _ | Union _ -> false | _ -> true) ts in
      (match prims, others with
       | _, [] when prims <> [] ->
           CSminBvh (k, bvh_build (Array.of_list prims))
       | _ -> CSmin (k, List.map compile ts))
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
  | CSminBvh (k, b) ->
      (* smooth-min over many prims: exact fold would visit
         all; prune prims whose sdf exceeds best + k (they
         cannot move the smin), via the BVH bound *)
      let best = ref 1e30 in
      if Array.length b.prims > 0 then begin
        let stack = Array.make 256 0 in
        let sp = ref 1 in
        stack.(0) <- 0;
        while !sp > 0 do
          decr sp;
          let (bb, left, right, count) = b.nodes.(stack.(!sp)) in
          if bbox_lb bb q < !best +. k then begin
            if count > 0 then begin
              for i = right to right + count - 1 do
                let p = b.prims.(b.order.(i)) in
                if bbox_lb (prim_bbox p) q < !best +. k then begin
                  let d = prim_sdf p q in
                  best := if !best >= 1e29 then d
                          else Sculpt.smin k !best d
                end
              done
            end else begin
              stack.(!sp) <- left;
              stack.(!sp + 1) <- right;
              sp := !sp + 2
            end
          end
        done
      end;
      !best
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
  let a = yaw *. pi /. 180. and b = pitch *. pi /. 180. in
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

(* rasterise triangle soup silhouette into a bool mask *)
let silhouette views v tris =
  let out = Array.make (v.w * v.h) false in
  let n = Array.length tris / 9 in
  for t = 0 to n - 1 do
    let pts = Array.init 3 (fun j ->
      let q = sub (v3 tris.(t * 9 + j * 3)
                      tris.(t * 9 + j * 3 + 1)
                      tris.(t * 9 + j * 3 + 2)) views.center in
      let (ix, iy, _) = project ~yaw:v.yaw ~pitch:v.pitch q in
      pixel_of views v (ix, iy)) in
    let (x0, y0) = pts.(0) and (x1, y1) = pts.(1)
    and (x2, y2) = pts.(2) in
    let minx = max 0 (int_of_float (floor (min x0 (min x1 x2)))) in
    let maxx = min (v.w - 1)
        (int_of_float (ceil (max x0 (max x1 x2)))) in
    let miny = max 0 (int_of_float (floor (min y0 (min y1 y2)))) in
    let maxy = min (v.h - 1)
        (int_of_float (ceil (max y0 (max y1 y2)))) in
    let den = (y1 -. y2) *. (x0 -. x2) +. (x2 -. x1) *. (y0 -. y2) in
    if abs_float den > 1e-12 then
      for py = miny to maxy do
        for px = minx to maxx do
          let fx = float_of_int px +. 0.5
          and fy = float_of_int py +. 0.5 in
          let a = ((y1 -. y2) *. (fx -. x2)
                   +. (x2 -. x1) *. (fy -. y2)) /. den in
          let b = ((y2 -. y0) *. (fx -. x2)
                   +. (x0 -. x2) *. (fy -. y2)) /. den in
          let c = 1. -. a -. b in
          if a >= 0. && b >= 0. && c >= 0. then
            out.(py * v.w + px) <- true
        done
      done
  done;
  out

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
    ?(dscale = 1.) ?(dtx = 0.) ?(dty = 0.) () =
  let train = ref 0. and ntr = ref 0
  and hold = ref 0. and nho = ref 0 in
  List.iter (fun v ->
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
let align views tris =
  let best = ref (0., 0., 1., 0., 0.) and best_s = ref (-1.) in
  let try_cand (dyaw, dpitch, dscale, dtx, dty) =
    let (s, _) = score_tris views tris ~dyaw ~dpitch ~dscale
        ~dtx ~dty () in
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
  (!best, !best_s)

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
      let lum =
        if chans = 1 then Char.code data.[o]
        else (Char.code data.[o] + Char.code data.[o + bytes_per]
              + Char.code data.[o + 2 * bytes_per]) / 3 in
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
  let view_of obj =
    let yaw = find_num_after obj "yaw" 0. in
    let pitch = find_num_after obj "pitch" 0. in
    let scale = find_num_after obj "scale" 1. in
    let tx = find_num_after obj "tx" 0. in
    let ty = find_num_after obj "ty" 0. in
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
    let (w, h, mask) =
      match find_str_after obj "mask" with
      | Some rel ->
          let p = if Filename.is_relative rel
                  then Filename.concat dir rel else rel in
          load_pnm p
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
               (w, h, mask)) in
    let bright =
      match find_str_after obj "image" with
      | Some rel ->
          let p = if Filename.is_relative rel
                  then Filename.concat dir rel else rel in
          let (iw, ih, _, lum) = load_pnm_lum p in
          if iw = w && ih = h then Some lum
          else invalid_arg
            "Implicit.load_views: image size != mask size"
      | None -> None in
    let light = vec_after obj "light" in
    { yaw; pitch; scale; tx; ty; mask; w; h; holdout;
      bright; light } in
  let list = List.rev_map view_of !objs in
  if list = [] then invalid_arg "Implicit.load_views: no views";
  { ortho_h; center;
    albedo = find_num_after text "albedo" 1.; list }

(* ================= csg_fit (P0-2) ================= *)

(* Greedy sphere/box CSG fit against the masks:
   1. visual hull on a voxel grid (train views only),
   2. greedy add spheres (centre = uncovered voxel weighted
      by distance-to-boundary^2, radius = dist * 0.9/1/1.2,
      best voxel-IoU gain wins; only non-decreasing IoU),
   3. every 10 spheres try a subtractive box over the excess
      region; fine phase allows subtractive spheres.
   Returns the implicit tree and a report line. *)
let csg_fit views ~cell ~max_spheres ~min_radius =
  let train = List.filter (fun v -> not v.holdout) views.list in
  if train = [] then invalid_arg "Implicit.csg_fit: no train views";
  let half = views.ortho_h *. 0.5 in
  let n = max 8 (int_of_float (ceil (views.ortho_h /. cell))) in
  if n > 220 then
    invalid_arg "Implicit.csg_fit: cell too small for ortho_h";
  let total = n * n * n in
  let idx x y z = (z * n + y) * n + x in
  let wx x = views.center.x -. half +. (float_of_int x +. 0.5) *. cell in
  let wy y = views.center.y -. half +. (float_of_int y +. 0.5) *. cell in
  let wz z = views.center.z -. half +. (float_of_int z +. 0.5) *. cell in
  let world x y z = v3 (wx x) (wy y) (wz z) in
  (* per-view projection coefficients, inlined in the hull
     loop: px = (ca*qx - sa*qy + tx) * k + w/2,
     py = h/2 - (sb*(sa*qx+ca*qy) + cb*qz + ty) * k *)
  let vcoef = Array.of_list (List.map (fun v ->
    let a = v.yaw *. pi /. 180. and b = v.pitch *. pi /. 180. in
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
        let inside = ref true and vi = ref 0 in
        while !inside && !vi < nv do
          let (ca, sa, sb, cb, k, ox, oy, w, h, mask) =
            vcoef.(!vi) in
          let px = int_of_float (floor
            ((ca *. qx -. sa *. qy) *. k +. ox)) in
          let py = int_of_float (floor
            (oy -. (sb *. (sa *. qx +. ca *. qy) +. cb *. qz) *. k)) in
          if px < 0 || px >= w || py < 0 || py >= h
             || not mask.(py * w + px)
          then inside := false;
          incr vi
        done;
        if !inside then begin
          let i = idx x y z in
          hull.(i) <- true;
          hull_list.(!hull_count) <- i;
          incr hull_count
        end
      done
    done
  done;
  let hull_count = !hull_count in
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
  let spheres = ref [] and subs = ref [] in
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
    List.iter (fun i ->
      let x = i mod n and y = (i / n) mod n and z = i / (n * n) in
      let c = world x y z in
      let d = dist.(i) *. cell in
      List.iter (fun f ->
        let r = max min_radius (d *. f) in
        let s = eval_add c r in
        if s -. !cur > !best_gain then begin
          best_gain := s -. !cur;
          best_op := Some (c, r)
        end) [0.7; 0.9; 1.0; 1.2]) !cands;
    match !best_op with
    | None -> incr stall
    | Some (c, r) ->
        apply_add c r;
        spheres := Prim (Sphere (c, r)) :: !spheres;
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
              subs := Prim (Box (centre, hext)) :: !subs;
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
        subs := Prim (Sphere (c, r)) :: !subs
      end
    end
  done;
  let tree =
    let base = Union (List.rev !spheres) in
    List.fold_left (fun acc s -> Sub (acc, s)) base (List.rev !subs) in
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
  (tree, Printf.sprintf
     "csg_fit: %d spheres, %d subtractive, hull %d voxels, \
      voxel IoU %.4f, silhouette train %.4f holdout %.4f"
     (List.length !spheres) (List.length !subs) hull_count
     !cur tr ho)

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
      let a = v.yaw *. pi /. 180. and b = v.pitch *. pi /. 180. in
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
  let ns = Array.make (Array.length m.Mesh.verts) zero in
  List.iter (fun f ->
    let nrm = Mesh.face_normal m f in
    List.iter (fun i -> ns.(i) <- add ns.(i) nrm) f) m.Mesh.faces;
  let ns = Array.map norm ns in
  let acc = ref 0. and cnt = ref 0 in
  List.iter (fun v ->
    match v.bright, light_world v with
    | Some bright, Some lw when not v.holdout ->
        Array.iteri (fun i q ->
          let (ix, iy, _) = project ~yaw:v.yaw ~pitch:v.pitch
              (sub q views.center) in
          let (px, py) = pixel_of views v (ix, iy) in
          let (pxi, pyi) = (int_of_float (floor px),
                            int_of_float (floor py)) in
          if pxi >= 0 && pxi < v.w && pyi >= 0 && pyi < v.h
             && v.mask.(pyi * v.w + pxi) then begin
            let pred = views.albedo *. max 0. (dot ns.(i) lw) in
            let d = bright.(pyi * v.w + pxi) -. pred in
            acc := !acc +. d *. d; incr cnt
          end) m.Mesh.verts
    | _ -> ()) views.list;
  if !cnt = 0 then 0. else sqrt (!acc /. float_of_int !cnt)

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
            let a = v.yaw *. pi /. 180. in
            let view_dir = v3 (sin a) (-. cos a) 0. in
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
