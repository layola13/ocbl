(* Clay sculpting modelling mode: signed-distance field on a
   regular grid with add / subtract / smooth / pinch brushes,
   metaball (smooth-min) blending, and isosurface extraction
   to a triangle mesh (naive surface nets, the marching-cubes
   family: one vertex per sign-changing cell, quads across
   sign-changing edges -- watertight for closed fields).
   Pure OCaml; the mesh output is a flat xyz triangle soup
   compatible with Calibrate.project_ortho / project_to_surface
   so a sculpt can be scored against reference contours. *)

type field = {
  nx : int; ny : int; nz : int;
  origin : float * float * float;
  cell : float;                 (* grid spacing, world units *)
  d : float array;              (* signed distance, <0 inside *)
}

let make ~nx ~ny ~nz ~origin ~cell =
  { nx; ny; nz; origin; cell;
    d = Array.make (nx * ny * nz) 1e9 }

let index f x y z = (z * f.ny + y) * f.nx + x
let in_bounds f x y z =
  x >= 0 && x < f.nx && y >= 0 && y < f.ny && z >= 0 && z < f.nz
let get f x y z =
  if in_bounds f x y z then f.d.(index f x y z) else 1e9
let world f x y z =
  let (ox, oy, oz) = f.origin in
  (ox +. float_of_int x *. f.cell,
   oy +. float_of_int y *. f.cell,
   oz +. float_of_int z *. f.cell)

(* initialise from an analytic SDF *)
let init_sdf f sdf =
  for z = 0 to f.nz - 1 do
    for y = 0 to f.ny - 1 do
      for x = 0 to f.nx - 1 do
        f.d.(index f x y z) <- sdf (world f x y z)
      done
    done
  done

let sdf_sphere (cx, cy, cz) r (x, y, z) =
  sqrt ((x -. cx) ** 2. +. (y -. cy) ** 2. +. (z -. cz) ** 2.) -. r

let sdf_box (cx, cy, cz) (hx, hy, hz) (x, y, z) =
  let dx = abs_float (x -. cx) -. hx in
  let dy = abs_float (y -. cy) -. hy in
  let dz = abs_float (z -. cz) -. hz in
  let ox = max dx 0. and oy = max dy 0. and oz = max dz 0. in
  sqrt (ox *. ox +. oy *. oy +. oz *. oz)
  +. min (max dx (max dy dz)) 0.

(* polynomial smooth-min (metaball blend), k = blend radius *)
let smin k a b =
  if k <= 0. then min a b
  else begin
    let h = max 0. (min 1. (0.5 +. 0.5 *. (b -. a) /. k)) in
    b *. (1. -. h) +. a *. h -. k *. h *. (1. -. h)
  end
let smax k a b = -. smin k (-. a) (-. b)

(* exponential smooth-min (LogSumExp): infinitely smooth,
   bulges more than the polynomial form at the same k *)
let smin_exp k a b =
  if k <= 0. then min a b
  else begin
    let m = min a b in
    m -. k *. log (exp (-. (a -. m) /. k)
                   +. exp (-. (b -. m) /. k))
  end
let smax_exp k a b = -. smin_exp k (-. a) (-. b)

type brush =
  | Add of float        (* blend radius k *)
  | Subtract of float
  | Smooth of float     (* strength 0..1 *)
  | Pinch of float      (* strength: pull surface to centre *)

(* Apply a spherical brush at [centre] with [radius].
   Falloff is smoothstep over the brush radius; strength
   scales the edit.  Add/subtract union/difference the field
   with the brush sphere via smooth-min/max (metaball clay);
   smooth relaxes toward the 6-neighbour average; pinch
   contracts the field toward the brush centre plane,
   sharpening a crease. *)
let apply_brush f brush ~centre:(cx, cy, cz) ~radius ~strength =
  let (ox, oy, oz) = f.origin in
  let gx = (cx -. ox) /. f.cell and gy = (cy -. oy) /. f.cell
  and gz = (cz -. oz) /. f.cell in
  let gr = radius /. f.cell in
  let x0 = max 0 (int_of_float (floor (gx -. gr))) in
  let x1 = min (f.nx - 1) (int_of_float (ceil (gx +. gr))) in
  let y0 = max 0 (int_of_float (floor (gy -. gr))) in
  let y1 = min (f.ny - 1) (int_of_float (ceil (gy +. gr))) in
  let z0 = max 0 (int_of_float (floor (gz -. gr))) in
  let z1 = min (f.nz - 1) (int_of_float (ceil (gz +. gr))) in
  (* smooth reads the pre-edit field *)
  let src = match brush with Smooth _ -> Array.copy f.d | _ -> f.d in
  let sget x y z =
    if in_bounds f x y z then src.(index f x y z) else 1e9 in
  for z = z0 to z1 do
    for y = y0 to y1 do
      for x = x0 to x1 do
        let (wx, wy, wz) = world f x y z in
        let dist = sqrt ((wx -. cx) ** 2. +. (wy -. cy) ** 2.
                         +. (wz -. cz) ** 2.) in
        if dist < radius then begin
          let u = dist /. radius in
          let fall = strength *. (1. -. u *. u) *. (1. -. u *. u) in
          let i = index f x y z in
          let cur = f.d.(i) in
          f.d.(i) <- (match brush with
            | Add k ->
              let sphere = dist -. radius *. 0.85 in
              let target = smin k cur sphere in
              cur +. fall *. (target -. cur)
            | Subtract k ->
              let sphere = dist -. radius *. 0.85 in
              let target = smax k cur (-. sphere) in
              cur +. fall *. (target -. cur)
            | Smooth _ ->
              let avg = (sget (x-1) y z +. sget (x+1) y z
                         +. sget x (y-1) z +. sget x (y+1) z
                         +. sget x y (z-1) +. sget x y (z+1)) /. 6. in
              cur +. fall *. (avg -. cur)
            | Pinch _ ->
              (* pull the zero set toward the centre: deepen
                 inside near centre, raise outside *)
              cur +. fall *. (dist -. radius *. 0.5) *. 0.8)
        end
      done
    done
  done

(* ---------- isosurface extraction (surface nets) ---------- *)

(* Returns flat xyz triangle soup (9 floats/tri) of the
   zero level set.  One vertex per sign-changing cell at the
   centroid of its edge crossings; quads join the four cells
   around each sign-changing grid edge, wound outward. *)
let extract_mesh f =
  let cx = f.nx - 1 and cy = f.ny - 1 and cz = f.nz - 1 in
  if cx < 1 || cy < 1 || cz < 1 then [||]
  else begin
    let vert_id = Array.make (cx * cy * cz) (-1) in
    let verts = ref [] and nv = ref 0 in
    let corners =
      [| (0,0,0); (1,0,0); (1,1,0); (0,1,0);
         (0,0,1); (1,0,1); (1,1,1); (0,1,1) |] in
    let edges =
      [| (0,1); (1,2); (2,3); (3,0); (4,5); (5,6); (6,7); (7,4);
         (0,4); (1,5); (2,6); (3,7) |] in
    for z = 0 to cz - 1 do
      for y = 0 to cy - 1 do
        for x = 0 to cx - 1 do
          let vals = Array.map
            (fun (dx, dy, dz) -> get f (x+dx) (y+dy) (z+dz)) corners in
          let inside = Array.exists (fun v -> v < 0.) vals in
          let outside = Array.exists (fun v -> v >= 0.) vals in
          if inside && outside then begin
            let sx = ref 0. and sy = ref 0. and sz = ref 0.
            and cnt = ref 0 in
            Array.iter (fun (a, b) ->
              let va = vals.(a) and vb = vals.(b) in
              if (va < 0.) <> (vb < 0.) then begin
                let t = va /. (va -. vb) in
                let (ax, ay, az) = corners.(a)
                and (bx, by, bz) = corners.(b) in
                sx := !sx +. float_of_int (x + ax)
                      +. t *. float_of_int (bx - ax);
                sy := !sy +. float_of_int (y + ay)
                      +. t *. float_of_int (by - ay);
                sz := !sz +. float_of_int (z + az)
                      +. t *. float_of_int (bz - az);
                incr cnt
              end) edges;
            let (ox, oy, oz) = f.origin in
            let v = (ox +. (!sx /. float_of_int !cnt) *. f.cell,
                     oy +. (!sy /. float_of_int !cnt) *. f.cell,
                     oz +. (!sz /. float_of_int !cnt) *. f.cell) in
            vert_id.((z * cy + y) * cx + x) <- !nv;
            incr nv;
            verts := v :: !verts
          end
        done
      done
    done;
    let verts = Array.of_list (List.rev !verts) in
    let tris = ref [] in
    let quad a b c d flip =
      if a >= 0 && b >= 0 && c >= 0 && d >= 0 then begin
        if flip then begin
          tris := verts.(a) :: verts.(c) :: verts.(b) :: !tris;
          tris := verts.(a) :: verts.(d) :: verts.(c) :: !tris
        end else begin
          tris := verts.(a) :: verts.(b) :: verts.(c) :: !tris;
          tris := verts.(a) :: verts.(c) :: verts.(d) :: !tris
        end
      end in
    let vid x y z =
      if x < 0 || x >= cx || y < 0 || y >= cy || z < 0 || z >= cz
      then -1 else vert_id.((z * cy + y) * cx + x) in
    (* quads around sign-changing edges along each axis *)
    for z = 0 to f.nz - 1 do
      for y = 0 to f.ny - 1 do
        for x = 0 to f.nx - 2 do
          let a = get f x y z and b = get f (x+1) y z in
          if (a < 0.) <> (b < 0.) then
            quad (vid x (y-1) (z-1)) (vid x y (z-1))
                 (vid x y z) (vid x (y-1) z) (a < 0.)
        done
      done
    done;
    for z = 0 to f.nz - 1 do
      for y = 0 to f.ny - 2 do
        for x = 0 to f.nx - 1 do
          let a = get f x y z and b = get f x (y+1) z in
          if (a < 0.) <> (b < 0.) then
            quad (vid (x-1) y (z-1)) (vid x y (z-1))
                 (vid x y z) (vid (x-1) y z) (a >= 0.)
        done
      done
    done;
    for z = 0 to f.nz - 2 do
      for y = 0 to f.ny - 1 do
        for x = 0 to f.nx - 1 do
          let a = get f x y z and b = get f x y (z+1) in
          if (a < 0.) <> (b < 0.) then
            quad (vid (x-1) (y-1) z) (vid x (y-1) z)
                 (vid x y z) (vid (x-1) y z) (a < 0.)
        done
      done
    done;
    let flat = Array.make (List.length !tris * 3) 0. in
    List.iteri (fun i (x, y, z) ->
      flat.(i * 3) <- x; flat.(i * 3 + 1) <- y; flat.(i * 3 + 2) <- z)
      (List.rev !tris);
    flat
  end

let mesh_volume tris =
  let n = Array.length tris / 9 and vol = ref 0. in
  for i = 0 to n - 1 do
    let ax = tris.(i*9) and ay = tris.(i*9+1) and az = tris.(i*9+2) in
    let bx = tris.(i*9+3) and by = tris.(i*9+4) and bz = tris.(i*9+5) in
    let cx = tris.(i*9+6) and cy = tris.(i*9+7) and cz = tris.(i*9+8) in
    vol := !vol +. (ax *. (by *. cz -. bz *. cy)
                    -. ay *. (bx *. cz -. bz *. cx)
                    +. az *. (bx *. cy -. by *. cx)) /. 6.
  done;
  !vol

(* ---------- strokes, knife carving, voxelisation ---------- *)

let copy f = { f with d = Array.copy f.d }

let sdf_ellipsoid (cx, cy, cz) (rx, ry, rz) (x, y, z) =
  let qx = (x -. cx) /. rx and qy = (y -. cy) /. ry
  and qz = (z -. cz) /. rz in
  let k0 = sqrt (qx *. qx +. qy *. qy +. qz *. qz) in
  if k0 < 1e-12 then -. min rx (min ry rz)
  else begin
    let px = (x -. cx) /. (rx *. rx)
    and py = (y -. cy) /. (ry *. ry)
    and pz = (z -. cz) /. (rz *. rz) in
    let k1 = sqrt (px *. px +. py *. py +. pz *. pz) in
    k0 *. (k0 -. 1.) /. k1
  end

let vsub (a, b, c) (d, e, f) = (a -. d, b -. e, c -. f)
let vadd (a, b, c) (d, e, f) = (a +. d, b +. e, c +. f)
let vscale s (a, b, c) = (s *. a, s *. b, s *. c)
let vdot (a, b, c) (d, e, f) = a *. d +. b *. e +. c *. f
let vcross (a, b, c) (d, e, f) =
  (b *. f -. c *. e, c *. d -. a *. f, a *. e -. b *. d)
let vlen v = sqrt (vdot v v)
let vnorm v =
  let l = vlen v in
  if l < 1e-12 then invalid_arg "Sculpt: zero direction"
  else vscale (1. /. l) v

(* distance to segment a-b, and the closest point *)
let seg_closest a b p =
  let ab = vsub b a in
  let t = max 0. (min 1. (vdot (vsub p a) ab
                          /. max 1e-30 (vdot ab ab))) in
  let q = vadd a (vscale t ab) in
  (vlen (vsub p q), q, t)

let sdf_capsule a b r p =
  let (d, _, _) = seg_closest a b p in d -. r

(* A brush stroke: dabs along segment a-b, spacing a fraction
   of the radius, so a dragged brush leaves a continuous
   clay ridge / scoop / crease instead of one blob. *)
let apply_stroke f brush ~a ~b ~radius ~strength =
  (* P0-D: a zero-length stroke is one dab, not two *)
  if a = b then apply_brush f brush ~centre:a ~radius ~strength
  else begin
    let len = vlen (vsub b a) in
    let n = max 1 (int_of_float (ceil (len /. max 1e-9
                                         (radius *. 0.35)))) in
    for i = 0 to n do
      let t = float_of_int i /. float_of_int n in
      let centre = vadd a (vscale t (vsub b a)) in
      apply_brush f brush ~centre ~radius ~strength
    done
  end

(* Subtractive carving.  All tools cut with a hard (k=0)
   difference by default, so edges stay sharp like a knife
   in clay/wood; [soft] > 0 rounds the cut by that blend. *)
let cut_field f cutter soft =
  for i = 0 to Array.length f.d - 1 do
    let x = i mod f.nx in
    let y = (i / f.nx) mod f.ny in
    let z = i / (f.nx * f.ny) in
    let c = cutter (world f x y z) in
    if c < 0.5 then f.d.(i) <- smax soft f.d.(i) (-. c)
  done

(* Flat facet: keep only the half-space below the plane
   through [point] with outward [normal].  With [radius],
   the cut fades out away from [point] (a local flat). *)
let carve_facet f ~point ~normal ?radius ?(soft = 0.) () =
  let n = vnorm normal in
  cut_field f (fun p ->
    (* tool solid is the half-space on the normal side;
       cutting it away leaves the flat facet at [point] *)
    let plane = -. vdot (vsub p point) n in
    match radius with
    | None -> plane
    | Some r ->
      (* local facet: half-space intersected with the ball,
         so the flat really lies in the plane (the old
         plane-(r-d)/2 scooped r/2 deeper at the centre) *)
      max plane (vlen (vsub p point) -. r)) soft

(* Knife: a V-groove along segment a-b cut into the surface
   whose outward direction is [normal].  [width] is the
   groove half-width at the surface, [depth] how deep the
   V reaches; the walls are straight (flat facets). *)
let carve_knife f ~a ~b ~normal ~width ~depth ?(soft = 0.) () =
  let n = vnorm normal in
  if width <= 0. || depth <= 0. then
    invalid_arg "Sculpt.carve_knife: width/depth must be > 0";
  cut_field f (fun p ->
    let (d, q, _) = seg_closest a b p in
    let h = vdot (vsub p q) n in
    (* wedge solid: inside when h > -depth*(1-d/width) and
       d < width; signed approx = max of the two walls *)
    max (d -. width) (-. (h +. depth *. (1. -. d /. width)))) soft

(* Gouge: a U-channel along a-b, the sweep of a ball of
   [radius] whose centre line sits radius-depth above the
   surface line a-b (normal = outward). *)
let carve_gouge f ~a ~b ~normal ~radius ~depth ?(soft = 0.) () =
  let n = vnorm normal in
  if radius <= 0. || depth <= 0. then
    invalid_arg "Sculpt.carve_gouge: radius/depth must be > 0";
  let off = vscale (radius -. depth) n in
  cut_field f (fun p ->
    sdf_capsule (vadd a off) (vadd b off) radius p) soft

(* Chisel: a flat-bottomed rectangular cut centred at
   [point] on the surface, [dir] along the cut, [width]
   across, [length] along, [depth] deep.  Sharp walls and
   a flat floor: the facet a chisel leaves. *)
let carve_chisel f ~point ~normal ~dir ~width ~length ~depth
    ?(soft = 0.) () =
  let n = vnorm normal in
  let u = vnorm (vsub dir (vscale (vdot dir n) n)) in
  let v = vcross n u in
  if width <= 0. || length <= 0. || depth <= 0. then
    invalid_arg "Sculpt.carve_chisel: sizes must be > 0";
  let centre = vadd point (vscale (-. depth *. 0.5) n) in
  cut_field f (fun p ->
    let q = vsub p centre in
    sdf_box (0., 0., 0.)
      (length *. 0.5, width *. 0.5, depth *. 0.5)
      (vdot q u, vdot q v, vdot q n)) soft

(* Sharp crease along a-b: pinch dabs pulled tight, the
   fold a knife edge / fingernail leaves in clay. *)
let carve_crease f ~a ~b ~width ~strength =
  apply_stroke f (Pinch strength) ~a ~b ~radius:width
    ~strength

(* Trilinear sample of the field (for keeping a part's SDF
   in sync after sculpting); outside the grid, the distance
   to the grid box plus the edge value. *)
let sample f (x, y, z) =
  let (ox, oy, oz) = f.origin in
  let gx = (x -. ox) /. f.cell and gy = (y -. oy) /. f.cell
  and gz = (z -. oz) /. f.cell in
  let cx = max 0. (min (float_of_int (f.nx - 1)) gx) in
  let cy = max 0. (min (float_of_int (f.ny - 1)) gy) in
  let cz = max 0. (min (float_of_int (f.nz - 1)) gz) in
  let x0 = int_of_float (floor cx) and y0 = int_of_float (floor cy)
  and z0 = int_of_float (floor cz) in
  let x1 = min (f.nx - 1) (x0 + 1) and y1 = min (f.ny - 1) (y0 + 1)
  and z1 = min (f.nz - 1) (z0 + 1) in
  let tx = cx -. float_of_int x0 and ty = cy -. float_of_int y0
  and tz = cz -. float_of_int z0 in
  let g i j k = f.d.(index f i j k) in
  let lerp a b t = a +. (b -. a) *. t in
  let v =
    lerp (lerp (lerp (g x0 y0 z0) (g x1 y0 z0) tx)
               (lerp (g x0 y1 z0) (g x1 y1 z0) tx) ty)
         (lerp (lerp (g x0 y0 z1) (g x1 y0 z1) tx)
               (lerp (g x0 y1 z1) (g x1 y1 z1) tx) ty) tz in
  let dx = (gx -. cx) *. f.cell and dy = (gy -. cy) *. f.cell
  and dz = (gz -. cz) *. f.cell in
  v +. sqrt (dx *. dx +. dy *. dy +. dz *. dz)

(* Voxelise a triangle soup into a clay field: signed
   distance to the closest triangle, sign from that
   triangle's outward normal (watertight, outward-wound
   input assumed, as everywhere in the engine).  This is
   how any existing part enters clay mode.  Loudly refuses
   grids over ~2M cells: raise [cell]. *)
(* [expand] is an extra (lo, hi) box the grid must also cover:
   a brush dabbed outside the part bbox otherwise clips at the
   grid edge, leaving an open shell whose sign flips cascade. *)
let field_of_tris tris ~cell ~pad ?expand () =
  let n = Array.length tris / 9 in
  if n = 0 then invalid_arg "Sculpt.field_of_tris: empty mesh";
  if cell <= 0. then invalid_arg "Sculpt.field_of_tris: cell <= 0";
  let lo = [| 1e30; 1e30; 1e30 |] and hi = [| -1e30; -1e30; -1e30 |] in
  for i = 0 to n * 3 - 1 do
    for a = 0 to 2 do
      let v = tris.(i * 3 + a) in
      if v < lo.(a) then lo.(a) <- v;
      if v > hi.(a) then hi.(a) <- v
    done
  done;
  let (elo, ehi) = match expand with
    | None -> (lo, hi)
    | Some ((ax, ay, az), (bx, by, bz)) ->
        ([| min lo.(0) ax; min lo.(1) ay; min lo.(2) az |],
         [| max hi.(0) bx; max hi.(1) by; max hi.(2) bz |]) in
  let dims = Array.init 3 (fun a ->
    int_of_float (ceil ((ehi.(a) -. elo.(a) +. 2. *. pad) /. cell)) + 1) in
  let total = dims.(0) * dims.(1) * dims.(2) in
  if total > 8_000_000 then
    invalid_arg (Printf.sprintf
      "Sculpt.field_of_tris: grid %dx%dx%d too large, raise cell"
      dims.(0) dims.(1) dims.(2));
  let f = make ~nx:dims.(0) ~ny:dims.(1) ~nz:dims.(2)
      ~origin:(elo.(0) -. pad, elo.(1) -. pad, elo.(2) -. pad) ~cell in
  (* closest point on triangle (Ericson); triangles are
     searched through a BVH (branch and bound on node
     bboxes), so voxelising a 10k-tri part is milliseconds,
     not grid x triangles *)
  let tri_bbox = Array.init n (fun t ->
    let b = Array.make 6 0. in
    for a = 0 to 2 do
      let v0 = tris.(t * 9 + a) and v1 = tris.(t * 9 + 3 + a)
      and v2 = tris.(t * 9 + 6 + a) in
      b.(a) <- min v0 (min v1 v2);
      b.(a + 3) <- max v0 (max v1 v2)
    done; b) in
  let centroid t a =
    (tris.(t * 9 + a) +. tris.(t * 9 + 3 + a)
     +. tris.(t * 9 + 6 + a)) /. 3. in
  (* BVH nodes in flat arrays: bbox 6, left, right/start, count
     (count > 0 = leaf over order[start .. start+count)) *)
  let order = Array.init n (fun i -> i) in
  let nodes = Array.make (2 * n + 2)
      (Array.make 6 0., -1, 0, 0) in
  let nnodes = ref 0 in
  let rec build start count =
    let b = Array.make 6 0. in
    for a = 0 to 2 do
      b.(a) <- 1e30; b.(a + 3) <- -1e30
    done;
    for i = start to start + count - 1 do
      let tb = tri_bbox.(order.(i)) in
      for a = 0 to 2 do
        if tb.(a) < b.(a) then b.(a) <- tb.(a);
        if tb.(a + 3) > b.(a + 3) then b.(a + 3) <- tb.(a + 3)
      done
    done;
    let idx = !nnodes in
    incr nnodes;
    nodes.(idx) <- (b, -1, start, count);
    if count > 8 then begin
      let ext a = b.(a + 3) -. b.(a) in
      let axis = if ext 0 >= ext 1 && ext 0 >= ext 2 then 0
                 else if ext 1 >= ext 2 then 1 else 2 in
      let slice = Array.sub order start count in
      Array.sort (fun t1 t2 ->
        compare (centroid t1 axis) (centroid t2 axis)) slice;
      Array.blit slice 0 order start count;
      let half = count / 2 in
      let left = build start half in
      let right = build (start + half) (count - half) in
      nodes.(idx) <- (b, left, right, 0)
    end;
    idx in
  ignore (build 0 n);
  let closest p t =
    let a = (tris.(t*9), tris.(t*9+1), tris.(t*9+2)) in
    let b = (tris.(t*9+3), tris.(t*9+4), tris.(t*9+5)) in
    let c = (tris.(t*9+6), tris.(t*9+7), tris.(t*9+8)) in
    let ab = vsub b a and ac = vsub c a and ap = vsub p a in
    let d1 = vdot ab ap and d2 = vdot ac ap in
    if d1 <= 0. && d2 <= 0. then a
    else begin
      let bp = vsub p b in
      let d3 = vdot ab bp and d4 = vdot ac bp in
      if d3 >= 0. && d4 <= d3 then b
      else begin
        let vc = d1 *. d4 -. d3 *. d2 in
        if vc <= 0. && d1 >= 0. && d3 <= 0. then
          vadd a (vscale (d1 /. (d1 -. d3)) ab)
        else begin
          let cp = vsub p c in
          let d5 = vdot ab cp and d6 = vdot ac cp in
          if d6 >= 0. && d5 <= d6 then c
          else begin
            let vb = d5 *. d2 -. d1 *. d6 in
            if vb <= 0. && d2 >= 0. && d6 <= 0. then
              vadd a (vscale (d2 /. (d2 -. d6)) ac)
            else begin
              let va = d3 *. d6 -. d5 *. d4 in
              if va <= 0. && (d4 -. d3) >= 0. && (d5 -. d6) >= 0. then
                vadd b (vscale ((d4 -. d3)
                                /. ((d4 -. d3) +. (d5 -. d6)))
                          (vsub c b))
              else begin
                let denom = 1. /. (va +. vb +. vc) in
                vadd a (vadd (vscale (vb *. denom) ab)
                             (vscale (vc *. denom) ac))
              end
            end
          end
        end
      end
    end in
  (* Astra perf/sculpt-bbox-float 0a94c95, audited:
     ordered float comparisons keep intermediates
     unboxed on OCaml 4.14, max tie order preserved *)
  let bbox_lb2 b px py pz =
    let lo = b.(0) -. px and hi = px -. b.(3) in
    let dx = if lo >= hi then lo else hi in
    let dx = if dx >= 0. then dx else 0. in
    let lo = b.(1) -. py and hi = py -. b.(4) in
    let dy = if lo >= hi then lo else hi in
    let dy = if dy >= 0. then dy else 0. in
    let lo = b.(2) -. pz and hi = pz -. b.(5) in
    let dz = if lo >= hi then lo else hi in
    let dz = if dz >= 0. then dz else 0. in
    dx *. dx +. dy *. dy +. dz *. dz in
  let hint = ref 0 in
  let stack = Array.make 128 0 in
  for z = 0 to f.nz - 1 do
    for y = 0 to f.ny - 1 do
      for x = 0 to f.nx - 1 do
        let (px, py, pz) = world f x y z in
        let p = (px, py, pz) in
        let best = ref 1e30 and sign = ref 1. in
        (* scanline coherence: seed the bound with the
           previous point's closest triangle *)
        let seed t =
          let q = closest p t in
          let d2 = vdot (vsub p q) (vsub p q) in
          if d2 < !best then begin
            best := d2; hint := t;
            let a = (tris.(t*9), tris.(t*9+1), tris.(t*9+2)) in
            let bb = (tris.(t*9+3), tris.(t*9+4), tris.(t*9+5)) in
            let c = (tris.(t*9+6), tris.(t*9+7), tris.(t*9+8)) in
            let nrm = vcross (vsub bb a) (vsub c a) in
            sign := if vdot (vsub p q) nrm < 0. then -1. else 1.
          end in
        seed !hint;
        let sp = ref 1 in
        stack.(0) <- 0;
        while !sp > 0 do
          decr sp;
          let ni = stack.(!sp) in
          let (b, left, right_or_start, count) = nodes.(ni) in
          if bbox_lb2 b px py pz < !best then begin
            if count > 0 then begin
              for i = right_or_start
                  to right_or_start + count - 1 do
                let t = order.(i) in
                if bbox_lb2 tri_bbox.(t) px py pz < !best
                then seed t
              done
            end else begin
              stack.(!sp) <- left;
              stack.(!sp + 1) <- right_or_start;
              sp := !sp + 2
            end
          end
        done;
        f.d.(index f x y z) <- !sign *. sqrt !best
      done
    done
  done;
  (* Sign repair by flood fill: closest-triangle sign flips
     whole regions when the input mesh has a detached blob
     or an open shell (a brush dabbed off the surface, a
     carve through a thin feature), and the next voxelise
     then explodes.  Outside is whatever the grid border
     can reach without crossing the surface band
     (|d| <= 0.75 cell); unreachable cells are inside.
     Band cells keep their closest-triangle sign, which is
     what the isosurface interpolation reads. *)
  let total_cells = f.nx * f.ny * f.nz in
  let outside = Array.make total_cells false in
  let band = 0.75 *. cell in
  let queue = Array.make total_cells 0 in
  let qh = ref 0 and qt = ref 0 in
  let push i =
    if not outside.(i) && abs_float f.d.(i) > band then begin
      outside.(i) <- true; queue.(!qt) <- i; incr qt
    end in
  for z = 0 to f.nz - 1 do
    for y = 0 to f.ny - 1 do
      push (index f 0 y z); push (index f (f.nx - 1) y z)
    done;
    for x = 0 to f.nx - 1 do
      push (index f x 0 z); push (index f x (f.ny - 1) z)
    done
  done;
  for y = 0 to f.ny - 1 do
    for x = 0 to f.nx - 1 do
      push (index f x y 0); push (index f x y (f.nz - 1))
    done
  done;
  while !qh < !qt do
    let i = queue.(!qh) in incr qh;
    let x = i mod f.nx in
    let y = (i / f.nx) mod f.ny in
    let z = i / (f.nx * f.ny) in
    if x > 0 then push (i - 1);
    if x < f.nx - 1 then push (i + 1);
    if y > 0 then push (i - f.nx);
    if y < f.ny - 1 then push (i + f.nx);
    if z > 0 then push (i - f.nx * f.ny);
    if z < f.nz - 1 then push (i + f.nx * f.ny)
  done;
  for i = 0 to total_cells - 1 do
    if abs_float f.d.(i) > band then
      f.d.(i) <- (if outside.(i) then abs_float f.d.(i)
                   else -. abs_float f.d.(i))
  done;
  f

(* P0-1: narrow-band local field.  Grid covers only [lo,hi]
   (brush bbox + margin), not the whole part, so a 1.5mm
   cell on a bust is a small grid instead of
   "grid 318x225x268 too large".  Signed distance from the
   closest triangle among those near the box (bbox distance
   < box diagonal, so the true closest triangle is always
   included for points in the box); sign from that
   triangle's outward normal.  No flood-fill sign repair:
   the box border legitimately cuts through solid. *)
let field_of_tris_local tris ~cell ~lo:(lx, ly, lz) ~hi:(hx, hy, hz) =
  let n = Array.length tris / 9 in
  if n = 0 then invalid_arg "Sculpt.field_of_tris_local: empty mesh";
  if cell <= 0. then invalid_arg "Sculpt.field_of_tris_local: cell <= 0";
  let dims = [| hx -. lx; hy -. ly; hz -. lz |] in
  let diag = sqrt (dims.(0) *. dims.(0) +. dims.(1) *. dims.(1)
                   +. dims.(2) *. dims.(2)) in
  let near = ref [] in
  for t = 0 to n - 1 do
    let tlo = [| 1e30; 1e30; 1e30 |] and thi = [| -1e30; -1e30; -1e30 |] in
    for j = 0 to 2 do
      for a = 0 to 2 do
        let v = tris.(t * 9 + j * 3 + a) in
        if v < tlo.(a) then tlo.(a) <- v;
        if v > thi.(a) then thi.(a) <- v
      done
    done;
    let lo_a = [| lx; ly; lz |] and hi_a = [| hx; hy; hz |] in
    let d2 = ref 0. in
    for a = 0 to 2 do
      let d = max (lo_a.(a) -. thi.(a)) (tlo.(a) -. hi_a.(a)) in
      let d = max d 0. in
      d2 := !d2 +. d *. d
    done;
    if sqrt !d2 < diag then near := t :: !near
  done;
  let near = Array.of_list !near in
  let nx = int_of_float (ceil (dims.(0) /. cell)) + 1 in
  let ny = int_of_float (ceil (dims.(1) /. cell)) + 1 in
  let nz = int_of_float (ceil (dims.(2) /. cell)) + 1 in
  if nx * ny * nz > 4_000_000 then
    invalid_arg (Printf.sprintf
      "Sculpt.field_of_tris_local: local grid %dx%dx%d too large, \
       raise cell or shrink brush" nx ny nz);
  let f = make ~nx ~ny ~nz ~origin:(lx, ly, lz) ~cell in
  (* closest point on triangle, same Ericson form as
     field_of_tris; brute force over near triangles with
     bbox lower-bound pruning *)
  let closest p t =
    let a = (tris.(t*9), tris.(t*9+1), tris.(t*9+2)) in
    let b = (tris.(t*9+3), tris.(t*9+4), tris.(t*9+5)) in
    let c = (tris.(t*9+6), tris.(t*9+7), tris.(t*9+8)) in
    let ab = vsub b a and ac = vsub c a and ap = vsub p a in
    let d1 = vdot ab ap and d2 = vdot ac ap in
    if d1 <= 0. && d2 <= 0. then a
    else begin
      let bp = vsub p b in
      let d3 = vdot ab bp and d4 = vdot ac bp in
      if d3 >= 0. && d4 <= d3 then b
      else begin
        let vc = d1 *. d4 -. d3 *. d2 in
        if vc <= 0. && d1 >= 0. && d3 <= 0. then
          vadd a (vscale (d1 /. (d1 -. d3)) ab)
        else begin
          let cp = vsub p c in
          let d5 = vdot ab cp and d6 = vdot ac cp in
          if d6 >= 0. && d5 <= d6 then c
          else begin
            let vb = d5 *. d2 -. d1 *. d6 in
            if vb <= 0. && d2 >= 0. && d6 <= 0. then
              vadd a (vscale (d2 /. (d2 -. d6)) ac)
            else begin
              let va = d3 *. d6 -. d5 *. d4 in
              if va <= 0. && (d4 -. d3) >= 0. && (d5 -. d6) >= 0. then
                vadd b (vscale ((d4 -. d3)
                                /. ((d4 -. d3) +. (d5 -. d6)))
                          (vsub c b))
              else begin
                let denom = 1. /. (va +. vb +. vc) in
                vadd a (vadd (vscale (vb *. denom) ab)
                             (vscale (vc *. denom) ac))
              end
            end
          end
        end
      end
    end in
  for z = 0 to nz - 1 do
    for y = 0 to ny - 1 do
      for x = 0 to nx - 1 do
        let (px, py, pz) = world f x y z in
        let p = (px, py, pz) in
        let best = ref 1e30 and sign = ref 1. in
        Array.iter (fun t ->
          let q = closest p t in
          let d2 = vdot (vsub p q) (vsub p q) in
          if d2 < !best then begin
            best := d2;
            let a = (tris.(t*9), tris.(t*9+1), tris.(t*9+2)) in
            let bb = (tris.(t*9+3), tris.(t*9+4), tris.(t*9+5)) in
            let c = (tris.(t*9+6), tris.(t*9+7), tris.(t*9+8)) in
            let nrm = vcross (vsub bb a) (vsub c a) in
            sign := if vdot (vsub p q) nrm < 0. then -1. else 1.
          end) near;
        f.d.(index f x y z) <- !sign *. sqrt !best
      done
    done
  done;
  f

(* ================= sparse narrow-band field =================
   Shared-grid replacement for the weld-stitched local patch:
   the whole part lives on one global grid, but only blocks
   (8^3 points) near the surface are stored.  Brush/carve
   edits allocate blocks in their bbox; extraction runs
   surface nets over the stored blocks with missing corners
   classified by ray parity (cached per block), so the
   extracted mesh is one watertight shell with no seam.
   Sign/distance init splats each triangle into the grid
   points in its band-expanded bbox. *)

type sparse = {
  scell : float;
  sorigin : float * float * float;
  band : float;
  blocks : (int, float array) Hashtbl.t;
  (* sign-only blocks around the band (1 byte/point, 1 =
     inside): exact sign for missing corners without a
     distance query per corner *)
  sign_blocks : (int, bytes) Hashtbl.t;
  (* incremental state: blocks touched since last extract,
     blocks shared with a copied field (copy-on-write),
     and the last extract's per-edge quads for reuse *)
  dirty : (int, unit) Hashtbl.t;
  shared : (int, unit) Hashtbl.t;
  mutable extract_cache :
    (int array * int array * float array * int array) option;
  tris : float array;
  mutable corner_id : int array;
  mutable vnorm_acc : float array;   (* 3 floats per welded vertex *)
  mutable enorm_tri : float array;  (* 9 per tri, edge normals *)
  mutable fnorm : float array;       (* 3 floats per triangle *)
  sign_cache : (int, float) Hashtbl.t;
  mutable ring_done : bool;
  mutable slo : int * int * int;
  mutable shi : int * int * int;
  (* BVH over tris: node bbox 6 floats, left child, right
     child or leaf start, leaf count (0 = internal) *)
  mutable bvh_bbox : float array;
  mutable bvh_left : int array;
  mutable bvh_right : int array;
  mutable bvh_count : int array;
  mutable bvh_order : int array;
  mutable tri_bbox : float array;    (* 6 floats per triangle *)
  mutable hint : int;
  qstack : int array;
  qout : float array;                (* closest point xyz *)
  qvals : float array;               (* extract corner scratch *)
  mutable qfeat : int;               (* 0 face, 1 vertex, 2 edge *)
  mutable qid1 : int;
  mutable qid2 : int;
  mutable qbest : float;
  mutable qsign : float;
  mutable last_key : int;
  mutable last_valid : bool;
  mutable last_block : float array option;
}

let sblock = 8
let sdiv a b = if a >= 0 then a / b else - ((-a + b - 1) / b)
let smod a b = a - sdiv a b * b

(* pack grid/block coords into one int key (21 bits/axis,
   range +-1M cells -- far beyond any sculpt grid); int
   keys hash far faster than tuple keys at this scale *)
let spack x y z =
  ((x + 1048576) lsl 42) lor ((y + 1048576) lsl 21)
  lor (z + 1048576)
let sunpack k =
  ((k lsr 42) - 1048576,
   ((k lsr 21) land 2097151) - 1048576,
   (k land 2097151) - 1048576)

let sparse_world f x y z =
  let (ox, oy, oz) = f.sorigin in
  (ox +. float_of_int x *. f.scell,
   oy +. float_of_int y *. f.scell,
   oz +. float_of_int z *. f.scell)

(* ray parity at a point: +1 outside, -1 inside.  Three
   jittered axis rays, majority vote.  Fallback only: the
   BVH sign below is exact and orders faster; parity scans
   every triangle per call, which is what made a dab on a
   440k-tri bust take minutes (one call per stored block). *)
let sparse_parity f (px, py, pz) =
  let p = [| px; py; pz |] in
  let count axis =
    let u = (axis + 1) mod 3 and v = (axis + 2) mod 3 in
    let pu = p.(u) +. f.scell *. 0.317 in
    let pv = p.(v) +. f.scell *. 0.731 in
    let crossings = ref 0 in
    let n = Array.length f.tris / 9 in
    for t = 0 to n - 1 do
      let au = f.tris.(t*9+u) and av = f.tris.(t*9+v) in
      let bu = f.tris.(t*9+3+u) and bv = f.tris.(t*9+3+v) in
      let cu = f.tris.(t*9+6+u) and cv = f.tris.(t*9+6+v) in
      let den = (bu -. cu) *. (av -. cv) +. (cv -. bv) *. (au -. cu) in
      if abs_float den > 1e-30 then begin
        let a = ((bu -. cu) *. (pv -. cv)
                 +. (cv -. bv) *. (pu -. cu)) /. den in
        let b = ((cu -. au) *. (pv -. cv)
                 +. (av -. cv) *. (pu -. cu)) /. den in
        let c = 1. -. a -. b in
        if a > 1e-9 && b > 1e-9 && c > 1e-9 then begin
          let d = a *. f.tris.(t*9+axis)
                  +. b *. f.tris.(t*9+3+axis)
                  +. c *. f.tris.(t*9+6+axis) in
          if d > p.(axis) then incr crossings
        end
      end
    done;
    !crossings mod 2 = 1 in
  let votes = (if count 0 then 1 else 0)
            + (if count 1 then 1 else 0)
            + (if count 2 then 1 else 0) in
  if votes >= 2 then -1. else 1.

(* closest point on triangle t (Ericson), flat scalars;
   writes q into f.qout, feature into f.qfeat/qid1/qid2,
   returns squared distance *)
let sparse_closest f px py pz t =
  let tris = f.tris in
  let o = t * 9 in
  let ax = tris.(o) and ay = tris.(o+1) and az = tris.(o+2) in
  let bx = tris.(o+3) and by = tris.(o+4) and bz = tris.(o+5) in
  let cx = tris.(o+6) and cy = tris.(o+7) and cz = tris.(o+8) in
  let abx = bx -. ax and aby = by -. ay and abz = bz -. az in
  let acx = cx -. ax and acy = cy -. ay and acz = cz -. az in
  let apx = px -. ax and apy = py -. ay and apz = pz -. az in
  let d1 = abx *. apx +. aby *. apy +. abz *. apz in
  let d2 = acx *. apx +. acy *. apy +. acz *. apz in
  let set_q qx qy qz feat i1 i2 =
    f.qout.(0) <- qx; f.qout.(1) <- qy; f.qout.(2) <- qz;
    f.qfeat <- feat; f.qid1 <- i1; f.qid2 <- i2;
    let dx = px -. qx and dy = py -. qy and dz = pz -. qz in
    dx *. dx +. dy *. dy +. dz *. dz in
  if d1 <= 0. && d2 <= 0. then
    set_q ax ay az 1 f.corner_id.(t*3) 0
  else begin
    let bpx = px -. bx and bpy = py -. by and bpz = pz -. bz in
    let d3 = abx *. bpx +. aby *. bpy +. abz *. bpz in
    let d4 = acx *. bpx +. acy *. bpy +. acz *. bpz in
    if d3 >= 0. && d4 <= d3 then
      set_q bx by bz 1 f.corner_id.(t*3+1) 0
    else begin
      let vc = d1 *. d4 -. d3 *. d2 in
      if vc <= 0. && d1 >= 0. && d3 <= 0. then begin
        let s = d1 /. (d1 -. d3) in
        set_q (ax +. s *. abx) (ay +. s *. aby) (az +. s *. abz)
          2 t 0
      end else begin
        let cpx = px -. cx and cpy = py -. cy and cpz = pz -. cz in
        let d5 = abx *. cpx +. aby *. cpy +. abz *. cpz in
        let d6 = acx *. cpx +. acy *. cpy +. acz *. cpz in
        if d6 >= 0. && d5 <= d6 then
          set_q cx cy cz 1 f.corner_id.(t*3+2) 0
        else begin
          let vb = d5 *. d2 -. d1 *. d6 in
          if vb <= 0. && d2 >= 0. && d6 <= 0. then begin
            let s = d2 /. (d2 -. d6) in
            set_q (ax +. s *. acx) (ay +. s *. acy) (az +. s *. acz)
              2 t 1
          end else begin
            let va = d3 *. d6 -. d5 *. d4 in
            if va <= 0. && (d4 -. d3) >= 0. && (d5 -. d6) >= 0.
            then begin
              let s = (d4 -. d3) /. ((d4 -. d3) +. (d5 -. d6)) in
              set_q (bx +. s *. (cx -. bx)) (by +. s *. (cy -. by))
                (bz +. s *. (cz -. bz))
                2 t 2
            end else begin
              let denom = 1. /. (va +. vb +. vc) in
              let s = vb *. denom and u = vc *. denom in
              set_q (ax +. s *. abx +. u *. acx)
                (ay +. s *. aby +. u *. acy)
                (az +. s *. abz +. u *. acz) 0 0 0
            end
          end
        end
      end
    end
  end

(* sign from the closest feature's angle-weighted
   pseudo-normal (Baerentzen & Aanaes) *)
let sparse_sign_of_feature f t px py pz =
  let (nx, ny, nz) = match f.qfeat with
    | 1 ->
        let i = f.qid1 * 3 in
        (f.vnorm_acc.(i), f.vnorm_acc.(i+1), f.vnorm_acc.(i+2))
    | 2 ->
        (* qid1 = triangle, qid2 = edge slot 0/1/2 *)
        let o = f.qid1 * 9 + f.qid2 * 3 in
        if o + 2 < Array.length f.enorm_tri
        then (f.enorm_tri.(o), f.enorm_tri.(o+1),
              f.enorm_tri.(o+2))
        else let o = f.qid1 * 3 in
             (f.fnorm.(o), f.fnorm.(o+1), f.fnorm.(o+2))
    | _ ->
        let o = t * 3 in
        (f.fnorm.(o), f.fnorm.(o+1), f.fnorm.(o+2)) in
  if (px -. f.qout.(0)) *. nx +. (py -. f.qout.(1)) *. ny
     +. (pz -. f.qout.(2)) *. nz < 0. then -1. else 1.

(* exact signed distance via BVH branch-and-bound, seeded
   with the previous query's closest triangle (scanline
   coherence: consecutive grid points share it) *)
let sparse_query f px py pz =
  if Array.length f.bvh_order = 0 then
    sparse_parity f (px, py, pz) *. f.band
  else begin
    f.qbest <- 1e30; f.qsign <- 1.;
    let consider t =
      let d2 = sparse_closest f px py pz t in
      if d2 < f.qbest then begin
        f.qbest <- d2; f.hint <- t;
        f.qsign <- sparse_sign_of_feature f t px py pz
      end in
    if f.hint >= 0 && f.hint < Array.length f.bvh_order
    then consider f.hint;
    let lb2 b o =
      let dx = max (b.(o) -. px) (px -. b.(o+3)) in
      let dy = max (b.(o+1) -. py) (py -. b.(o+4)) in
      let dz = max (b.(o+2) -. pz) (pz -. b.(o+5)) in
      let dx = max dx 0. and dy = max dy 0. and dz = max dz 0. in
      dx *. dx +. dy *. dy +. dz *. dz in
    let sp = ref 1 in
    f.qstack.(0) <- 0;
    while !sp > 0 do
      decr sp;
      let ni = f.qstack.(!sp) in
      if lb2 f.bvh_bbox (ni * 6) < f.qbest then begin
        let count = f.bvh_count.(ni) in
        if count > 0 then begin
          let start = f.bvh_right.(ni) in
          for i = start to start + count - 1 do
            let t = f.bvh_order.(i) in
            if lb2 f.tri_bbox (t * 6) < f.qbest then consider t
          done
        end else begin
          f.qstack.(!sp) <- f.bvh_left.(ni);
          f.qstack.(!sp + 1) <- f.bvh_right.(ni);
          sp := !sp + 2
        end
      end
    done;
    f.qsign *. sqrt f.qbest
  end

let sparse_sign_point f (px, py, pz) =
  (* grid-aligned points usually hit the sign blocks *)
  let (ox, oy, oz) = f.sorigin in
  let gx = (px -. ox) /. f.scell and gy = (py -. oy) /. f.scell
  and gz = (pz -. oz) /. f.scell in
  let ix = int_of_float (Float.round gx)
  and iy = int_of_float (Float.round gy)
  and iz = int_of_float (Float.round gz) in
  if abs_float (gx -. float_of_int ix) < 1e-6
     && abs_float (gy -. float_of_int iy) < 1e-6
     && abs_float (gz -. float_of_int iz) < 1e-6 then begin
    let key = spack (sdiv ix sblock) (sdiv iy sblock)
                (sdiv iz sblock) in
    let idx = (smod iz sblock * sblock + smod iy sblock) * sblock
              + smod ix sblock in
    match Hashtbl.find_opt f.blocks key with
    | Some b -> if b.(idx) < 0. then -1. else 1.
    | None ->
        (match Hashtbl.find_opt f.sign_blocks key with
         | Some bs -> if Bytes.get bs idx = '\001' then -1. else 1.
         | None ->
             if sparse_query f px py pz < 0. then -1. else 1.)
  end else
    if sparse_query f px py pz < 0. then -1. else 1.

let sparse_block_of f x y z =
  let key = spack (sdiv x sblock) (sdiv y sblock) (sdiv z sblock) in
  if f.last_valid && key = f.last_key then f.last_block
  else begin
    let b = Hashtbl.find_opt f.blocks key in
    f.last_key <- key; f.last_valid <- true; f.last_block <- b;
    b
  end

let sparse_get f x y z =
  match sparse_block_of f x y z with
  | Some b ->
      b.((smod z sblock * sblock + smod y sblock) * sblock
         + smod x sblock)
  | None ->
      let bkey = spack (sdiv x sblock) (sdiv y sblock)
                   (sdiv z sblock) in
      (match Hashtbl.find_opt f.sign_blocks bkey with
       | Some bs ->
           let idx = (smod z sblock * sblock + smod y sblock)
                     * sblock + smod x sblock in
           if Bytes.get bs idx = '\001' then -. f.band else f.band
       | None ->
      let key = spack x y z in
      let s = match Hashtbl.find_opt f.sign_cache key with
        | Some s -> s
        | None ->
            let s = sparse_sign_point f (sparse_world f x y z) in
            Hashtbl.replace f.sign_cache key s;
            s in
      s *. f.band)

let sparse_alloc f key =
  match Hashtbl.find_opt f.blocks key with
  | Some b -> b
  | None ->
      let (bx, by, bz) = sunpack key in
      let c = sparse_world f (bx * sblock + 4)
                (by * sblock + 4) (bz * sblock + 4) in
      let s = sparse_sign_point f c in
      let b = Array.make (sblock * sblock * sblock) (s *. f.band) in
      Hashtbl.replace f.blocks key b;
      f.last_key <- key; f.last_valid <- true;
      f.last_block <- Some b;
      let (lx, ly, lz) = f.slo and (hx, hy, hz) = f.shi in
      f.slo <- (min lx (bx * sblock), min ly (by * sblock),
                min lz (bz * sblock));
      f.shi <- (max hx (bx * sblock + sblock - 1),
                max hy (by * sblock + sblock - 1),
                max hz (bz * sblock + sblock - 1));
      b

let sparse_set f x y z v =
  let key = spack (sdiv x sblock) (sdiv y sblock) (sdiv z sblock) in
  let b = sparse_alloc f key in
  (* copy-on-write: a copied field shares block arrays
     until a brush actually touches the block *)
  let b = if Hashtbl.mem f.shared key then begin
      let b' = Array.copy b in
      Hashtbl.replace f.blocks key b';
      Hashtbl.remove f.shared key;
      f.last_key <- key; f.last_valid <- true;
      f.last_block <- Some b';
      b'
    end else b in
  Hashtbl.replace f.dirty key ();
  b.((smod z sblock * sblock + smod y sblock) * sblock
     + smod x sblock) <- v

(* cheap copy for the sculpt chain cache: block arrays are
   shared copy-on-write, sign blocks/cache and the extract
   cache are immutable and shared outright, so a dab that
   touches a few blocks copies only those *)
let sparse_copy f =
  let blocks = Hashtbl.copy f.blocks in
  let shared = Hashtbl.create (Hashtbl.length blocks) in
  Hashtbl.iter (fun k _ -> Hashtbl.replace shared k ()) blocks;
  { f with blocks; shared;
           dirty = Hashtbl.create 64;
           last_valid = false; last_block = None }

external sculpt_normals :
  float array -> int array -> float array -> float array ->
  float array -> float array -> unit
  = "caml_sculpt_normals_byte" "caml_sculpt_normals"

external weld_corners :
  float array -> float array -> float -> int array * int
  = "caml_weld_corners"
external candidate_blocks :
  float array -> float array -> int array
  = "caml_candidate_blocks"
external build_bvh :
  float array -> float array ->
  float array * int array * int array * int array * int array
  = "caml_build_bvh"

external extract_gen :
  int array -> float array -> int array -> bytes ->
  int array -> float array -> float array ->
  int array * int array * float array * int array
  = "caml_extract_gen_bc" "caml_extract_gen"

external assemble_quads :
  int array -> float array -> int array ->
  float array * int array
  = "caml_assemble_quads"

external weld_split :
  float array -> float -> float array * int array
  = "caml_weld_split"

external sculpt_fill :
  float array -> int array -> float array -> float array ->
  float array -> float array -> int array -> float array ->
  int array -> unit
  = "caml_sculpt_fill_byte" "caml_sculpt_fill"

let sparse_of_tris tris ~cell =
  let n = Array.length tris / 9 in
  if n = 0 then invalid_arg "Sculpt.sparse_of_tris: empty mesh";
  if cell <= 0. then invalid_arg "Sculpt.sparse_of_tris: cell <= 0";
  let dbg = Sys.getenv_opt "OCBL_DEBUG" <> None in
  let t_start = Sys.time () in
  let lo = [| 1e30; 1e30; 1e30 |] and hi = [| -1e30; -1e30; -1e30 |] in
  for i = 0 to n * 3 - 1 do
    for a = 0 to 2 do
      let v = tris.(i * 3 + a) in
      if v < lo.(a) then lo.(a) <- v;
      if v > hi.(a) then hi.(a) <- v
    done
  done;
  let band = cell *. 3. in
  let f = { scell = cell;
            sorigin = (lo.(0) -. band, lo.(1) -. band, lo.(2) -. band);
            band;
            blocks = Hashtbl.create 4096;
            sign_blocks = Hashtbl.create 4096;
            dirty = Hashtbl.create 64;
            shared = Hashtbl.create 16;
            extract_cache = None;
            tris;
            corner_id = [||];
            vnorm_acc = [||];
            enorm_tri = [||];
            fnorm = [||];
            sign_cache = Hashtbl.create 4096;
            ring_done = false;
            slo = (max_int, max_int, max_int);
            shi = (min_int, min_int, min_int);
            bvh_bbox = [||]; bvh_left = [||]; bvh_right = [||];
            bvh_count = [||]; bvh_order = [||]; tri_bbox = [||];
            hint = 0;
            qstack = Array.make 256 0;
            qout = Array.make 3 0.;
            qvals = Array.make 8 0.;
            qfeat = 0; qid1 = 0; qid2 = 0;
            qbest = 1e30; qsign = 1.;
            last_key = 0; last_valid = false; last_block = None } in
  (* weld corners (quantised int key, ~0.5um) for
     angle-weighted pseudo-normals (Baerentzen & Aanaes),
     computed in C with tri bboxes *)
  let range = max (hi.(0) -. lo.(0))
                (max (hi.(1) -. lo.(1)) (hi.(2) -. lo.(2))) in
  let qscale = 1048575. /. max range 1e-12 in
  let (corner_id, nvid) = weld_corners tris lo qscale in
  let vnorm_acc = Array.make (nvid * 3) 0. in
  let fnorm = Array.make (n * 3) 0. in
  let enorm_tri = Array.make (n * 9) 0. in
  let tri_bbox = Array.make (n * 6) 0. in
  sculpt_normals tris corner_id vnorm_acc fnorm enorm_tri
    tri_bbox;
  f.corner_id <- corner_id;
  f.vnorm_acc <- vnorm_acc;
  f.enorm_tri <- enorm_tri;
  f.fnorm <- fnorm;
  f.tri_bbox <- tri_bbox;
  let (bvh_bbox, bvh_left, bvh_right, bvh_count, order) =
    build_bvh tris tri_bbox in
  f.bvh_bbox <- bvh_bbox; f.bvh_left <- bvh_left;
  f.bvh_right <- bvh_right; f.bvh_count <- bvh_count;
  f.bvh_order <- order;
  if dbg then Printf.eprintf "sparse_of_tris: bvh %.2fs\n%!"
    (Sys.time () -. t_start);
  (* candidate blocks: blocks touching a triangle, dilated
     by two blocks (band = 4 cells < block = 8 cells, so
     every band point lies in a dilated block; the second
     ring becomes sign-only blocks for extract corners).
     The C kernel fills them with exact BVH-equivalent
     signed distance via a bucket grid; distance work is
     bounded by surface blocks, never by triangles x
     band-box volume. *)
  let (ox, oy, oz) = f.sorigin in
  let coords = candidate_blocks tri_bbox [| ox; oy; oz; cell |] in
  let ncand = Array.length coords / 3 in
  let cand = Array.init ncand (fun i ->
    spack coords.(i*3) coords.(i*3+1) coords.(i*3+2)) in
  if dbg then Printf.eprintf
    "sparse_of_tris: candidate blocks %d %.2fs\n%!"
    ncand (Sys.time () -. t_start);
  let params = [| ox; oy; oz; cell; band |] in
  let out = Array.make (ncand * 512) 0. in
  let near = Array.make ncand 0 in
  begin
    sculpt_fill tris corner_id vnorm_acc fnorm enorm_tri
      params coords out near;
    for i = 0 to ncand - 1 do
      let key = cand.(i) in
      if near.(i) <> 0 then begin
        Hashtbl.replace f.blocks key
          (Array.sub out (i * 512) 512);
        let (bx, by, bz) = sunpack key in
        let (lx, ly, lz) = f.slo and (hx, hy, hz) = f.shi in
        f.slo <- (min lx (bx * sblock), min ly (by * sblock),
                  min lz (bz * sblock));
        f.shi <- (max hx (bx * sblock + sblock - 1),
                  max hy (by * sblock + sblock - 1),
                  max hz (bz * sblock + sblock - 1))
      end else begin
        let bs = Bytes.make 512 '\000' in
        for j = 0 to 511 do
          if out.(i * 512 + j) < 0. then Bytes.set bs j '\001'
        done;
        Hashtbl.replace f.sign_blocks key bs
      end
    done
  end;
  f.last_valid <- false; f.last_block <- None;
  if dbg then Printf.eprintf
    "sparse_of_tris: stored blocks %d sign blocks %d total %.2fs\n%!"
    (Hashtbl.length f.blocks) (Hashtbl.length f.sign_blocks)
    (Sys.time () -. t_start);
  f

let sparse_block_count f = Hashtbl.length f.blocks

(* apply [fn world cur -> new] to every grid point in the
   world bbox, allocating blocks as needed *)
let sparse_apply f ~lo:(lx, ly, lz) ~hi:(hx, hy, hz) fn =
  let (ox, oy, oz) = f.sorigin in
  let x0 = int_of_float (floor ((lx -. ox) /. f.scell))
  and x1 = int_of_float (ceil ((hx -. ox) /. f.scell)) in
  let y0 = int_of_float (floor ((ly -. oy) /. f.scell))
  and y1 = int_of_float (ceil ((hy -. oy) /. f.scell)) in
  let z0 = int_of_float (floor ((lz -. oz) /. f.scell))
  and z1 = int_of_float (ceil ((hz -. oz) /. f.scell)) in
  for bz = sdiv z0 sblock to sdiv z1 sblock do
    for by = sdiv y0 sblock to sdiv y1 sblock do
      for bx = sdiv x0 sblock to sdiv x1 sblock do
        Hashtbl.replace f.dirty (spack bx by bz) ()
      done
    done
  done;
  for z = z0 to z1 do
    for y = y0 to y1 do
      for x = x0 to x1 do
        let cur = sparse_get f x y z in
        let v = fn (sparse_world f x y z) cur in
        if v <> cur then sparse_set f x y z v
      done
    done
  done

let sparse_brush f brush ~centre:(cx, cy, cz) ~radius ~strength =
  (* smooth reads pre-edit neighbours: snapshot the bbox *)
  let snap = match brush with
    | Smooth _ ->
        let tbl = Hashtbl.create 256 in
        sparse_apply f
          ~lo:(cx -. radius -. f.scell, cy -. radius -. f.scell,
               cz -. radius -. f.scell)
          ~hi:(cx +. radius +. f.scell, cy +. radius +. f.scell,
               cz +. radius +. f.scell)
          (fun p cur -> Hashtbl.replace tbl p cur; cur);
        Some tbl
    | _ -> None in
  sparse_apply f
    ~lo:(cx -. radius, cy -. radius, cz -. radius)
    ~hi:(cx +. radius, cy +. radius, cz +. radius)
    (fun (wx, wy, wz) cur ->
      let dist = sqrt ((wx -. cx) ** 2. +. (wy -. cy) ** 2.
                       +. (wz -. cz) ** 2.) in
      if dist >= radius then cur
      else begin
        let u = dist /. radius in
        let fall = strength *. (1. -. u *. u) *. (1. -. u *. u) in
        match brush with
        | Add k ->
            let sphere = dist -. radius *. 0.85 in
            cur +. fall *. (smin k cur sphere -. cur)
        | Subtract k ->
            let sphere = dist -. radius *. 0.85 in
            cur +. fall *. (smax k cur (-. sphere) -. cur)
        | Smooth _ ->
            let sget dx dy dz =
              match snap with
              | Some tbl ->
                  (try Hashtbl.find tbl
                         (wx +. dx, wy +. dy, wz +. dz)
                   with Not_found -> cur)
              | None -> cur in
            let c = f.scell in
            let avg = (sget (-.c) 0. 0. +. sget c 0. 0.
                       +. sget 0. (-.c) 0. +. sget 0. c 0.
                       +. sget 0. 0. (-.c) +. sget 0. 0. c) /. 6. in
            cur +. fall *. (avg -. cur)
        | Pinch _ ->
            cur +. fall *. (dist -. radius *. 0.5) *. 0.8
      end)

let sparse_stroke f brush ~a ~b ~radius ~strength =
  if a = b then sparse_brush f brush ~centre:a ~radius ~strength
  else begin
    let len = vlen (vsub b a) in
    let n = max 1 (int_of_float (ceil (len /. max 1e-9
                                         (radius *. 0.35)))) in
    for i = 0 to n do
      let t = float_of_int i /. float_of_int n in
      sparse_brush f brush ~centre:(vadd a (vscale t (vsub b a)))
        ~radius ~strength
    done
  end

let sparse_cut f ~lo ~hi cutter soft =
  sparse_apply f ~lo ~hi (fun p cur ->
    let c = cutter p in
    if c < 0.5 then smax soft cur (-. c) else cur)

let sparse_extent f =
  let (lx, ly, lz) = f.slo and (hx, hy, hz) = f.shi in
  (sparse_world f lx ly lz, sparse_world f hx hy hz)

(* surface nets over stored blocks; missing corners take
   the exact sign at band magnitude, so the shell closes
   across block boundaries.  Incremental: only dirty
   blocks (brush bbox) and their ring are regenerated,
   other edge quads are reused from the last extract. *)
(* Extract entries: per sign-changing edge a quad whose four
   vertices are (cell, inside-component) pairs -- manifold
   surface nets: a cell whose inside corners form several
   components gets one vertex per component, so checkerboard
   configurations do not create non-manifold edges.
   Entries are flat arrays (ekeys, vkeys 8/entry, pos
   12/entry, flips) for the incremental cache. *)
let sparse_extract_entries f =
  let dbg = Sys.getenv_opt "OCBL_DEBUG" <> None in
  let t0 = Sys.time () in
  let gen keep =
    (* C generation over flat block/sign arrays *)
    let bkeys = Array.of_list
        (Hashtbl.fold (fun k _ acc -> k :: acc) f.blocks []) in
    Array.sort compare bkeys;
    let nb = Array.length bkeys in
    let bcoords = Array.make (nb * 3) 0 in
    let bdata = Array.make (nb * 512) 0. in
    Array.iteri (fun i k ->
      let (bx, by, bz) = sunpack k in
      bcoords.(i*3) <- bx; bcoords.(i*3+1) <- by;
      bcoords.(i*3+2) <- bz;
      Array.blit (Hashtbl.find f.blocks k) 0 bdata (i * 512) 512)
      bkeys;
    let skeys = Array.of_list
        (Hashtbl.fold (fun k _ acc -> k :: acc) f.sign_blocks []) in
    Array.sort compare skeys;
    let ns = Array.length skeys in
    let scoords = Array.make (ns * 3) 0 in
    let sdata = Bytes.make (ns * 512) '\000' in
    Array.iteri (fun i k ->
      let (bx, by, bz) = sunpack k in
      scoords.(i*3) <- bx; scoords.(i*3+1) <- by;
      scoords.(i*3+2) <- bz;
      Bytes.blit (Hashtbl.find f.sign_blocks k) 0 sdata
        (i * 512) 512) skeys;
    let keep_keys = Array.of_list
        (Hashtbl.fold (fun k _ acc ->
           if keep k then k :: acc else acc) f.blocks []) in
    Array.sort compare keep_keys;
    let keep_coords = Array.make (Array.length keep_keys * 3) 0 in
    Array.iteri (fun i k ->
      let (bx, by, bz) = sunpack k in
      keep_coords.(i*3) <- bx; keep_coords.(i*3+1) <- by;
      keep_coords.(i*3+2) <- bz) keep_keys;
    let (ox, oy, oz) = f.sorigin in
    extract_gen bcoords bdata scoords sdata keep_coords
      [| ox; oy; oz; f.scell; f.band |] f.tris in
  let entries = match f.extract_cache with
    | Some cached when Hashtbl.length f.dirty = 0 -> cached
    | Some (ce, cv, cp, cf) ->
        let expanded = Hashtbl.create 256 in
        Hashtbl.iter (fun k () ->
          let (bx, by, bz) = sunpack k in
          for dz = -1 to 1 do for dy = -1 to 1 do
            for dx = -1 to 1 do
              Hashtbl.replace expanded
                (spack (bx+dx) (by+dy) (bz+dz)) ()
            done
          done done) f.dirty;
        let keep = Array.make (Array.length ce) false in
        let nkeep = ref 0 in
        for i = 0 to Array.length ce - 1 do
          let (x3, y, z) = sunpack ce.(i) in
          let x = sdiv x3 3 in
          if not (Hashtbl.mem expanded
                    (spack (sdiv x sblock) (sdiv y sblock)
                       (sdiv z sblock)))
          then begin keep.(i) <- true; incr nkeep end
        done;
        let (fe, fv, fp, ff) =
          gen (fun k -> Hashtbl.mem expanded k) in
        let nfresh = Array.length fe in
        let total = !nkeep + nfresh in
        let ekeys = Array.make total 0 in
        let vkeys = Array.make (total * 8) 0 in
        let pos = Array.make (total * 12) 0. in
        let flips = Array.make total 0 in
        let dst = ref 0 in
        for i = 0 to Array.length ce - 1 do
          if keep.(i) then begin
            ekeys.(!dst) <- ce.(i);
            Array.blit cv (i * 8) vkeys (!dst * 8) 8;
            Array.blit cp (i * 12) pos (!dst * 12) 12;
            flips.(!dst) <- cf.(i);
            incr dst
          end
        done;
        Array.blit fe 0 ekeys !dst nfresh;
        Array.blit fv 0 vkeys (!dst * 8) (nfresh * 8);
        Array.blit fp 0 pos (!dst * 12) (nfresh * 12);
        Array.blit ff 0 flips !dst nfresh;
        if dbg then Printf.eprintf
          "sparse_extract: dirty %d expanded %d retained %d \
           fresh %d %.2fs\n%!"
          (Hashtbl.length f.dirty) (Hashtbl.length expanded)
          !nkeep nfresh (Sys.time () -. t0);
        (ekeys, vkeys, pos, flips)
    | None -> gen (fun _ -> true) in
  f.extract_cache <- Some entries;
  Hashtbl.clear f.dirty;
  if dbg then begin
    let (ce, _, _, _) = entries in
    Printf.eprintf "sparse_extract: entries %d total %.2fs\n%!"
      (Array.length ce) (Sys.time () -. t0)
  end;
  entries

let sparse_extract_indexed f =
  let (_, vkeys, pos, flips) = sparse_extract_entries f in
  assemble_quads vkeys pos flips

let sparse_extract f =
  let (verts, fidx) = sparse_extract_indexed f in
  let flat = Array.make (Array.length fidx * 3) 0. in
  Array.iteri (fun i vi ->
    flat.(i*3) <- verts.(vi*3);
    flat.(i*3+1) <- verts.(vi*3+1);
    flat.(i*3+2) <- verts.(vi*3+2)) fidx;
  flat

let sparse_sample f (x, y, z) =
  let (ox, oy, oz) = f.sorigin in
  let gx = (x -. ox) /. f.scell and gy = (y -. oy) /. f.scell
  and gz = (z -. oz) /. f.scell in
  let x0 = int_of_float (floor gx) and y0 = int_of_float (floor gy)
  and z0 = int_of_float (floor gz) in
  let tx = gx -. float_of_int x0 and ty = gy -. float_of_int y0
  and tz = gz -. float_of_int z0 in
  let g i j k = sparse_get f i j k in
  let lerp a b t = a +. (b -. a) *. t in
  lerp (lerp (lerp (g x0 y0 z0) (g (x0+1) y0 z0) tx)
             (lerp (g x0 (y0+1) z0) (g (x0+1) (y0+1) z0) tx) ty)
       (lerp (lerp (g x0 y0 (z0+1)) (g (x0+1) y0 (z0+1)) tx)
             (lerp (g x0 (y0+1) (z0+1)) (g (x0+1) (y0+1) (z0+1)) tx) ty)
       tz

let sparse_carve_facet f ~point ~normal ?radius ?(soft = 0.) () =
  let n = vnorm normal in
  let (lo, hi) = match radius with
    | None -> sparse_extent f
    | Some r ->
        let (px, py, pz) = point in
        ((px -. r, py -. r, pz -. r), (px +. r, py +. r, pz +. r)) in
  sparse_cut f ~lo ~hi (fun p ->
    let plane = -. vdot (vsub p point) n in
    match radius with
    | None -> plane
    | Some r -> max plane (vlen (vsub p point) -. r)) soft

let sparse_carve_knife f ~a ~b ~normal ~width ~depth ?(soft = 0.) () =
  let n = vnorm normal in
  if width <= 0. || depth <= 0. then
    invalid_arg "Sculpt.sparse_carve_knife: width/depth must be > 0";
  let pad = width +. depth +. f.scell *. 2. in
  let lo = (min (let (x,_,_) = a in x) (let (x,_,_) = b in x) -. pad,
            min (let (_,y,_) = a in y) (let (_,y,_) = b in y) -. pad,
            min (let (_,_,z) = a in z) (let (_,_,z) = b in z) -. pad) in
  let hi = (max (let (x,_,_) = a in x) (let (x,_,_) = b in x) +. pad,
            max (let (_,y,_) = a in y) (let (_,y,_) = b in y) +. pad,
            max (let (_,_,z) = a in z) (let (_,_,z) = b in z) +. pad) in
  sparse_cut f ~lo ~hi (fun p ->
    let (d, q, _) = seg_closest a b p in
    let h = vdot (vsub p q) n in
    max (d -. width) (-. (h +. depth *. (1. -. d /. width)))) soft

let sparse_carve_gouge f ~a ~b ~normal ~radius ~depth ?(soft = 0.) () =
  let n = vnorm normal in
  if radius <= 0. || depth <= 0. then
    invalid_arg "Sculpt.sparse_carve_gouge: radius/depth must be > 0";
  let off = vscale (radius -. depth) n in
  let pad = radius +. f.scell *. 2. in
  let lo = (min (let (x,_,_) = a in x) (let (x,_,_) = b in x) -. pad,
            min (let (_,y,_) = a in y) (let (_,y,_) = b in y) -. pad,
            min (let (_,_,z) = a in z) (let (_,_,z) = b in z) -. pad) in
  let hi = (max (let (x,_,_) = a in x) (let (x,_,_) = b in x) +. pad,
            max (let (_,y,_) = a in y) (let (_,y,_) = b in y) +. pad,
            max (let (_,_,z) = a in z) (let (_,_,z) = b in z) +. pad) in
  sparse_cut f ~lo ~hi (fun p ->
    sdf_capsule (vadd a off) (vadd b off) radius p) soft

let sparse_carve_chisel f ~point ~normal ~dir ~width ~length ~depth
    ?(soft = 0.) () =
  let n = vnorm normal in
  let u = vnorm (vsub dir (vscale (vdot dir n) n)) in
  let v = vcross n u in
  if width <= 0. || length <= 0. || depth <= 0. then
    invalid_arg "Sculpt.sparse_carve_chisel: sizes must be > 0";
  let centre = vadd point (vscale (-. depth *. 0.5) n) in
  let pad = max length (max width depth) in
  let (px, py, pz) = point in
  sparse_cut f
    ~lo:(px -. pad, py -. pad, pz -. pad)
    ~hi:(px +. pad, py +. pad, pz +. pad)
    (fun p ->
      let q = vsub p centre in
      sdf_box (0., 0., 0.)
        (length *. 0.5, width *. 0.5, depth *. 0.5)
        (vdot q u, vdot q v, vdot q n)) soft

let sparse_carve_crease f ~a ~b ~width ~strength =
  sparse_stroke f (Pinch strength) ~a ~b ~radius:width ~strength

(* box-blur the stored narrow band (missing neighbours take
   the parity band value): morphological closing in SDF
   form, fills tunnels narrower than the blur radius *)
let sparse_blur f passes =
  (* blur mutates block arrays directly: unshare first,
     and the extract cache no longer applies *)
  Hashtbl.iter (fun k () ->
    match Hashtbl.find_opt f.blocks k with
    | Some b -> Hashtbl.replace f.blocks k (Array.copy b)
    | None -> ()) f.shared;
  Hashtbl.clear f.shared;
  f.extract_cache <- None;
  Hashtbl.clear f.dirty;
  f.last_valid <- false; f.last_block <- None;
  (* allocate a ring of blocks around the stored band so
     diffusion can move the surface into previously
     missing space (small tunnels actually fill) *)
  let rings = if f.ring_done then 0 else 1 in
  f.ring_done <- true;
  for _ = 1 to rings do
    let keys = Hashtbl.fold (fun k _ acc -> k :: acc) f.blocks [] in
    List.iter (fun k ->
      let (bx, by, bz) = sunpack k in
      for dz = -2 to 2 do for dy = -2 to 2 do for dx = -2 to 2 do
        let key = spack (bx + dx) (by + dy) (bz + dz) in
        if not (Hashtbl.mem f.blocks key) then begin
          let blk = sparse_alloc f key in
          for lz = 0 to sblock - 1 do
            for ly = 0 to sblock - 1 do
              for lx = 0 to sblock - 1 do
                let p = sparse_world f
                          ((bx + dx) * sblock + lx)
                          ((by + dy) * sblock + ly)
                          ((bz + dz) * sblock + lz) in
                blk.((lz * sblock + ly) * sblock + lx) <-
                  sparse_sign_point f p *. f.band
              done
            done
          done
        end
      done done done) keys
  done;
  if Sys.getenv_opt "OCBL_DEBUG" <> None then
    Printf.eprintf "blur: ring done blocks %d passes %d\n%!"
      (Hashtbl.length f.blocks) passes;
  for _ = 1 to passes do
    let updates = ref [] in
    Hashtbl.iter (fun k b ->
      let (bx, by, bz) = sunpack k in
      for lz = 0 to sblock - 1 do
        for ly = 0 to sblock - 1 do
          for lx = 0 to sblock - 1 do
            let x = bx * sblock + lx and y = by * sblock + ly
            and z = bz * sblock + lz in
            let avg = (sparse_get f (x-1) y z +. sparse_get f (x+1) y z
                       +. sparse_get f x (y-1) z +. sparse_get f x (y+1) z
                       +. sparse_get f x y (z-1) +. sparse_get f x y (z+1)
                       +. 2. *. b.((lz * sblock + ly) * sblock + lx))
                      /. 8. in
            updates := (x, y, z, avg) :: !updates
          done
        done
      done) f.blocks;
    List.iter (fun (x, y, z, v) -> sparse_set f x y z v) !updates;
    if Sys.getenv_opt "OCBL_DEBUG" <> None then
      Printf.eprintf "blur: pass done\n%!"
  done
