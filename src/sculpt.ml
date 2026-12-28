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
  if total > 2_000_000 then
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
  let bbox_lb2 b (px, py, pz) =
    let dx = max (b.(0) -. px) (px -. b.(3)) in
    let dy = max (b.(1) -. py) (py -. b.(4)) in
    let dz = max (b.(2) -. pz) (pz -. b.(5)) in
    let dx = max dx 0. and dy = max dy 0. and dz = max dz 0. in
    dx *. dx +. dy *. dy +. dz *. dz in
  let hint = ref 0 in
  let stack = Array.make 128 0 in
  for z = 0 to f.nz - 1 do
    for y = 0 to f.ny - 1 do
      for x = 0 to f.nx - 1 do
        let p = world f x y z in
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
          if bbox_lb2 b p < !best then begin
            if count > 0 then begin
              for i = right_or_start
                  to right_or_start + count - 1 do
                let t = order.(i) in
                if bbox_lb2 tri_bbox.(t) p < !best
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
        let p = world f x y z in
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
  blocks : (int * int * int, float array) Hashtbl.t;
  parity : (int * int * int, float) Hashtbl.t;
  tris : float array;
  mutable buckets : (int * int * int, int list) Hashtbl.t;
  mutable corner_id : int array;
  mutable vnorm_acc : (float * float * float) array;
  mutable enorm_acc : (int * int, float * float * float) Hashtbl.t;
  mutable fnorm : (float * float * float) array;
  sign_cache : (int * int * int, float) Hashtbl.t;
  mutable ring_done : bool;
  mutable slo : int * int * int;
  mutable shi : int * int * int;
}

let sblock = 8
let sdiv a b = if a >= 0 then a / b else - ((-a + b - 1) / b)
let smod a b = a - sdiv a b * b

let sparse_world f x y z =
  let (ox, oy, oz) = f.sorigin in
  (ox +. float_of_int x *. f.scell,
   oy +. float_of_int y *. f.scell,
   oz +. float_of_int z *. f.scell)

let sparse_block_of f x y z =
  let key = (sdiv x sblock, sdiv y sblock, sdiv z sblock) in
  match Hashtbl.find_opt f.blocks key with
  | Some b -> Some (key, b)
  | None -> None

(* ray parity at a point: +1 outside, -1 inside.  Three
   jittered axis rays, majority vote: a single ray through
   a shared edge/vertex double-counts and flips the sign
   of a whole missing block (holes in extraction). *)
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


(* sign at an exact point from the closest bucket triangle
   pseudo-normal; parity fallback far from the surface *)
let sparse_sign_point f p =
  let (ox, oy, oz) = f.sorigin in
  let (px, py, pz) = p in
  let bk v o = int_of_float (floor ((v -. o) /. f.band)) in
  let cands = try Hashtbl.find f.buckets (bk px ox, bk py oy, bk pz oz)
              with Not_found -> [] in
  match cands with
  | [] ->
      (* far from surface: block-centre parity, cached --
         exact parity per point is 3 rays x all triangles *)
      let key = (int_of_float (floor ((px -. ox) /. (f.band *. 2.))),
                 int_of_float (floor ((py -. oy) /. (f.band *. 2.))),
                 int_of_float (floor ((pz -. oz) /. (f.band *. 2.)))) in
      (match Hashtbl.find_opt f.parity key with
       | Some s -> s
       | None -> let s = sparse_parity f p in
                 Hashtbl.replace f.parity key s; s)
  | _ ->
      let bd = ref 1e30 and bs = ref 1. in
      List.iter (fun t ->
        let a = (f.tris.(t*9), f.tris.(t*9+1), f.tris.(t*9+2)) in
        let b = (f.tris.(t*9+3), f.tris.(t*9+4), f.tris.(t*9+5)) in
        let c = (f.tris.(t*9+6), f.tris.(t*9+7), f.tris.(t*9+8)) in
        let ab = vsub b a and ac = vsub c a and ap = vsub p a in
        let d1 = vdot ab ap and d2 = vdot ac ap in
        let enorm i j =
          try Hashtbl.find f.enorm_acc
                (if i < j then (i, j) else (j, i))
          with Not_found -> f.fnorm.(t) in
        let (q, pn) =
          if d1 <= 0. && d2 <= 0.
          then (a, f.vnorm_acc.(f.corner_id.(t*3)))
          else begin
            let bp = vsub p b in
            let d3 = vdot ab bp and d4 = vdot ac bp in
            if d3 >= 0. && d4 <= d3
            then (b, f.vnorm_acc.(f.corner_id.(t*3+1)))
            else begin
              let vc = d1 *. d4 -. d3 *. d2 in
              if vc <= 0. && d1 >= 0. && d3 <= 0. then
                (vadd a (vscale (d1 /. (d1 -. d3)) ab),
                 enorm f.corner_id.(t*3) f.corner_id.(t*3+1))
              else begin
                let cp = vsub p c in
                let d5 = vdot ab cp and d6 = vdot ac cp in
                if d6 >= 0. && d5 <= d6
                then (c, f.vnorm_acc.(f.corner_id.(t*3+2)))
                else begin
                  let vb = d5 *. d2 -. d1 *. d6 in
                  if vb <= 0. && d2 >= 0. && d6 <= 0. then
                    (vadd a (vscale (d2 /. (d2 -. d6)) ac),
                     enorm f.corner_id.(t*3) f.corner_id.(t*3+2))
                  else begin
                    let va = d3 *. d6 -. d5 *. d4 in
                    if va <= 0. && (d4 -. d3) >= 0.
                       && (d5 -. d6) >= 0. then
                      (vadd b (vscale ((d4 -. d3)
                                       /. ((d4 -. d3) +. (d5 -. d6)))
                                 (vsub c b)),
                       enorm f.corner_id.(t*3+1) f.corner_id.(t*3+2))
                    else begin
                      let denom = 1. /. (va +. vb +. vc) in
                      (vadd a (vadd (vscale (vb *. denom) ab)
                                    (vscale (vc *. denom) ac)),
                       f.fnorm.(t))
                    end
                  end
                end
              end
            end
          end in
        let d2 = vdot (vsub p q) (vsub p q) in
        if d2 < !bd then begin
          bd := d2;
          bs := if vdot (vsub p q) pn < 0. then -1. else 1.
        end) cands;
      !bs

let sparse_get f x y z =
  match sparse_block_of f x y z with
  | Some (_, b) ->
      b.((smod z sblock * sblock + smod y sblock) * sblock
         + smod x sblock)
  | None ->
      (* exact-point sign, cached: block-centre parity is
         wrong for corners near concavities and inflates
         the extracted shell *)
      let s = match Hashtbl.find_opt f.sign_cache (x, y, z) with
        | Some s -> s
        | None ->
            let p = sparse_world f x y z in
            let s = sparse_sign_point f p in
            Hashtbl.replace f.sign_cache (x, y, z) s;
            s in
      s *. f.band

let sparse_alloc f key =
  match Hashtbl.find_opt f.blocks key with
  | Some b -> b
  | None ->
      let (bx, by, bz) = key in
      let s = match Hashtbl.find_opt f.parity key with
        | Some s -> s
        | None ->
            let c = sparse_world f (bx * sblock + 4)
                      (by * sblock + 4) (bz * sblock + 4) in
            let s = sparse_parity f c in
            Hashtbl.replace f.parity key s;
            s in
      let b = Array.make (sblock * sblock * sblock) (s *. f.band) in
      Hashtbl.replace f.blocks key b;
      let (lx, ly, lz) = f.slo and (hx, hy, hz) = f.shi in
      f.slo <- (min lx (bx * sblock), min ly (by * sblock),
                min lz (bz * sblock));
      f.shi <- (max hx (bx * sblock + sblock - 1),
                max hy (by * sblock + sblock - 1),
                max hz (bz * sblock + sblock - 1));
      b

let sparse_set f x y z v =
  let key = (sdiv x sblock, sdiv y sblock, sdiv z sblock) in
  let b = sparse_alloc f key in
  b.((smod z sblock * sblock + smod y sblock) * sblock
     + smod x sblock) <- v

let sparse_of_tris tris ~cell =
  let n = Array.length tris / 9 in
  if n = 0 then invalid_arg "Sculpt.sparse_of_tris: empty mesh";
  if cell <= 0. then invalid_arg "Sculpt.sparse_of_tris: cell <= 0";
  let lo = [| 1e30; 1e30; 1e30 |] and hi = [| -1e30; -1e30; -1e30 |] in
  for i = 0 to n * 3 - 1 do
    for a = 0 to 2 do
      let v = tris.(i * 3 + a) in
      if v < lo.(a) then lo.(a) <- v;
      if v > hi.(a) then hi.(a) <- v
    done
  done;
  let band = cell *. 4. in
  let f = { scell = cell;
            sorigin = (lo.(0) -. band, lo.(1) -. band, lo.(2) -. band);
            band;
            blocks = Hashtbl.create 1024;
            parity = Hashtbl.create 256;
            tris;
            buckets = Hashtbl.create 16;
            corner_id = [||];
            vnorm_acc = [||];
            enorm_acc = Hashtbl.create 16;
            fnorm = [||];
            sign_cache = Hashtbl.create 4096;
            ring_done = false;
            slo = (max_int, max_int, max_int);
            shi = (min_int, min_int, min_int) } in
  (* splat triangles into band points: best distance + sign
     from the closest triangle normal, as field_of_tris *)
  let best = Hashtbl.create 4096 in
  (* angle-weighted pseudo-normals (Baerentzen & Aanaes):
     face-normal sign flips across edge extensions on
     coarse meshes, creating false inside blobs/handles *)
  let weld = Hashtbl.create 4096 in
  let corner_id = Array.make (n * 3) 0 in
  let nvid = ref 0 in
  for i = 0 to n * 3 - 1 do
    let k = (tris.(i*3), tris.(i*3+1), tris.(i*3+2)) in
    corner_id.(i) <- (match Hashtbl.find_opt weld k with
      | Some id -> id
      | None -> let id = !nvid in incr nvid;
                Hashtbl.replace weld k id; id)
  done;
  let vnorm_acc = Array.make !nvid (0., 0., 0.) in
  let enorm_acc = Hashtbl.create 4096 in
  let fnorm = Array.make n (0., 0., 0.) in
  for t = 0 to n - 1 do
    let a = (tris.(t*9), tris.(t*9+1), tris.(t*9+2)) in
    let b = (tris.(t*9+3), tris.(t*9+4), tris.(t*9+5)) in
    let c = (tris.(t*9+6), tris.(t*9+7), tris.(t*9+8)) in
    let fn = let cr = vcross (vsub b a) (vsub c a) in
             if vlen cr < 1e-12 then (0., 0., 0.) else vnorm cr in
    fnorm.(t) <- fn;
    let corner p q r id =
      let u0 = vsub q p and v0 = vsub r p in
      if vlen u0 > 1e-9 && vlen v0 > 1e-9 then begin
        let u = vnorm u0 and v = vnorm v0 in
        let ang = acos (max (-1.) (min 1. (vdot u v))) in
        vnorm_acc.(id) <- vadd vnorm_acc.(id) (vscale ang fn)
      end in
    corner a b c corner_id.(t*3);
    corner b c a corner_id.(t*3+1);
    corner c a b corner_id.(t*3+2);
    let edge i j =
      let k = if i < j then (i, j) else (j, i) in
      let cur = try Hashtbl.find enorm_acc k
                with Not_found -> (0., 0., 0.) in
      Hashtbl.replace enorm_acc k (vadd cur fn) in
    edge corner_id.(t*3) corner_id.(t*3+1);
    edge corner_id.(t*3+1) corner_id.(t*3+2);
    edge corner_id.(t*3+2) corner_id.(t*3)
  done;
  let closest p t =
    let a = (tris.(t*9), tris.(t*9+1), tris.(t*9+2)) in
    let b = (tris.(t*9+3), tris.(t*9+4), tris.(t*9+5)) in
    let c = (tris.(t*9+6), tris.(t*9+7), tris.(t*9+8)) in
    let ab = vsub b a and ac = vsub c a and ap = vsub p a in
    let d1 = vdot ab ap and d2 = vdot ac ap in
    if d1 <= 0. && d2 <= 0. then (a, vnorm_acc.(corner_id.(t*3)))
    else begin
      let bp = vsub p b in
      let d3 = vdot ab bp and d4 = vdot ac bp in
      if d3 >= 0. && d4 <= d3 then (b, vnorm_acc.(corner_id.(t*3+1)))
      else begin
        let vc = d1 *. d4 -. d3 *. d2 in
        if vc <= 0. && d1 >= 0. && d3 <= 0. then
          let tt = d1 /. (d1 -. d3) in
          (vadd a (vscale tt ab),
           (let i = corner_id.(t*3) and j = corner_id.(t*3+1) in
            try Hashtbl.find enorm_acc
                  (if i < j then (i, j) else (j, i))
            with Not_found -> fnorm.(t)))
        else begin
          let cp = vsub p c in
          let d5 = vdot ab cp and d6 = vdot ac cp in
          if d6 >= 0. && d5 <= d6 then (c, vnorm_acc.(corner_id.(t*3+2)))
          else begin
            let vb = d5 *. d2 -. d1 *. d6 in
            if vb <= 0. && d2 >= 0. && d6 <= 0. then
              let tt = d2 /. (d2 -. d6) in
              (vadd a (vscale tt ac),
               (let i = corner_id.(t*3) and j = corner_id.(t*3+2) in
                try Hashtbl.find enorm_acc
                      (if i < j then (i, j) else (j, i))
                with Not_found -> fnorm.(t)))
            else begin
              let va = d3 *. d6 -. d5 *. d4 in
              if va <= 0. && (d4 -. d3) >= 0. && (d5 -. d6) >= 0. then
                let tt = (d4 -. d3) /. ((d4 -. d3) +. (d5 -. d6)) in
                (vadd b (vscale tt (vsub c b)),
                 (let i = corner_id.(t*3+1)
                  and j = corner_id.(t*3+2) in
                  try Hashtbl.find enorm_acc
                        (if i < j then (i, j) else (j, i))
                  with Not_found -> fnorm.(t)))
              else begin
                let denom = 1. /. (va +. vb +. vc) in
                (vadd a (vadd (vscale (vb *. denom) ab)
                              (vscale (vc *. denom) ac)),
                 fnorm.(t))
              end
            end
          end
        end
      end
    end in
  let (ox, oy, oz) = f.sorigin in
  let buckets = Hashtbl.create 4096 in
  f.buckets <- buckets;
  f.corner_id <- corner_id;
  f.vnorm_acc <- vnorm_acc;
  f.enorm_acc <- enorm_acc;
  f.fnorm <- fnorm;
  for t = 0 to n - 1 do
    let tlo = [| 1e30; 1e30; 1e30 |] and thi = [| -1e30; -1e30; -1e30 |] in
    for j = 0 to 2 do
      for a = 0 to 2 do
        let v = tris.(t * 9 + j * 3 + a) in
        if v < tlo.(a) then tlo.(a) <- v;
        if v > thi.(a) then thi.(a) <- v
      done
    done;
    let gx0 = int_of_float (floor ((tlo.(0) -. band -. ox) /. cell))
    and gx1 = int_of_float (ceil ((thi.(0) +. band -. ox) /. cell)) in
    let gy0 = int_of_float (floor ((tlo.(1) -. band -. oy) /. cell))
    and gy1 = int_of_float (ceil ((thi.(1) +. band -. oy) /. cell)) in
    let gz0 = int_of_float (floor ((tlo.(2) -. band -. oz) /. cell))
    and gz1 = int_of_float (ceil ((thi.(2) +. band -. oz) /. cell)) in
    (* cap pathological huge triangles: they still get their
       surface points from neighbouring small triangles in
       practice; a single giant tri falls back to band sign *)
    let bk v o = int_of_float (floor ((v -. o) /. band)) in
    for bz = bk (tlo.(2) -. band) oz to bk (thi.(2) +. band) oz do
      for by = bk (tlo.(1) -. band) oy to bk (thi.(1) +. band) oy do
        for bx = bk (tlo.(0) -. band) ox to bk (thi.(0) +. band) ox do
          let l = try Hashtbl.find buckets (bx, by, bz)
                  with Not_found -> [] in
          if List.length l < 4096 then
            Hashtbl.replace buckets (bx, by, bz) (t :: l)
        done
      done
    done;
    if (gx1 - gx0) * (gy1 - gy0) * (gz1 - gz0) < 2_000_000 then
      for z = gz0 to gz1 do
        for y = gy0 to gy1 do
          for x = gx0 to gx1 do
            let p = sparse_world f x y z in
            let (q, pn) = closest p t in
            let d2 = vdot (vsub p q) (vsub p q) in
            if d2 < band *. band then begin
              let key = (x, y, z) in
              let cur = try Hashtbl.find best key
                        with Not_found -> (1e30, 1.) in
              if d2 < fst cur then begin
                let sign = if vdot (vsub p q) pn < 0. then -1. else 1. in
                Hashtbl.replace best key (d2, sign)
              end
            end
          done
        done
      done
  done;
  Hashtbl.iter (fun (x, y, z) (d2, sign) ->
    sparse_set f x y z (sign *. sqrt d2)) best;
  (* stored points outside the band kept the block-centre
     parity sign, which is wrong near concavities (false
     inside blobs -> extra handles): fix their sign from
     the closest bucket triangle *)
  let bk v o = int_of_float (floor ((v -. o) /. band)) in
  Hashtbl.iter (fun (bx, by, bz) blk ->
    for lz = 0 to sblock - 1 do
      for ly = 0 to sblock - 1 do
        for lx = 0 to sblock - 1 do
          let x = bx * sblock + lx and y = by * sblock + ly
          and z = bz * sblock + lz in
          if not (Hashtbl.mem best (x, y, z)) then begin
            let p = sparse_world f x y z in
            let (px, py, pz) = p in
            let cands = try Hashtbl.find buckets
                          (bk px ox, bk py oy, bk pz oz)
                        with Not_found -> [] in
            let bd = ref 1e30 and bs = ref 0. in
            List.iter (fun t ->
              let (q, pn) = closest p t in
              let d2 = vdot (vsub p q) (vsub p q) in
              if d2 < !bd then begin
                bd := d2;
                bs := if vdot (vsub p q) pn < 0. then -1. else 1.
              end) cands;
            if !bs <> 0. then
              blk.((lz * sblock + ly) * sblock + lx) <-
                !bs *. band
          end
        done
      done
    done) f.blocks;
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

(* surface nets over stored blocks; cells whose corners are
   all missing are skipped, missing corners take the parity
   band value, so the shell closes across block boundaries *)
let sparse_extract f =
  let vert_id = Hashtbl.create 4096 in
  let verts = ref [] and nv = ref 0 in
  let corners =
    [| (0,0,0); (1,0,0); (1,1,0); (0,1,0);
       (0,0,1); (1,0,1); (1,1,1); (0,1,1) |] in
  let edges =
    [| (0,1); (1,2); (2,3); (3,0); (4,5); (5,6); (6,7); (7,4);
       (0,4); (1,5); (2,6); (3,7) |] in
  let cell_vert x y z =
    match Hashtbl.find_opt vert_id (x, y, z) with
    | Some i -> i
    | None ->
        let vals = Array.map
          (fun (dx, dy, dz) -> sparse_get f (x+dx) (y+dy) (z+dz))
          corners in
        let inside = Array.exists (fun v -> v < 0.) vals in
        let outside = Array.exists (fun v -> v >= 0.) vals in
        if not (inside && outside) then begin
          Hashtbl.replace vert_id (x, y, z) (-1); -1
        end else begin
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
          let (ox, oy, oz) = f.sorigin in
          let v = (ox +. (!sx /. float_of_int !cnt) *. f.scell,
                   oy +. (!sy /. float_of_int !cnt) *. f.scell,
                   oz +. (!sz /. float_of_int !cnt) *. f.scell) in
          let i = !nv in incr nv;
          verts := v :: !verts;
          Hashtbl.replace vert_id (x, y, z) i;
          i
        end in
  (* candidate cells: every cell touching a stored block,
     plus the one-cell ring around them *)
  let cells = Hashtbl.create 8192 in
  Hashtbl.iter (fun (bx, by, bz) _ ->
    for z = bz * sblock - 1 to bz * sblock + sblock do
      for y = by * sblock - 1 to by * sblock + sblock do
        for x = bx * sblock - 1 to bx * sblock + sblock do
          Hashtbl.replace cells (x, y, z) ()
        done
      done
    done) f.blocks;
  Hashtbl.iter (fun (x, y, z) () -> ignore (cell_vert x y z)) cells;
  let tris = ref [] in
  let quad a b c d flip =
    if a >= 0 && b >= 0 && c >= 0 && d >= 0 then begin
      if flip then begin
        tris := (a, c, b) :: (a, d, c) :: !tris
      end else begin
        tris := (a, b, c) :: (a, c, d) :: !tris
      end
    end in
  (* lazy: quad cells just outside the candidate ring
     (parity sign flips between missing blocks) must still
     get their vertex, else the quad is dropped = hole *)
  let vid x y z = cell_vert x y z in
  (* quads around sign-changing grid edges whose cells are
     candidates; iterate edges from candidate cells *)
  Hashtbl.iter (fun (x, y, z) () ->
    let a = sparse_get f x y z in
    let bx = sparse_get f (x+1) y z in
    if (a < 0.) <> (bx < 0.) then
      quad (vid x (y-1) (z-1)) (vid x y (z-1))
           (vid x y z) (vid x (y-1) z) (a >= 0.);
    let by = sparse_get f x (y+1) z in
    if (a < 0.) <> (by < 0.) then
      quad (vid (x-1) y (z-1)) (vid x y (z-1))
           (vid x y z) (vid (x-1) y z) (a < 0.);
    let bz = sparse_get f x y (z+1) in
    if (a < 0.) <> (bz < 0.) then
      quad (vid (x-1) (y-1) z) (vid x (y-1) z)
           (vid x y z) (vid (x-1) y z) (a >= 0.)) cells;
  let verts = Array.of_list (List.rev !verts) in
  let flat = Array.make (List.length !tris * 9) 0. in
  List.iteri (fun i (a, b, c) ->
    List.iteri (fun j id ->
      let (x, y, z) = verts.(id) in
      flat.(i * 9 + j * 3) <- x;
      flat.(i * 9 + j * 3 + 1) <- y;
      flat.(i * 9 + j * 3 + 2) <- z) [a; b; c])
    (List.rev !tris);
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
  (* allocate a ring of blocks around the stored band so
     diffusion can move the surface into previously
     missing space (small tunnels actually fill) *)
  let rings = if f.ring_done then 0 else 1 in
  f.ring_done <- true;
  for _ = 1 to rings do
    let keys = Hashtbl.fold (fun k _ acc -> k :: acc) f.blocks [] in
    List.iter (fun (bx, by, bz) ->
      for dz = -1 to 1 do for dy = -1 to 1 do for dx = -1 to 1 do
        let key = (bx + dx, by + dy, bz + dz) in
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
  for _ = 1 to passes do
    let updates = ref [] in
    Hashtbl.iter (fun (bx, by, bz) b ->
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
    List.iter (fun (x, y, z, v) -> sparse_set f x y z v) !updates
  done
