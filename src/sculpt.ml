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
  let len = vlen (vsub b a) in
  let n = max 1 (int_of_float (ceil (len /. max 1e-9
                                       (radius *. 0.35)))) in
  for i = 0 to n do
    let t = float_of_int i /. float_of_int n in
    let centre = vadd a (vscale t (vsub b a)) in
    apply_brush f brush ~centre ~radius ~strength
  done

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
    let (_, q, _) = seg_closest a b p in
    let delta = vsub p q in
    let h = vdot delta n in
    (* Only lateral distance consumes width. Counting the normal
       component again shortens the centre depth to wd/(w+d). *)
    let lateral = vlen (vsub delta (vscale h n)) in
    max (lateral -. width)
        (-. (h +. depth *. (1. -. lateral /. width)))) soft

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

(* Retain the grid phase on expansion; resample the actual field
   when spacing changes. Avoid a lossy mesh -> sign flood round trip. *)
let regrid f ~cell ((lx,ly,lz),(hx,hy,hz)) =
  let ox,oy,oz = f.origin in
  let axis base lo hi =
    let start = base +. floor ((lo -. base) /. cell) *. cell in
    let span = ceil ((hi -. start) /. cell) in
    if not (span >= 1. && span < 2_000_000.) then
      invalid_arg "clay: invalid grid extent, raise cell";
    start,1 + int_of_float span in
  let x,nx = axis ox lx hx and y,ny = axis oy ly hy
  and z,nz = axis oz lz hz in
  if nx > 2_000_000 / ny / nz then
    invalid_arg (Printf.sprintf "clay: grid %dx%dx%d too large, raise cell" nx ny nz);
  let out = make ~nx ~ny ~nz ~origin:(x,y,z) ~cell in
  init_sdf out (sample f); out

(* One surface-net vertex per grid cell cannot represent alternating
   signs on a face. Resolve only those faces on a scratch copy, with
   the smallest possible edit. If a flip creates a cycle, add outside
   samples monotonically. Never feed this repair back into the SDF. *)
let resolve_faces f =
  let nx=f.nx and plane=f.nx*f.ny in
  let a = ref f.d in
  let rec pass n =
    let changed = ref false in
    let face i j k l =
      let d = !a in
      let s = d.(i) < 0. in
      if (d.(j)<0.) <> s && (d.(k)<0.) <> s && (d.(l)<0.) = s then begin
        if d == f.d then a := Array.copy d;
        let better p q =
          if n >= 4 && (d.(p)<0.) <> (d.(q)<0.) then
            (if d.(p)<0. then p else q)
          else if abs_float d.(p) <= abs_float d.(q) then p else q in
        let p = better (better i j) (better k l) in
        (!a).(p) <- (if d.(p)<0. then 0.12 else -0.12) *. f.cell;
        changed := true
      end in
    for z=0 to f.nz-1 do
      for y=0 to f.ny-1 do
        for x=0 to f.nx-1 do
          let i = index f x y z in
          if x+1<nx && y+1<f.ny then face i (i+1) (i+nx) (i+nx+1);
          if x+1<nx && z+1<f.nz then face i (i+1) (i+plane) (i+plane+1);
          if y+1<f.ny && z+1<f.nz then face i (i+nx) (i+plane) (i+plane+nx)
        done
      done
    done;
    if !changed then (if n>=24 then invalid_arg "clay: ambiguous surface, reduce cell"
                       else pass (n+1))
  in pass 0; { f with d= !a }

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
