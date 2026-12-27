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
