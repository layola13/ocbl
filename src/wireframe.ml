(* wireframe.ml -- shape-first mesh view: no materials, no
   lights, no AO.  Software rasteriser over the part meshes:
   flat-shaded solid fill into a depth buffer, then polygon
   edges depth-tested against it.  Modes:
     Wire    edges only (white ground); with hidden=true a
             depth prepass removes occluded edges (hidden-line),
             with hidden=false back edges show faint (x-ray)
     Overlay solid + wire (the shape-check default)
     Solid   flat shading only, no edges
   Silhouette edges (adjacent faces straddle the view, or a
   boundary edge) draw thick near-black so the outline can be
   compared against a reference silhouette at a glance.
   step>1 thins the edge set deterministically (dense meshes).
   Standalone: Math + Mesh only, so it never touches the
   path tracer (render.ml) or the fast kernel. *)

type mode = Wire | Overlay | Solid

type opts = { mode : mode; hidden : bool; step : int;
              silhouette : bool }

let default_opts = { mode = Overlay; hidden = true; step = 1;
                     silhouette = true }

let mode_of_string = function
  | "wire" | "wireframe" | "mesh" -> Some Wire
  | "overlay" | "solid+wire" | "solid_wire" -> Some Overlay
  | "solid" | "flat" -> Some Solid
  | _ -> None

let string_of_mode = function
  | Wire -> "wire" | Overlay -> "overlay" | Solid -> "solid"

(* parts: (mesh, linear rgb) list.  Returns
   (w, h, rgb bytes, tris, edges_drawn). *)
let render ~w ~h ~cam_at ~cam_look ~fov ~ortho_h ~shift_y
    ~(parts : (Mesh.mesh * (float * float * float)) list) opts =
  let w = max 16 w and h = max 16 h in
  let img = Bytes.make (w * h * 3) '\255' in
  (* faint vertical gradient ground, shape stays the subject *)
  for y = 0 to h - 1 do
    let t = float_of_int y /. float_of_int h in
    let v = int_of_float (248. -. 14. *. t) in
    for x = 0 to w - 1 do
      let o = (y * w + x) * 3 in
      Bytes.set_uint8 img o v;
      Bytes.set_uint8 img (o + 1) v;
      Bytes.set_uint8 img (o + 2) (min 255 (v + 4))
    done
  done;
  let depth = Array.make (w * h) infinity in
  let eye = let (x, y, z) = cam_at in Math.v3 x y z in
  let look = let (x, y, z) = cam_look in Math.v3 x y z in
  let fwd = Math.norm (Math.sub look eye) in
  let right0 = Math.cross fwd (Math.v3 0. 0. 1.) in
  let right =
    if Math.len2 right0 < 1e-12 then Math.v3 1. 0. 0.
    else Math.norm right0 in
  let up = Math.cross right fwd in
  let focal =
    float_of_int h /. 2. /. tan (fov *. Float.pi /. 360.) in
  let dist = max (Math.len (Math.sub look eye)) 1e-6 in
  let near = dist *. 0.005 in
  (* camera-space point -> (sx, sy, z) *)
  let project (p : Math.v3) =
    let d = Math.sub p eye in
    let z = Math.dot d fwd in
    let x = Math.dot d right and y = Math.dot d up in
    if ortho_h > 0. then
      let s = float_of_int h /. (2. *. ortho_h) in
      (float_of_int w /. 2. +. s *. x,
       float_of_int h /. 2. -. s *. y
       +. shift_y *. float_of_int h /. 2., z)
    else
      (float_of_int w /. 2. +. focal *. x /. z,
       float_of_int h /. 2. -. focal *. y /. z
       +. shift_y *. float_of_int h /. 2., z)
  in
  let put x y (r, g, b) =
    if x >= 0 && x < w && y >= 0 && y < h then begin
      let o = (y * w + x) * 3 in
      Bytes.set_uint8 img o r;
      Bytes.set_uint8 img (o + 1) g;
      Bytes.set_uint8 img (o + 2) b
    end
  in
  let clamp255 v = max 0 (min 255 (int_of_float (v *. 255.))) in
  (* flat shade: part colour desaturated toward clay grey,
     lit by one fixed headlamp direction -- form only *)
  let shade (cr, cg, cb) (n : Math.v3) =
    let grey = 0.35 *. cr +. 0.5 *. cg +. 0.15 *. cb in
    let mix c = grey +. (c -. grey) *. 0.35 in
    let lamp = Math.norm (Math.v3 (-0.45) (-0.65) 0.85) in
    let d = abs_float (Math.dot n lamp) in
    let k = 0.45 +. 0.55 *. d in
    (clamp255 (mix cr *. k +. 0.18),
     clamp255 (mix cg *. k +. 0.18),
     clamp255 (mix cb *. k +. 0.19))
  in
  let tris = ref 0 in
  (* pass 1: fill (solid modes) or depth-only prepass
     (wire + hidden-line) *)
  let fill = opts.mode <> Wire in
  if fill || opts.hidden then
    List.iter (fun ((m : Mesh.mesh), color) ->
      let verts : Math.v3 array = m.Mesh.verts in
      let proj = Array.map project verts in
      List.iter (fun face ->
        let idx = Array.of_list face in
        let n = Array.length idx in
        if n >= 3 then begin
          let p0 = verts.(idx.(0)) in
          let nrm = Math.norm (Math.cross
            (Math.sub verts.(idx.(1)) p0)
            (Math.sub verts.(idx.(2)) p0)) in
          let col = shade color nrm in
          for t = 1 to n - 2 do
            incr tris;
            let (ax, ay, az) = proj.(idx.(0))
            and (bx, by, bz) = proj.(idx.(t))
            and (cx, cy, cz) = proj.(idx.(t + 1)) in
            if az > near && bz > near && cz > near then begin
              let minx = max 0 (int_of_float (floor (min ax (min bx cx))))
              and maxx = min (w - 1)
                  (int_of_float (ceil (max ax (max bx cx))))
              and miny = max 0 (int_of_float (floor (min ay (min by cy))))
              and maxy = min (h - 1)
                  (int_of_float (ceil (max ay (max by cy)))) in
              let den = (by -. cy) *. (ax -. cx)
                        +. (cx -. bx) *. (ay -. cy) in
              if abs_float den > 1e-12 then
                for y = miny to maxy do
                  for x = minx to maxx do
                    let px = float_of_int x +. 0.5
                    and py = float_of_int y +. 0.5 in
                    let l0 = ((by -. cy) *. (px -. cx)
                              +. (cx -. bx) *. (py -. cy)) /. den in
                    let l1 = ((cy -. ay) *. (px -. cx)
                              +. (ax -. cx) *. (py -. cy)) /. den in
                    let l2 = 1. -. l0 -. l1 in
                    if l0 >= -0.001 && l1 >= -0.001 && l2 >= -0.001
                    then begin
                      (* perspective-correct depth *)
                      let iz = l0 /. az +. l1 /. bz +. l2 /. cz in
                      let z = if ortho_h > 0.
                              then l0 *. az +. l1 *. bz +. l2 *. cz
                              else 1. /. iz in
                      let di = y * w + x in
                      if z < depth.(di) then begin
                        depth.(di) <- z;
                        if fill then put x y col
                      end
                    end
                  done
                done
            end
          done
        end) m.Mesh.faces) parts;
  (* pass 2: edges.  Collect unique polygon edges per part
     with the view-facing sign of each adjacent face, so
     silhouette/boundary edges can be emphasised. *)
  let edges_drawn = ref 0 in
  if opts.mode <> Solid then begin
    let step = max 1 opts.step in
    List.iteri (fun pi ((m : Mesh.mesh), _color) ->
      let verts : Math.v3 array = m.Mesh.verts in
      let proj = Array.map project verts in
      (* key (a,b) a<b -> (count, front_count) *)
      let tbl : (int * int, int * int) Hashtbl.t =
        Hashtbl.create 4096 in
      List.iter (fun face ->
        let idx = Array.of_list face in
        let n = Array.length idx in
        if n >= 2 then begin
          let front =
            if n >= 3 then begin
              let p0 = verts.(idx.(0)) in
              let nrm = Math.cross
                (Math.sub verts.(idx.(1)) p0)
                (Math.sub verts.(idx.(2)) p0) in
              (* facing the eye: normal against view dir *)
              Math.dot nrm (Math.sub p0 eye) < 0.
            end else true in
          for i = 0 to n - 1 do
            let a = idx.(i) and b = idx.((i + 1) mod n) in
            if a <> b then begin
              let k = if a < b then (a, b) else (b, a) in
              let (c, f) =
                try Hashtbl.find tbl k with Not_found -> (0, 0) in
              Hashtbl.replace tbl k
                (c + 1, f + (if front then 1 else 0))
            end
          done
        end) m.Mesh.faces;
      let draw_seg (ax, ay, az) (bx, by, bz) col thick =
        (* clip to near plane in depth *)
        let (ax, ay, az, bx, by, bz) =
          if az < near && bz < near then (ax, ay, az, ax, ay, az)
          else if az < near then
            let t = (near -. az) /. (bz -. az) in
            (ax +. (bx -. ax) *. t, ay +. (by -. ay) *. t, near,
             bx, by, bz)
          else if bz < near then
            let t = (near -. bz) /. (az -. bz) in
            (ax, ay, az,
             bx +. (ax -. bx) *. t, by +. (ay -. by) *. t, near)
          else (ax, ay, az, bx, by, bz) in
        let dx = bx -. ax and dy = by -. ay in
        let steps = int_of_float (ceil (max (abs_float dx)
                                          (abs_float dy))) in
        if steps >= 0 && az > 0. && bz > 0. then
          for s = 0 to steps do
            let t = if steps = 0 then 0.
                    else float_of_int s /. float_of_int steps in
            let x = int_of_float (Float.round (ax +. dx *. t))
            and y = int_of_float (Float.round (ay +. dy *. t)) in
            let z = if ortho_h > 0. then az +. (bz -. az) *. t
                    else 1. /. ((1. -. t) /. az +. t /. bz) in
            for oy = 0 to thick - 1 do
              for ox = 0 to thick - 1 do
                let x = x + ox and y = y + oy in
                if x >= 0 && x < w && y >= 0 && y < h then begin
                  let di = y * w + x in
                  (* bias: an edge on the surface it bounds
                     must not z-fight its own fill *)
                  let eps = 0.0015 *. z +. 1e-6 in
                  if z <= depth.(di) +. eps then put x y col
                  else if not opts.hidden then
                    (* x-ray: occluded edge, faint *)
                    put x y (196, 202, 212)
                end
              done
            done
          done
      in
      Hashtbl.iter (fun (a, b) (count, front) ->
        let hsh = (a * 1000003 + b * 9176 + pi * 131) land max_int in
        if step = 1 || hsh mod step = 0 then begin
          incr edges_drawn;
          let silhouette = opts.silhouette
            && (count = 1 || (front > 0 && front < count)) in
          if silhouette then
            draw_seg proj.(a) proj.(b) (18, 20, 26) 2
          else
            draw_seg proj.(a) proj.(b) (70, 84, 104) 1
        end) tbl) parts
  end;
  (w, h, img, !tris, !edges_drawn)
