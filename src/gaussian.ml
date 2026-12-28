(* gaussian.ml -- OCBl gaussian appearance layer (phase 1).
   A gaussian cloud is NOT a mesh: no faces, no fake
   triangles.  It lives beside the mother mesh (UV, skin,
   sculpt stay on the mesh) and can be bound to it
   (triangle id + barycentric weights + topology version).
   Storage follows the 3DGS PLY convention: log scales,
   opacity logit, wxyz unit quaternion, SH coefficients
   (f_dc + f_rest).  Rendering is the CPU tile kernel in
   gaussian_kernel.c; surface extraction goes through a
   density field into the existing Sculpt surface-nets
   extractor, so the result enters clay sculpting directly.
   Self-implemented from the published method (Kerfuffle
   et al. 3DGS; surface-aligned density iso-surface in the
   spirit of SuGaR/2DGS) -- no third-party source. *)

open Math

type t = {
  n : int;
  sh_degree : int;
  (* stride 14: cx cy cz, log sx sy sz, qw qx qy qz,
     opacity logit, f_dc r g b *)
  data : float array;
  rest : float array;      (* n * 3 * ((deg+1)^2 - 1) *)
  bind_tri : int array;    (* -1 = unbound *)
  bind_bary : float array; (* 3 per gaussian *)
  bind_version : int;      (* mother-mesh topology version *)
  normals : float array;   (* 3 per gaussian, [] = derive *)
}

let stride = 14
let sh0 = 0.28209479177387814 (* 1/(2 sqrt pi) *)

let make n sh_degree =
  { n; sh_degree; data = Array.make (n * stride) 0.;
    rest = Array.make (n * 3 * ((sh_degree + 1) * (sh_degree + 1) - 1)) 0.;
    bind_tri = Array.make n (-1); bind_bary = Array.make (n * 3) 0.;
    bind_version = 0; normals = [||] }

let centre g i =
  let o = i * stride in
  v3 g.data.(o) g.data.(o + 1) g.data.(o + 2)

let scales g i =
  let o = i * stride in
  (exp g.data.(o + 3), exp g.data.(o + 4), exp g.data.(o + 5))

let quat g i =
  let o = i * stride in
  (g.data.(o + 6), g.data.(o + 7), g.data.(o + 8), g.data.(o + 9))

let opacity g i =
  let x = g.data.(i * stride + 10) in
  1. /. (1. +. exp (-. x))

(* SH0 colour, linear, clamped like the reference reader *)
let colour g i =
  let o = i * stride in
  let c k = max 0. (0.5 +. sh0 *. g.data.(o + 11 + k)) in
  v3 (c 0) (c 1) (c 2)

(* Full SH colour (degrees 0..3) for view direction dir =
   normalize(centre - camera), the 3DGS convention.  f_rest
   is channel-major: all R coefficients, then G, then B.
   Basis constants are the standard real-SH values used by
   the reference reader. *)
let colour_sh g i dir =
  if g.sh_degree = 0 then colour g i
  else begin
    let o = i * stride in
    let x = dir.x and y = dir.y and z = dir.z in
    let per = (g.sh_degree + 1) * (g.sh_degree + 1) - 1 in
    let basis = Array.make 15 0. in
    if g.sh_degree >= 1 then begin
      basis.(0) <- -0.4886025119029199 *. y;
      basis.(1) <- 0.4886025119029199 *. z;
      basis.(2) <- -0.4886025119029199 *. x
    end;
    if g.sh_degree >= 2 then begin
      basis.(3) <- 1.0925484305920792 *. x *. y;
      basis.(4) <- -1.0925484305920792 *. y *. z;
      basis.(5) <- 0.31539156525252005
                   *. (2. *. z *. z -. x *. x -. y *. y);
      basis.(6) <- -1.0925484305920792 *. x *. z;
      basis.(7) <- 0.5462742152960396 *. (x *. x -. y *. y)
    end;
    if g.sh_degree >= 3 then begin
      basis.(8) <- -0.5900435899266435 *. y
                   *. (3. *. x *. x -. y *. y);
      basis.(9) <- 2.890611442640554 *. x *. y *. z;
      basis.(10) <- -0.4570457994644658 *. y
                    *. (4. *. z *. z -. x *. x -. y *. y);
      basis.(11) <- 0.3731763325901154 *. z
                    *. (2. *. z *. z -. 3. *. x *. x -. 3. *. y *. y);
      basis.(12) <- -0.4570457994644658 *. x
                    *. (4. *. z *. z -. x *. x -. y *. y);
      basis.(13) <- 1.445305721320277 *. z *. (x *. x -. y *. y);
      basis.(14) <- -0.5900435899266435 *. x
                    *. (x *. x -. 3. *. y *. y)
    end;
    let chan k =
      let acc = ref (sh0 *. g.data.(o + 11 + k)) in
      for j = 0 to per - 1 do
        acc := !acc +. basis.(j) *. g.rest.(i * (3 * per) + k * per + j)
      done;
      max 0. (0.5 +. !acc) in
    v3 (chan 0) (chan 1) (chan 2)
  end

let bbox g =
  if g.n = 0 then (zero, zero)
  else begin
    let lo = ref (centre g 0) and hi = ref (centre g 0) in
    for i = 1 to g.n - 1 do
      let p = centre g i in
      lo := vmin !lo p; hi := vmax !hi p
    done;
    (!lo, !hi)
  end

let report g =
  let (lo, hi) = bbox g in
  Printf.sprintf
    "gaussians=%d sh_degree=%d bbox=[%.4f,%.4f,%.4f]..[%.4f,%.4f,%.4f]"
    g.n g.sh_degree lo.x lo.y lo.z hi.x hi.y hi.z

(* rotation matrix columns = local axes in world space *)
let axes_of_quat (qw, qx, qy, qz) =
  let n = sqrt (qw*.qw +. qx*.qx +. qy*.qy +. qz*.qz) in
  let (qw, qx, qy, qz) =
    if n < 1e-12 then (1., 0., 0., 0.)
    else (qw/.n, qx/.n, qy/.n, qz/.n) in
  (v3 (1.-.2.*.(qy*.qy+.qz*.qz)) (2.*.(qx*.qy+.qw*.qz))
      (2.*.(qx*.qz-.qw*.qy)),
   v3 (2.*.(qx*.qy-.qw*.qz)) (1.-.2.*.(qx*.qx+.qz*.qz))
      (2.*.(qy*.qz+.qw*.qx)),
   v3 (2.*.(qx*.qz+.qw*.qy)) (2.*.(qy*.qz-.qw*.qx))
      (1.-.2.*.(qx*.qx+.qy*.qy)))

let quat_of_axes (ax, ay, az) =
  (* columns ax ay az; standard trace branch conversion *)
  let m00 = ax.x and m10 = ax.y and m20 = ax.z in
  let m01 = ay.x and m11 = ay.y and m21 = ay.z in
  let m02 = az.x and m12 = az.y and m22 = az.z in
  let tr = m00 +. m11 +. m22 in
  if tr > 0. then begin
    let s = sqrt (tr +. 1.) *. 2. in
    (0.25 *. s, (m21 -. m12) /. s, (m02 -. m20) /. s,
     (m10 -. m01) /. s)
  end else if m00 > m11 && m00 > m22 then begin
    let s = sqrt (1. +. m00 -. m11 -. m22) *. 2. in
    ((m21 -. m12) /. s, 0.25 *. s, (m01 +. m10) /. s,
     (m02 +. m20) /. s)
  end else if m11 > m22 then begin
    let s = sqrt (1. +. m11 -. m00 -. m22) *. 2. in
    ((m02 -. m20) /. s, (m01 +. m10) /. s, 0.25 *. s,
     (m12 +. m21) /. s)
  end else begin
    let s = sqrt (1. +. m22 -. m00 -. m11) *. 2. in
    ((m10 -. m01) /. s, (m02 +. m20) /. s, (m12 +. m21) /. s,
     0.25 *. s)
  end

(* ---- PLY ---- *)

type ply_header = {
  format : [ `Ascii | `LE | `BE ];
  elements : (string * int * (string * string) list) list;
  body_at : int;
}

let parse_header (b : string) : (ply_header, string) result =
  let len = String.length b in
  let rec line_at i =
    if i >= len then (len, "")
    else match String.index_from_opt b i '\n' with
      | Some j -> (j + 1, String.trim (String.sub b i (j - i)))
      | None -> (len, String.trim (String.sub b i (len - i))) in
  let (i0, first) = line_at 0 in
  if first <> "ply" then Error "not a PLY file (missing ply magic)"
  else begin
    let format = ref None and elements = ref [] in
    let cur = ref None in
    let rec go i =
      let (next, line) = line_at i in
      let words =
        String.split_on_char ' ' line
        |> List.filter (fun w -> w <> "") in
      match words with
      | ["end_header"] -> Ok next
      | "format" :: f :: _ ->
          format := (match f with
            | "ascii" -> Some `Ascii
            | "binary_little_endian" -> Some `LE
            | "binary_big_endian" -> Some `BE
            | _ -> None);
          if !format = None
          then Error ("gaussian PLY: unknown format " ^ f)
          else go next
      | ["element"; name; count] ->
          (match int_of_string_opt count with
           | Some c when c >= 0 ->
               elements := !elements @ [(name, c, [])];
               cur := Some (List.length !elements - 1);
               go next
           | _ -> Error ("gaussian PLY: bad element count in: " ^ line))
      | "property" :: rest ->
          (match !cur, rest with
           | Some ei, [ty; name] ->
               elements := List.mapi (fun j (n, c, ps) ->
                 if j = ei then (n, c, ps @ [(ty, name)])
                 else (n, c, ps)) !elements;
               go next
           | Some _, "list" :: _ ->
               Error "gaussian PLY: list property in vertex element"
           | _ -> Error ("gaussian PLY: bad property line: " ^ line))
      | "comment" :: _ | "obj_info" :: _ -> go next
      | [] -> go next
      | _ -> Error ("gaussian PLY: unrecognised header line: " ^ line)
    in
    match go i0 with
    | Error _ as e -> e
    | Ok body_at ->
        (match !format with
         | None -> Error "gaussian PLY: missing format line"
         | Some format ->
             Ok { format; elements = !elements; body_at })
  end

let vertex_props h =
  match List.find_opt (fun (n, _, _) -> n = "vertex") h.elements with
  | Some (_, count, props) -> Some (count, props)
  | None -> None

let is_gaussian_header h =
  match vertex_props h with
  | None -> false
  | Some (_, props) ->
      let has name = List.exists (fun (_, n) -> n = name) props in
      has "f_dc_0" && has "opacity" && has "scale_0" && has "rot_0"

(* classify raw bytes without reading the body *)
let classify (b : string) : [ `Gaussian | `Mesh | `Unknown ] =
  match parse_header b with
  | Error _ -> `Unknown
  | Ok h -> if is_gaussian_header h then `Gaussian else `Mesh

let type_size = function
  | "char" | "uchar" | "int8" | "uint8" -> 1
  | "short" | "ushort" | "int16" | "uint16" -> 2
  | "int" | "uint" | "float" | "int32" | "uint32" | "float32" -> 4
  | "double" | "float64" -> 8
  | _ -> 0

let read_scalar b i ty big =
  let byte k = Char.code b.[i + k] in
  let raw n =
    let v = ref 0 in
    for k = 0 to n - 1 do
      v := (!v lsl 8) lor byte (if big then k else n - k - 1)
    done; !v in
  match ty with
  | "float" | "float32" -> Int32.float_of_bits (Int32.of_int (raw 4))
  | "double" | "float64" ->
      let lo = raw 4 in
      let hi =
        let v = ref 0 in
        for k = 0 to 3 do
          v := (!v lsl 8) lor byte (4 + if big then k else 3 - k)
        done; !v in
      let bits =
        if big then Int64.logor (Int64.shift_left (Int64.of_int lo) 32)
                      (Int64.of_int hi)
        else Int64.logor (Int64.shift_left (Int64.of_int hi) 32)
               (Int64.of_int lo) in
      Int64.float_of_bits bits
  | "char" | "int8" -> let v = raw 1 in
      float_of_int (if v >= 128 then v - 256 else v)
  | "short" | "int16" -> let v = raw 2 in
      float_of_int (if v >= 32768 then v - 65536 else v)
  | "int" | "int32" -> let v = raw 4 in
      if v >= 1 lsl 31 then float_of_int (v - (1 lsl 32))
      else float_of_int v
  | _ -> float_of_int (raw (type_size ty))

let of_ply_bytes (b : string) : (t, string) result =
  match parse_header b with
  | Error _ as e -> e
  | Ok h ->
  match vertex_props h with
  | None -> Error "gaussian PLY: no vertex element"
  | Some (count, props) ->
  let names = List.map snd props in
  let has name = List.mem name names in
  let required =
    ["x"; "y"; "z"; "f_dc_0"; "f_dc_1"; "f_dc_2"; "opacity";
     "scale_0"; "scale_1"; "scale_2";
     "rot_0"; "rot_1"; "rot_2"; "rot_3"] in
  match List.find_opt (fun r -> not (has r)) required with
  | Some missing ->
      Error ("gaussian PLY: missing property " ^ missing
             ^ " (not a 3DGS file?)")
  | None ->
  let face_count =
    match List.find_opt (fun (n, _, _) -> n = "face") h.elements with
    | Some (_, c, _) -> c | None -> 0 in
  if face_count > 0 then
    Error (Printf.sprintf
      "gaussian PLY: %d faces present; a splat file has no faces \
       (ambiguous file, refusing to guess)" face_count)
  else
  let rest_names =
    List.filter (fun n ->
      String.length n > 7 && String.sub n 0 7 = "f_rest_") names in
  let n_rest = List.length rest_names in
  let degree =
    match n_rest with 0 -> 0 | 9 -> 1 | 24 -> 2 | 45 -> 3 | _ -> -1 in
  if degree < 0 then
    Error (Printf.sprintf
      "gaussian PLY: %d f_rest properties is not 0/9/24/45 \
       (SH degree 0..3)" n_rest)
  else if count > 20_000_000 then
    Error (Printf.sprintf
      "gaussian PLY: %d gaussians exceeds the 20M budget" count)
  else begin
    let g = make count degree in
    let normals = Array.make (count * 3) 0. in
    let slot_of name =
      match name with
      | "x" -> 0 | "y" -> 1 | "z" -> 2
      | "scale_0" -> 3 | "scale_1" -> 4 | "scale_2" -> 5
      | "rot_0" -> 6 | "rot_1" -> 7 | "rot_2" -> 8 | "rot_3" -> 9
      | "opacity" -> 10
      | "f_dc_0" -> 11 | "f_dc_1" -> 12 | "f_dc_2" -> 13
      | _ -> -1 in
    let rest_slot name =
      if String.length name > 7 && String.sub name 0 7 = "f_rest_"
      then int_of_string_opt
             (String.sub name 7 (String.length name - 7))
      else None in
    let bad = ref None in
    let put i name v =
      if not (Float.is_finite v) && !bad = None then
        bad := Some (Printf.sprintf
          "gaussian PLY: non-finite %s at gaussian %d" name i);
      let s = slot_of name in
      if name = "nx" then normals.(i * 3) <- v
      else if name = "ny" then normals.(i * 3 + 1) <- v
      else if name = "nz" then normals.(i * 3 + 2) <- v
      else if s >= 0 then g.data.(i * stride + s) <- v
      else match rest_slot name with
        | Some k when k >= 0 && k < n_rest ->
            g.rest.(i * n_rest + k) <- v
        | _ -> () in
    (match h.format with
     | `Ascii ->
         let body =
           String.sub b h.body_at (String.length b - h.body_at) in
         let toks =
           String.split_on_char '\n' body
           |> List.concat_map (fun l ->
                String.split_on_char ' ' l
                |> List.filter (fun w -> w <> "" && w <> "\r")) in
         let arr = Array.of_list toks in
         let per = List.length props in
         if Array.length arr < count * per then
           bad := Some "gaussian PLY: ascii body is cut short"
         else
           for i = 0 to count - 1 do
             List.iteri (fun j (_, name) ->
               match float_of_string_opt arr.(i * per + j) with
               | Some v -> put i name v
               | None ->
                   if !bad = None then
                     bad := Some ("gaussian PLY: bad number for "
                                  ^ name)) props
           done
     | `LE | `BE ->
         let big = h.format = `BE in
         let rec_size =
           List.fold_left (fun a (ty, _) -> a + type_size ty) 0 props in
         if List.exists (fun (ty, _) -> type_size ty = 0) props then
           bad := Some "gaussian PLY: unknown property type"
         else if h.body_at + count * rec_size > String.length b then
           bad := Some (Printf.sprintf
             "gaussian PLY: body cut short (need %d bytes, have %d)"
             (count * rec_size) (String.length b - h.body_at))
         else
           for i = 0 to count - 1 do
             let base = h.body_at + i * rec_size in
             let off = ref 0 in
             List.iter (fun (ty, name) ->
               put i name (read_scalar b (base + !off) ty big);
               off := !off + type_size ty) props
           done);
    match !bad with
    | Some msg -> Error msg
    | None -> Ok { g with normals =
                     if has "nx" && has "ny" && has "nz"
                     then normals else [||] }
  end

let load_ply path : (t, string) result =
  match (try
           let ic = open_in_bin path in
           let data = really_input_string ic (in_channel_length ic) in
           close_in ic; Ok data
         with Sys_error msg -> Error msg) with
  | Error _ as e -> e
  | Ok data -> of_ply_bytes data

let to_ply_bytes g =
  let buf = Buffer.create (g.n * 68 + 512) in
  let n_rest = Array.length g.rest / max 1 g.n in
  Buffer.add_string buf "ply\nformat binary_little_endian 1.0\n";
  Buffer.add_string buf
    (Printf.sprintf "element vertex %d\n" g.n);
  List.iter (fun name ->
    Buffer.add_string buf ("property float " ^ name ^ "\n"))
    (["x"; "y"; "z"; "nx"; "ny"; "nz";
      "f_dc_0"; "f_dc_1"; "f_dc_2"]
     @ List.init n_rest (fun k -> Printf.sprintf "f_rest_%d" k)
     @ ["opacity"; "scale_0"; "scale_1"; "scale_2";
        "rot_0"; "rot_1"; "rot_2"; "rot_3"]);
  Buffer.add_string buf "end_header\n";
  let f32 v =
    let bits = Int32.bits_of_float v in
    for k = 0 to 3 do
      Buffer.add_char buf
        (Char.chr (Int32.to_int
                     (Int32.logand (Int32.shift_right_logical bits
                                      (8 * k)) 0xffl)))
    done in
  for i = 0 to g.n - 1 do
    let o = i * stride in
    f32 g.data.(o); f32 g.data.(o + 1); f32 g.data.(o + 2);
    if Array.length g.normals = g.n * 3 then begin
      f32 g.normals.(i * 3); f32 g.normals.(i * 3 + 1);
      f32 g.normals.(i * 3 + 2)
    end else begin
      let (_, _, nz) = axes_of_quat (quat g i) in
      f32 nz.x; f32 nz.y; f32 nz.z
    end;
    f32 g.data.(o + 11); f32 g.data.(o + 12); f32 g.data.(o + 13);
    for k = 0 to n_rest - 1 do f32 g.rest.(i * n_rest + k) done;
    f32 g.data.(o + 10);
    f32 g.data.(o + 3); f32 g.data.(o + 4); f32 g.data.(o + 5);
    f32 g.data.(o + 6); f32 g.data.(o + 7);
    f32 g.data.(o + 8); f32 g.data.(o + 9)
  done;
  Buffer.contents buf

let save_ply g path =
  let oc = open_out_bin path in
  output_string oc (to_ply_bytes g);
  close_out oc

(* ---- mesh -> gaussians: deterministic surface sampling ---- *)

(* Halton sequence, deterministic low-discrepancy barycentrics *)
let halton base i =
  let rec go i f acc =
    if i = 0 then acc
    else go (i / base) (f /. float_of_int base)
           (acc +. f *. float_of_int (i mod base) /. float_of_int base)
  in go i 1. 0.

(* colour_fn: tri index -> barycentric (u,v,w) -> linear rgb.
   Tangent sigma = spacing * 0.55 (overlap so the splat layer
   has no holes at the sampling pitch), normal sigma 12% of
   tangent, following the study.  Binding recorded. *)
let sample_mesh (m : Mesh.mesh) ~spacing ~opacity ~colour_fn
    ~bind_version =
  if not (spacing > 0. && Float.is_finite spacing) then
    invalid_arg "gaussian: spacing must be above 0";
  if not (opacity > 0. && opacity < 1.) then
    invalid_arg "gaussian: opacity must be in (0,1)";
  let tris = ref [] in
  List.iter (fun f ->
    match f with
    | a :: b :: rest ->
        let rec fan prev = function
          | [] -> ()
          | c :: tl -> tris := (a, prev, c) :: !tris; fan c tl in
        fan b rest
    | _ -> ()) m.Mesh.faces;
  let tris = Array.of_list (List.rev !tris) in
  let counts = Array.map (fun (a, b, c) ->
    let area =
      0.5 *. len (cross (sub m.Mesh.verts.(b) m.Mesh.verts.(a))
                    (sub m.Mesh.verts.(c) m.Mesh.verts.(a))) in
    max 1 (int_of_float (area /. (spacing *. spacing) +. 0.5))) tris in
  let total = Array.fold_left (+) 0 counts in
  if total > 20_000_000 then
    invalid_arg (Printf.sprintf
      "gaussian: spacing %g would make %d gaussians (budget 20M)"
      spacing total);
  let g = { (make total 0) with bind_version;
            normals = Array.make (total * 3) 0. } in
  let logit = log (opacity /. (1. -. opacity)) in
  let tangent = spacing *. 0.55 in
  let idx = ref 0 in
  Array.iteri (fun ti (a, b, c) ->
    let pa = m.Mesh.verts.(a) and pb = m.Mesh.verts.(b)
    and pc = m.Mesh.verts.(c) in
    let nrm = norm (cross (sub pb pa) (sub pc pa)) in
    let helper =
      if abs_float nrm.z < 0.9 then v3 0. 0. 1. else v3 1. 0. 0. in
    let t1 = norm (cross helper nrm) in
    let t2 = cross nrm t1 in
    let (qw, qx, qy, qz) = quat_of_axes (t1, t2, nrm) in
    for k = 0 to counts.(ti) - 1 do
      let i = !idx in
      let u0 = halton 2 (k + 1) and v0 = halton 3 (k + 1) in
      let su = sqrt u0 in
      let w0 = 1. -. su and w1 = su *. (1. -. v0) and w2 = su *. v0 in
      let p = add (add (mul pa w0) (mul pb w1)) (mul pc w2) in
      let o = i * stride in
      g.data.(o) <- p.x; g.data.(o + 1) <- p.y; g.data.(o + 2) <- p.z;
      g.data.(o + 3) <- log tangent;
      g.data.(o + 4) <- log tangent;
      g.data.(o + 5) <- log (tangent *. 0.12);
      g.data.(o + 6) <- qw; g.data.(o + 7) <- qx;
      g.data.(o + 8) <- qy; g.data.(o + 9) <- qz;
      g.data.(o + 10) <- logit;
      let col = colour_fn ti (w0, w1, w2) in
      g.data.(o + 11) <- (col.x -. 0.5) /. sh0;
      g.data.(o + 12) <- (col.y -. 0.5) /. sh0;
      g.data.(o + 13) <- (col.z -. 0.5) /. sh0;
      g.normals.(i * 3) <- nrm.x;
      g.normals.(i * 3 + 1) <- nrm.y;
      g.normals.(i * 3 + 2) <- nrm.z;
      g.bind_tri.(i) <- ti;
      g.bind_bary.(i * 3) <- w0;
      g.bind_bary.(i * 3 + 1) <- w1;
      g.bind_bary.(i * 3 + 2) <- w2;
      incr idx
    done) tris;
  g

(* rebind after the mother mesh moved (same topology):
   centres follow barycentrics; orientation/scale kept *)
let follow_mesh g (m : Mesh.mesh) =
  let tris = ref [] in
  List.iter (fun f ->
    match f with
    | a :: b :: rest ->
        let rec fan prev = function
          | [] -> ()
          | c :: tl -> tris := (a, prev, c) :: !tris; fan c tl in
        fan b rest
    | _ -> ()) m.Mesh.faces;
  let tris = Array.of_list (List.rev !tris) in
  let data = Array.copy g.data in
  for i = 0 to g.n - 1 do
    let ti = g.bind_tri.(i) in
    if ti >= 0 && ti < Array.length tris then begin
      let (a, b, c) = tris.(ti) in
      let w0 = g.bind_bary.(i * 3) and w1 = g.bind_bary.(i * 3 + 1)
      and w2 = g.bind_bary.(i * 3 + 2) in
      let p = add (add (mul m.Mesh.verts.(a) w0)
                     (mul m.Mesh.verts.(b) w1))
                (mul m.Mesh.verts.(c) w2) in
      data.(i * stride) <- p.x;
      data.(i * stride + 1) <- p.y;
      data.(i * stride + 2) <- p.z
    end
  done;
  { g with data }

(* ---- reprojection after sculpt / carve / remesh ----
   Topology changed, so triangle ids are stale: each
   gaussian is reprojected onto the closest point of the
   new mesh (uniform grid over triangle bboxes, expanding
   ring search), its binding rewritten, its axes rotated
   by the shortest arc from the old normal to the new face
   normal, and its tangent sigmas rescaled by the local
   surface density change (area per bound gaussian on the
   new triangle vs the spacing the old sigma implies),
   clamped to [0.5, 2].  Centre offset from the surface is
   preserved only up to 3 normal sigmas, so a sculpted
   surface carries its splats with it instead of leaving
   them floating at the old height. *)

let closest_on_tri p a b c =
  (* Ericson, Real-Time Collision Detection 5.1.5 *)
  let ab = sub b a and ac = sub c a and ap = sub p a in
  let d1 = dot ab ap and d2 = dot ac ap in
  if d1 <= 0. && d2 <= 0. then (a, (1., 0., 0.))
  else begin
    let bp = sub p b in
    let d3 = dot ab bp and d4 = dot ac bp in
    if d3 >= 0. && d4 <= d3 then (b, (0., 1., 0.))
    else begin
      let vc = d1 *. d4 -. d3 *. d2 in
      if vc <= 0. && d1 >= 0. && d3 <= 0. then begin
        let v = d1 /. (d1 -. d3) in
        (add a (mul ab v), (1. -. v, v, 0.))
      end else begin
        let cp = sub p c in
        let d5 = dot ab cp and d6 = dot ac cp in
        if d6 >= 0. && d5 <= d6 then (c, (0., 0., 1.))
        else begin
          let vb = d5 *. d2 -. d1 *. d6 in
          if vb <= 0. && d2 >= 0. && d6 <= 0. then begin
            let w = d2 /. (d2 -. d6) in
            (add a (mul ac w), (1. -. w, 0., w))
          end else begin
            let va = d3 *. d6 -. d5 *. d4 in
            if va <= 0. && (d4 -. d3) >= 0. && (d5 -. d6) >= 0.
            then begin
              let w = (d4 -. d3) /. ((d4 -. d3) +. (d5 -. d6)) in
              (add b (mul (sub c b) w), (0., 1. -. w, w))
            end else begin
              let den = 1. /. (va +. vb +. vc) in
              let v = vb *. den and w = vc *. den in
              (add a (add (mul ab v) (mul ac w)),
               (1. -. v -. w, v, w))
            end
          end
        end
      end
    end
  end

let tris_of_mesh (m : Mesh.mesh) =
  let tris = ref [] in
  List.iter (fun f ->
    match f with
    | a :: b :: rest ->
        let rec fan prev = function
          | [] -> ()
          | c :: tl -> tris := (a, prev, c) :: !tris; fan c tl in
        fan b rest
    | _ -> ()) m.Mesh.faces;
  Array.of_list (List.rev !tris)

(* shortest-arc rotation taking unit u to unit v, applied
   to w (Rodrigues; antipodal handled by any orthogonal) *)
let rotate_arc u v w =
  let c = dot u v in
  if c > 0.999999 then w
  else if c < -0.999999 then begin
    let helper =
      if abs_float u.z < 0.9 then v3 0. 0. 1. else v3 1. 0. 0. in
    let axis = norm (cross u helper) in
    sub (mul axis (2. *. dot axis w)) w
  end else begin
    let axis = cross u v in
    let s2 = len2 axis in
    add (add (mul w c) (cross axis w))
      (mul axis (dot axis w *. (1. -. c) /. s2))
  end

type reproject_stats = {
  mean_dist : float; max_dist : float; bound : int;
}

let reproject g (m : Mesh.mesh) ~bind_version =
  let tris = tris_of_mesh m in
  let nt = Array.length tris in
  if nt = 0 then invalid_arg "gaussian_follow: mesh has no faces";
  let (lo, hi) = Mesh.bbox m in
  let diag = max 1e-9 (len (sub hi lo)) in
  let cell = diag /. 48. in
  let grid : (int * int * int, int list) Hashtbl.t =
    Hashtbl.create 4096 in
  let key p =
    (int_of_float (floor ((p.x -. lo.x) /. cell)),
     int_of_float (floor ((p.y -. lo.y) /. cell)),
     int_of_float (floor ((p.z -. lo.z) /. cell))) in
  Array.iteri (fun ti (a, b, c) ->
    let pa = m.Mesh.verts.(a) and pb = m.Mesh.verts.(b)
    and pc = m.Mesh.verts.(c) in
    let mn = vmin pa (vmin pb pc) and mx = vmax pa (vmax pb pc) in
    let (x0, y0, z0) = key mn and (x1, y1, z1) = key mx in
    (* a huge triangle would flood the grid; cap its span
       and rely on ring search reaching its centroid cell *)
    if (x1 - x0 + 1) * (y1 - y0 + 1) * (z1 - z0 + 1) <= 512 then
      for x = x0 to x1 do for y = y0 to y1 do for z = z0 to z1 do
        let k = (x, y, z) in
        Hashtbl.replace grid k
          (ti :: (try Hashtbl.find grid k with Not_found -> []))
      done done done
    else begin
      let cen = mul (add (add pa pb) pc) (1. /. 3.) in
      let k = key cen in
      Hashtbl.replace grid k
        (ti :: (try Hashtbl.find grid k with Not_found -> []))
    end) tris;
  let tri_area ti =
    let (a, b, c) = tris.(ti) in
    0.5 *. len (cross (sub m.Mesh.verts.(b) m.Mesh.verts.(a))
                  (sub m.Mesh.verts.(c) m.Mesh.verts.(a))) in
  let data = Array.copy g.data in
  let bind_tri = Array.make g.n (-1) in
  let bind_bary = Array.make (g.n * 3) 0. in
  let normals =
    if Array.length g.normals = g.n * 3
    then Array.copy g.normals else Array.make (g.n * 3) 0. in
  let counts = Array.make nt 0 in
  let hits = Array.make g.n None in
  let sum_d = ref 0. and max_d = ref 0. in
  for i = 0 to g.n - 1 do
    let p = centre g i in
    let (kx, ky, kz) = key p in
    let best = ref None and best_d2 = ref 1e30 in
    let seen = Hashtbl.create 64 in
    let ring = ref 0 in
    while !best = None
          || float_of_int (!ring - 1) *. cell < sqrt !best_d2 do
      for dx = - !ring to !ring do
      for dy = - !ring to !ring do
      for dz = - !ring to !ring do
        if max (abs dx) (max (abs dy) (abs dz)) = !ring then begin
          let lst =
            try Hashtbl.find grid (kx + dx, ky + dy, kz + dz)
            with Not_found -> [] in
          List.iter (fun ti ->
            if not (Hashtbl.mem seen ti) then begin
              Hashtbl.add seen ti ();
              let (a, b, c) = tris.(ti) in
              let (q, bary) = closest_on_tri p
                  m.Mesh.verts.(a) m.Mesh.verts.(b)
                  m.Mesh.verts.(c) in
              let d2 = len2 (sub p q) in
              if d2 < !best_d2 then begin
                best_d2 := d2; best := Some (ti, q, bary)
              end
            end) lst
        end
      done done done;
      incr ring;
      if !ring > 512 then begin
        (* grid missed everything (far outside): brute force *)
        if !best = None then
          Array.iteri (fun ti (a, b, c) ->
            let (q, bary) = closest_on_tri p
                m.Mesh.verts.(a) m.Mesh.verts.(b)
                m.Mesh.verts.(c) in
            let d2 = len2 (sub p q) in
            if d2 < !best_d2 then begin
              best_d2 := d2; best := Some (ti, q, bary)
            end) tris;
        ring := 100000
      end
    done;
    (match !best with
     | Some (ti, _, _) -> counts.(ti) <- counts.(ti) + 1
     | None -> ());
    hits.(i) <- !best;
    let d = sqrt !best_d2 in
    sum_d := !sum_d +. d;
    if d > !max_d then max_d := d
  done;
  for i = 0 to g.n - 1 do
    match hits.(i) with
    | None -> ()
    | Some (ti, q, (w0, w1, w2)) ->
        let (a, b, c) = tris.(ti) in
        let pa = m.Mesh.verts.(a) and pb = m.Mesh.verts.(b)
        and pc = m.Mesh.verts.(c) in
        let n_new0 = norm (cross (sub pb pa) (sub pc pa)) in
        let (ax, ay, az) = axes_of_quat (quat g i) in
        let n_old =
          if Array.length g.normals = g.n * 3 then
            norm (v3 g.normals.(i * 3) g.normals.(i * 3 + 1)
                    g.normals.(i * 3 + 2))
          else az in
        let n_new =
          if dot n_new0 n_old < 0. then neg n_new0 else n_new0 in
        let (sx, sy, sz) = scales g i in
        (* density rescale: new spacing from area/count *)
        let old_spacing = max sx sy /. 0.55 in
        let new_spacing =
          sqrt (max 1e-12 (tri_area ti)
                /. float_of_int (max 1 counts.(ti))) in
        let ratio =
          if old_spacing > 0. then
            max 0.5 (min 2. (new_spacing /. old_spacing))
          else 1. in
        let ax' = norm (rotate_arc n_old n_new ax) in
        let az' = n_new in
        let ay' = norm (cross az' ax') in
        let ax'' = norm (cross ay' az') in
        let (qw, qx, qy, qz) = quat_of_axes (ax'', ay', az') in
        let p = centre g i in
        let off = dot (sub p q) n_new in
        let cap = 3. *. sz in
        let off = max (-. cap) (min cap off) in
        let centre' = add q (mul n_new off) in
        let o = i * stride in
        data.(o) <- centre'.x; data.(o + 1) <- centre'.y;
        data.(o + 2) <- centre'.z;
        data.(o + 3) <- log (sx *. ratio);
        data.(o + 4) <- log (sy *. ratio);
        data.(o + 5) <- log (sz *. ratio);
        data.(o + 6) <- qw; data.(o + 7) <- qx;
        data.(o + 8) <- qy; data.(o + 9) <- qz;
        normals.(i * 3) <- n_new.x;
        normals.(i * 3 + 1) <- n_new.y;
        normals.(i * 3 + 2) <- n_new.z;
        bind_tri.(i) <- ti;
        bind_bary.(i * 3) <- w0;
        bind_bary.(i * 3 + 1) <- w1;
        bind_bary.(i * 3 + 2) <- w2
  done;
  ({ g with data; bind_tri; bind_bary; bind_version; normals },
   { mean_dist = (if g.n = 0 then 0.
                  else !sum_d /. float_of_int g.n);
     max_dist = !max_d;
     bound = Array.fold_left
         (fun acc t -> if t >= 0 then acc + 1 else acc) 0 bind_tri })

(* ---- rendering ---- *)

external render_kernel :
  float array -> float array -> bytes -> float array ->
  int -> int -> unit = "caml_gaussian_render_bc" "caml_gaussian_render"

external srgb_bytes : bytes -> unit = "caml_gaussian_srgb"

(* verts flat xyz, faces flat tri indices, colours flat rgb
   per tri, params as render (cam + bg), img/depth in-out *)
external raster_kernel :
  float array -> int array -> float array -> float array ->
  bytes -> float array -> int -> int -> unit
  = "caml_gaussian_raster_bc" "caml_gaussian_raster"

type camera = {
  pos : v3; right : v3; up : v3; fwd : v3;
  focal_px : float;        (* perspective *)
  ortho_h : float;         (* >0: orthographic height *)
}

let camera_of ~pos ~look ~fov_deg ~ortho_h ~h =
  let fwd = norm (sub look pos) in
  let right0 = cross fwd (v3 0. 0. 1.) in
  let right =
    if len2 right0 < 1e-12 then v3 1. 0. 0. else norm right0 in
  let up = cross right fwd in
  let focal =
    float_of_int h /. (2. *. tan (fov_deg *. pi /. 360.)) in
  { pos; right; up; fwd; focal_px = focal; ortho_h }

(* flat kernel input: exp scales, sigmoid opacity, SH
   colour evaluated for this camera (SH0 ignores it).
   Cached on the physical data/rest arrays + camera pos:
   repeated previews of one layer (the sculpt-loop case)
   skip the rebuild.  Layers are treated as immutable --
   every edit path copies data before writing. *)
let kernel_cache :
    (float array * float array * float * float * float
     * float array) option ref = ref None

let kernel_data g cam_pos =
  match !kernel_cache with
  | Some (data, rest, cx, cy, cz, d)
    when data == g.data && rest == g.rest
         && (g.sh_degree = 0
             || (cx = cam_pos.x && cy = cam_pos.y
                 && cz = cam_pos.z)) -> d
  | _ ->
      let d = Array.make (g.n * stride) 0. in
      for i = 0 to g.n - 1 do
        let o = i * stride in
        d.(o) <- g.data.(o); d.(o + 1) <- g.data.(o + 1);
        d.(o + 2) <- g.data.(o + 2);
        d.(o + 3) <- exp g.data.(o + 3);
        d.(o + 4) <- exp g.data.(o + 4);
        d.(o + 5) <- exp g.data.(o + 5);
        d.(o + 6) <- g.data.(o + 6); d.(o + 7) <- g.data.(o + 7);
        d.(o + 8) <- g.data.(o + 8); d.(o + 9) <- g.data.(o + 9);
        d.(o + 10) <- opacity g i;
        let c =
          if g.sh_degree = 0 then colour g i
          else colour_sh g i (norm (sub (centre g i) cam_pos)) in
        d.(o + 11) <- c.x; d.(o + 12) <- c.y; d.(o + 13) <- c.z
      done;
      kernel_cache := Some (g.data, g.rest, cam_pos.x, cam_pos.y,
                            cam_pos.z, d);
      d

let srgb_of_linear x =
  let x = max 0. (min 1. x) in
  if x <= 0.0031308 then 12.92 *. x
  else 1.055 *. (x ** (1. /. 2.4)) -. 0.055

(* render into RGBA bytes (linear values stored as bytes;
   caller converts).  depth = [||] pure, else hybrid over a
   prefilled img + mesh depth buffer. *)
let render_into g cam ~w ~h ~bg ~threads ~img ~depth ~tol =
  let par = [| cam.pos.x; cam.pos.y; cam.pos.z;
               cam.right.x; cam.right.y; cam.right.z;
               cam.up.x; cam.up.y; cam.up.z;
               cam.fwd.x; cam.fwd.y; cam.fwd.z;
               cam.focal_px; cam.ortho_h;
               bg.x; bg.y; bg.z;
               float_of_int threads; tol |] in
  render_kernel (kernel_data g cam.pos) par img depth w h

let render g cam ~w ~h ~bg ~threads =
  let img = Bytes.make (w * h * 4) '\000' in
  render_into g cam ~w ~h ~bg ~threads ~img ~depth:[||] ~tol:0.;
  img

(* Pack the topology once per fit; vertices once per trial, shared
   across all cameras. Mesh previews retain their existing API. *)
let raster_faces tris =
  let faces = Array.make (Array.length tris * 3) 0 in
  Array.iteri (fun i (a,b,c) ->
    faces.(3*i) <- a; faces.(3*i+1) <- b; faces.(3*i+2) <- c) tris;
  faces

let raster_vertices vertices =
  let verts = Array.make (Array.length vertices * 3) 0. in
  Array.iteri (fun i v ->
    verts.(i * 3) <- v.x; verts.(i * 3 + 1) <- v.y;
    verts.(i * 3 + 2) <- v.z) vertices;
  verts

(* In geometry mode (no colours), the image holds native uint32
   triangle indices + 1, zero for background, instead of RGBA. *)
let raster_buffers verts faces colours cam ~w ~h ~bg =
  if w <= 0 || h <= 0 || w > 16384 || h > 16384
     || Array.length faces mod 3 <> 0
     || (Array.length colours <> 0 && Array.length colours <> Array.length faces)
  then invalid_arg "invalid raster dimensions or colours";
  let img = Bytes.make (w * h * 4) '\000' in
  let depth = Array.make (w * h) 1e30 in
  let par = [| cam.pos.x; cam.pos.y; cam.pos.z;
               cam.right.x; cam.right.y; cam.right.z;
               cam.up.x; cam.up.y; cam.up.z;
               cam.fwd.x; cam.fwd.y; cam.fwd.z;
               cam.focal_px; cam.ortho_h;
               bg.x; bg.y; bg.z; 0.; 0. |] in
  raster_kernel verts faces colours par img depth w h;
  (img, depth)


(* flat-shaded mesh raster with depth, for mesh/hybrid
   preview and as the differential baseline.  Colour per
   tri from colour_fn, lambert vs camera; the pixel loop
   is the C kernel (phase 1 OCaml loop was the hybrid
   bottleneck), same projection/shading arithmetic. *)
let raster_mesh (m : Mesh.mesh) cam ~w ~h ~bg ~colour_fn =
  let tris = tris_of_mesh m in
  let colours = Array.make (Array.length tris * 3) 0. in
  Array.iteri (fun ti _ ->
    let col = colour_fn ti in
    colours.(ti * 3) <- col.x; colours.(ti * 3 + 1) <- col.y;
    colours.(ti * 3 + 2) <- col.z) tris;
  raster_buffers (raster_vertices m.Mesh.verts) (raster_faces tris)
    colours cam ~w ~h ~bg

(* ---- multi-view colour optimisation (phase 3) ----
   Known geometry + known cameras: fit SH coefficients
   (all degrees the layer carries) to reference images.
   Rendering is linear in the coefficients, so the C
   kernel returns the exact MSE gradient; Adam here.
   Geometry, opacity and cameras are NOT fitted -- photo
   reconstruction / camera solve stay out of scope. *)

external optimize_kernel :
  float array -> float array -> float array -> float array ->
  float array -> int -> int -> float
  = "caml_gaussian_optimize_bc" "caml_gaussian_optimize"

type opt_view = {
  cam : camera;
  ref_img : float array;  (* w*h*3 linear RGB *)
  w : int; h : int;
  holdout : bool;
}

type opt_stats = {
  views : int; train_views : int; holdout_views : int;
  rounds : int;
  train_psnr_before : float; train_psnr_after : float;
  holdout_psnr_before : float; holdout_psnr_after : float;
  seconds : float;
}

let psnr_of_mse mse =
  if mse <= 0. then 99. else -10. *. log10 mse

let optimize g views ~rounds ~lr ~threads ~bg =
  if g.n = 0 then invalid_arg "gaussian_optimize: no gaussians";
  if views = [] then
    invalid_arg "gaussian_optimize: no reference views";
  if rounds < 1 then
    invalid_arg "gaussian_optimize: rounds must be >= 1";
  if not (lr > 0. && Float.is_finite lr) then
    invalid_arg "gaussian_optimize: lr must be positive finite";
  let train = List.filter (fun v -> not v.holdout) views in
  let hold = List.filter (fun v -> v.holdout) views in
  if train = [] then
    invalid_arg "gaussian_optimize: no training views \
                 (all views are holdout)";
  List.iter (fun v ->
    if v.w < 1 || v.h < 1
       || Array.length v.ref_img <> v.w * v.h * 3 then
      invalid_arg "gaussian_optimize: reference image size \
                   does not match its camera view";
    Array.iter (fun x ->
      if not (Float.is_finite x) then
        invalid_arg "gaussian_optimize: non-finite reference \
                     pixel") v.ref_img) views;
  let p = (g.sh_degree + 1) * (g.sh_degree + 1) in
  let per = p - 1 in
  let ncoef = g.n * 3 * p in
  let coef = Array.make ncoef 0. in
  for i = 0 to g.n - 1 do
    for k = 0 to 2 do
      coef.((i * 3 + k) * p) <- g.data.(i * stride + 11 + k);
      for j = 0 to per - 1 do
        coef.((i * 3 + k) * p + 1 + j) <-
          g.rest.(i * (3 * per) + k * per + j)
      done
    done
  done;
  (* geometry flat input; colour slots are ignored by the
     optimisation kernel (colour comes from coef) *)
  let flat = kernel_data g (List.hd views).cam.pos in
  let threads =
    let cap = max 1 (96_000_000 / max 1 (ncoef * 8)) in
    max 1 (min (min threads 64) cap) in
  let grad = Array.make (threads * ncoef) 0. in
  let par_of v eval_only =
    let c = v.cam in
    [| c.pos.x; c.pos.y; c.pos.z;
       c.right.x; c.right.y; c.right.z;
       c.up.x; c.up.y; c.up.z;
       c.fwd.x; c.fwd.y; c.fwd.z;
       c.focal_px; c.ortho_h;
       bg.x; bg.y; bg.z;
       float_of_int threads; if eval_only then 1. else 0. |] in
  let eval_views vs =
    if vs = [] then nan
    else begin
      let tot = ref 0. in
      List.iter (fun v ->
        tot := !tot +. optimize_kernel flat coef grad v.ref_img
            (par_of v true) v.w v.h) vs;
      !tot /. float_of_int (List.length vs)
    end in
  let t0 = Unix.gettimeofday () in
  let train_before = eval_views train in
  let hold_before = eval_views hold in
  let m_adam = Array.make ncoef 0. in
  let v_adam = Array.make ncoef 0. in
  let beta1 = 0.9 and beta2 = 0.999 and eps = 1e-8 in
  for round = 1 to rounds do
    Array.fill grad 0 (Array.length grad) 0.;
    List.iter (fun v ->
      ignore (optimize_kernel flat coef grad v.ref_img
                (par_of v false) v.w v.h)) train;
    let inv_views = 1. /. float_of_int (List.length train) in
    let bc1 = 1. -. beta1 ** float_of_int round in
    let bc2 = 1. -. beta2 ** float_of_int round in
    for i = 0 to ncoef - 1 do
      let gr = ref 0. in
      for t = 0 to threads - 1 do
        gr := !gr +. grad.(t * ncoef + i)
      done;
      (* small L2 pull on SH>0 terms only: view-dependent
         colour must earn its keep against held-out views *)
      let j = i mod p in
      let gr = !gr *. inv_views
               +. (if j > 0 then 1e-5 *. coef.(i) else 0.) in
      m_adam.(i) <- beta1 *. m_adam.(i) +. (1. -. beta1) *. gr;
      v_adam.(i) <- beta2 *. v_adam.(i)
                    +. (1. -. beta2) *. gr *. gr;
      let mh = m_adam.(i) /. bc1 in
      let vh = v_adam.(i) /. bc2 in
      coef.(i) <- coef.(i) -. lr *. mh /. (sqrt vh +. eps)
    done
  done;
  let train_after = eval_views train in
  let hold_after = eval_views hold in
  let data = Array.copy g.data in
  let rest = Array.copy g.rest in
  for i = 0 to g.n - 1 do
    for k = 0 to 2 do
      data.(i * stride + 11 + k) <- coef.((i * 3 + k) * p);
      for j = 0 to per - 1 do
        rest.(i * (3 * per) + k * per + j) <-
          coef.((i * 3 + k) * p + 1 + j)
      done
    done
  done;
  ({ g with data; rest },
   { views = List.length views;
     train_views = List.length train;
     holdout_views = List.length hold;
     rounds;
     train_psnr_before = psnr_of_mse train_before;
     train_psnr_after = psnr_of_mse train_after;
     holdout_psnr_before = psnr_of_mse hold_before;
     holdout_psnr_after = psnr_of_mse hold_after;
     seconds = Unix.gettimeofday () -. t0 })

(* ---- gaussians -> sculptable low-poly ---- *)

(* density splatted onto a Sculpt field; field value is a
   signed pseudo-distance: cell * (log iso - log density),
   negative inside.  iso is in density units where one
   surface gaussian of opacity o contributes about o at its
   centre plane. *)
let density_field g ~cell ~iso =
  if not (cell > 0. && Float.is_finite cell) then
    invalid_arg "gaussian: cell must be above 0";
  if not (Float.is_finite iso) then
    invalid_arg "gaussian: iso must be finite (0 = auto)";
  if g.n = 0 then invalid_arg "gaussian: no gaussians";
  let (lo, hi) = bbox g in
  let pad = cell *. 4. in
  let origin = (lo.x -. pad, lo.y -. pad, lo.z -. pad) in
  let dim a b =
    int_of_float ((b -. a +. 2. *. pad) /. cell) + 2 in
  let nx = dim lo.x hi.x and ny = dim lo.y hi.y
  and nz = dim lo.z hi.z in
  if nx * ny * nz > 64_000_000 then
    invalid_arg (Printf.sprintf
      "gaussian: cell %g makes a %dx%dx%d field (budget 64M cells)"
      cell nx ny nz);
  let dens = Array.make (nx * ny * nz) 0. in
  let numer = Array.make (nx * ny * nz) 0. in
  let (ox, oy, oz) = origin in
  for i = 0 to g.n - 1 do
    let c = centre g i in
    let (sx0, sy0, sz0) = scales g i in
    (* widen to the grid pitch so the shell closes on the
       voxel grid even when cell > sampling spacing *)
    let widen k s = sqrt (s *. s +. (k *. cell) ** 2.) in
    let (sx, sy, sz) =
      (widen 1.5 sx0, widen 1.5 sy0, widen 0.5 sz0) in
    let (ax, ay, az) = axes_of_quat (quat g i) in
    let op = opacity g i in
    let reach = 3. *. max sx (max sy sz) in
    let gx0 = max 0 (int_of_float ((c.x -. reach -. ox) /. cell))
    and gx1 = min (nx - 1)
        (int_of_float ((c.x +. reach -. ox) /. cell) + 1)
    and gy0 = max 0 (int_of_float ((c.y -. reach -. oy) /. cell))
    and gy1 = min (ny - 1)
        (int_of_float ((c.y +. reach -. oy) /. cell) + 1)
    and gz0 = max 0 (int_of_float ((c.z -. reach -. oz) /. cell))
    and gz1 = min (nz - 1)
        (int_of_float ((c.z +. reach -. oz) /. cell) + 1) in
    let isx = 1. /. sx and isy = 1. /. sy and isz = 1. /. sz in
    for gz = gz0 to gz1 do
      let rz = oz +. float_of_int gz *. cell -. c.z in
      for gy = gy0 to gy1 do
        let ry = oy +. float_of_int gy *. cell -. c.y in
        let row = (gz * ny + gy) * nx in
        for gx = gx0 to gx1 do
          let rx = ox +. float_of_int gx *. cell -. c.x in
          let u = (rx *. ax.x +. ry *. ax.y +. rz *. ax.z) *. isx in
          let v = (rx *. ay.x +. ry *. ay.y +. rz *. ay.z) *. isy in
          let w = (rx *. az.x +. ry *. az.y +. rz *. az.z) *. isz in
          let q = u*.u +. v*.v +. w*.w in
          if q < 9. then begin
            let wgt = op *. exp (-0.5 *. q) in
            dens.(row + gx) <- dens.(row + gx) +. wgt;
            (* signed distance to this splat's tangent plane *)
            numer.(row + gx) <- numer.(row + gx)
              +. wgt *. (rx *. az.x +. ry *. az.y +. rz *. az.z)
          end
        done
      done
    done
  done;
  (* Surface gaussians form a shell, not a solid: threshold
     the density, flood-fill the exterior, and take the
     signed chamfer distance to the shell boundary.  A hole
     in the shell leaks the fill -- widening above plus the
     iso choice are what close it; check_mesh reports the
     result honestly. *)
  (* MLS implicit surface: F = weighted signed distance to
     the splat tangent planes; the barrier is F < iso (iso in
     world units, 0 = through the splat centres).  Where the
     weight vanishes F is treated as outside; the flood fill
     below turns the closed band into a solid. *)
  let total = nx * ny * nz in
  let shell = Array.init total (fun i ->
    if dens.(i) <= 1.0 then false
    else
      let f = numer.(i) /. dens.(i) in
      f < iso && f > iso -. 2. *. cell) in
  let outside = Array.make total false in
  let queue = Array.make total 0 in
  let qh = ref 0 and qt = ref 0 in
  let push i =
    if not outside.(i) && not shell.(i) then begin
      outside.(i) <- true; queue.(!qt) <- i; incr qt
    end in
  for z = 0 to nz - 1 do for y = 0 to ny - 1 do
    push ((z * ny + y) * nx); push ((z * ny + y) * nx + nx - 1)
  done done;
  for z = 0 to nz - 1 do for x = 0 to nx - 1 do
    push (z * ny * nx + x); push (z * ny * nx + (ny - 1) * nx + x)
  done done;
  for y = 0 to ny - 1 do for x = 0 to nx - 1 do
    push (y * nx + x); push ((nz - 1) * ny * nx + y * nx + x)
  done done;
  let neighbours i =
    let x = i mod nx and y = (i / nx) mod ny and z = i / (nx * ny) in
    let acc = ref [] in
    if x > 0 then acc := (i - 1) :: !acc;
    if x < nx - 1 then acc := (i + 1) :: !acc;
    if y > 0 then acc := (i - nx) :: !acc;
    if y < ny - 1 then acc := (i + nx) :: !acc;
    if z > 0 then acc := (i - nx * ny) :: !acc;
    if z < nz - 1 then acc := (i + nx * ny) :: !acc;
    !acc in
  while !qh < !qt do
    let i = queue.(!qh) in incr qh;
    List.iter push (neighbours i)
  done;
  (* keep only the largest inside component: tangent-plane
     extensions spawn small islands off the surface *)
  let comp = Array.make total (-1) in
  let best = ref (-1) and best_size = ref 0 and ncomp = ref 0 in
  for start = 0 to total - 1 do
    if not outside.(start) && comp.(start) < 0 then begin
      let size = ref 0 in
      qh := 0; qt := 0;
      comp.(start) <- !ncomp; queue.(!qt) <- start; incr qt;
      while !qh < !qt do
        let i = queue.(!qh) in incr qh; incr size;
        List.iter (fun j ->
          if not outside.(j) && comp.(j) < 0 then begin
            comp.(j) <- !ncomp; queue.(!qt) <- j; incr qt
          end) (neighbours i)
      done;
      if !size > !best_size then begin
        best_size := !size; best := !ncomp
      end;
      incr ncomp
    end
  done;
  for i = 0 to total - 1 do
    if not outside.(i) && comp.(i) <> !best then outside.(i) <- true
  done;
  (* Phase 2 mask repair, before extraction:
     1. clamp to the splat-centre bbox + half a cell -- the
        tangent-plane band above an open rim otherwise grows
        a skirt ~3 cells past the last centres;
     2. majority smoothing (flip voxels with <=1 or >=5
        inside 6-neighbours, 3 rounds) removes 1-voxel
        bridges and fills 1-voxel tunnels, the source of
        most nonmanifold edges and voxel genus handles;
     3. fill enclosed cavities (outside components that do
        not reach the border) so they add no inner shell. *)
  for z = 0 to nz - 1 do for y = 0 to ny - 1 do
    for x = 0 to nx - 1 do
      let px = ox +. float_of_int x *. cell
      and py = oy +. float_of_int y *. cell
      and pz = oz +. float_of_int z *. cell in
      if px < lo.x -. 0.5 *. cell || px > hi.x +. 0.5 *. cell
         || py < lo.y -. 0.5 *. cell || py > hi.y +. 0.5 *. cell
         || pz < lo.z -. 0.5 *. cell || pz > hi.z +. 0.5 *. cell
      then outside.((z * ny + y) * nx + x) <- true
    done
  done done;
  for _round = 1 to 3 do
    let flips = ref [] in
    for z = 1 to nz - 2 do for y = 1 to ny - 2 do
      for x = 1 to nx - 2 do
        let i = (z * ny + y) * nx + x in
        let cnt =
          (if outside.(i - 1) then 0 else 1)
          + (if outside.(i + 1) then 0 else 1)
          + (if outside.(i - nx) then 0 else 1)
          + (if outside.(i + nx) then 0 else 1)
          + (if outside.(i - nx * ny) then 0 else 1)
          + (if outside.(i + nx * ny) then 0 else 1) in
        if (not outside.(i) && cnt <= 1)
           || (outside.(i) && cnt >= 5)
        then flips := i :: !flips
      done
    done done;
    List.iter (fun i -> outside.(i) <- not outside.(i)) !flips
  done;
  let reached = Array.make total false in
  qh := 0; qt := 0;
  let push_out i =
    if outside.(i) && not reached.(i) then begin
      reached.(i) <- true; queue.(!qt) <- i; incr qt
    end in
  for z = 0 to nz - 1 do for y = 0 to ny - 1 do
    push_out ((z * ny + y) * nx);
    push_out ((z * ny + y) * nx + nx - 1)
  done done;
  for z = 0 to nz - 1 do for x = 0 to nx - 1 do
    push_out (z * ny * nx + x);
    push_out (z * ny * nx + (ny - 1) * nx + x)
  done done;
  for y = 0 to ny - 1 do for x = 0 to nx - 1 do
    push_out (y * nx + x);
    push_out ((nz - 1) * ny * nx + y * nx + x)
  done done;
  while !qh < !qt do
    let i = queue.(!qh) in incr qh;
    List.iter push_out (neighbours i)
  done;
  for i = 0 to total - 1 do
    if outside.(i) && not reached.(i) then outside.(i) <- false
  done;
  (* inside = largest component; BFS layer distance to the
     boundary on both sides *)
  let inside i = not outside.(i) in
  let dist = Array.make total (-1) in
  qh := 0; qt := 0;
  for i = 0 to total - 1 do
    if inside i
       && List.exists (fun j -> outside.(j)) (neighbours i)
    then begin dist.(i) <- 0; queue.(!qt) <- i; incr qt end
  done;
  if !qt = 0 then
    invalid_arg
      "gaussian: density shell encloses nothing; lower iso=        or use a smaller cell=";
  while !qh < !qt do
    let i = queue.(!qh) in incr qh;
    List.iter (fun j ->
      if inside j && dist.(j) < 0 then begin
        dist.(j) <- dist.(i) + 1; queue.(!qt) <- j; incr qt
      end) (neighbours i)
  done;
  let dist_out = Array.make total (-1) in
  qh := 0; qt := 0;
  for i = 0 to total - 1 do
    if outside.(i)
       && List.exists (fun j -> inside j) (neighbours i)
    then begin dist_out.(i) <- 0; queue.(!qt) <- i; incr qt end
  done;
  while !qh < !qt do
    let i = queue.(!qh) in incr qh;
    List.iter (fun j ->
      if outside.(j) && dist_out.(j) < 0 then begin
        dist_out.(j) <- dist_out.(i) + 1; queue.(!qt) <- j; incr qt
      end) (neighbours i)
  done;
  let f = Sculpt.make ~nx ~ny ~nz ~origin ~cell in
  for i = 0 to total - 1 do
    f.Sculpt.d.(i) <-
      if inside i then
        -. cell *. (float_of_int (max 0 dist.(i)) +. 0.5)
      else
        cell *. (float_of_int (max 0 dist_out.(i)) +. 0.5)
  done;
  (* one 6-neighbour blur pass: surface nets pinch at voxel
     diagonal contacts, blurring the signed field removes
     most non-manifold edges *)
  let src = Array.copy f.Sculpt.d in
  for z = 1 to nz - 2 do for y = 1 to ny - 2 do
    for x = 1 to nx - 2 do
      let i = (z * ny + y) * nx + x in
      f.Sculpt.d.(i) <- (src.(i) *. 2.
        +. src.(i - 1) +. src.(i + 1)
        +. src.(i - nx) +. src.(i + nx)
        +. src.(i - nx * ny) +. src.(i + nx * ny)) /. 8.
    done
  done done;
  (f, iso)

type check = {
  faces : int; verts : int; watertight : bool;
  boundary : int; nonmanifold : int; shells : int;
  genus : int;
  volume : float; area : float; self_intersections : int;
}

(* segment vs triangle, Moeller-Trumbore *)
let seg_tri p q a b c =
  let e1 = sub b a and e2 = sub c a and dir = sub q p in
  let pv = cross dir e2 in
  let det = dot e1 pv in
  if abs_float det < 1e-14 then false
  else begin
    let inv = 1. /. det in
    let tv = sub p a in
    let u = dot tv pv *. inv in
    if u < 1e-9 || u > 1. -. 1e-9 then false
    else begin
      let qv = cross tv e1 in
      let v = dot dir qv *. inv in
      if v < 1e-9 || u +. v > 1. -. 1e-9 then false
      else begin
        let t = dot e2 qv *. inv in
        t > 1e-9 && t < 1. -. 1e-9
      end
    end
  end

let count_self_intersections (m : Mesh.mesh) =
  let tris = ref [] in
  List.iter (fun f ->
    match f with
    | a :: b :: rest ->
        let rec fan prev = function
          | [] -> ()
          | c :: tl -> tris := (a, prev, c) :: !tris; fan c tl in
        fan b rest
    | _ -> ()) m.Mesh.faces;
  let tris = Array.of_list !tris in
  let n = Array.length tris in
  if n = 0 then 0
  else begin
    (* spatial hash on triangle centroids *)
    let (lo, hi) = Mesh.bbox m in
    let diag = max 1e-9 (len (sub hi lo)) in
    let cell = diag /. 64. in
    let table : (int * int * int, int list) Hashtbl.t =
      Hashtbl.create 4096 in
    let key_of p =
      (int_of_float ((p.x -. lo.x) /. cell),
       int_of_float ((p.y -. lo.y) /. cell),
       int_of_float ((p.z -. lo.z) /. cell)) in
    Array.iteri (fun i (a, b, c) ->
      let cen = mul (add (add m.Mesh.verts.(a) m.Mesh.verts.(b))
                       m.Mesh.verts.(c)) (1. /. 3.) in
      let k = key_of cen in
      Hashtbl.replace table k
        (i :: (try Hashtbl.find table k with Not_found -> []))) tris;
    let count = ref 0 in
    let seen = Array.make n (-1) in
    Array.iteri (fun i (a, b, c) ->
      let cen = mul (add (add m.Mesh.verts.(a) m.Mesh.verts.(b))
                       m.Mesh.verts.(c)) (1. /. 3.) in
      let (kx, ky, kz) = key_of cen in
      for dx = -1 to 1 do for dy = -1 to 1 do for dz = -1 to 1 do
        let lst =
          try Hashtbl.find table (kx + dx, ky + dy, kz + dz)
          with Not_found -> [] in
        List.iter (fun j ->
          if j > i && seen.(j) <> i then begin
            seen.(j) <- i;
            let (d, e, f) = tris.(j) in
            let shared =
              List.exists (fun v -> v = d || v = e || v = f) [a; b; c] in
            if not shared then begin
              let pa = m.Mesh.verts.(a) and pb = m.Mesh.verts.(b)
              and pc = m.Mesh.verts.(c) and pd = m.Mesh.verts.(d)
              and pe = m.Mesh.verts.(e) and pf = m.Mesh.verts.(f) in
              if seg_tri pa pb pd pe pf || seg_tri pb pc pd pe pf
                 || seg_tri pc pa pd pe pf
                 || seg_tri pd pe pa pb pc || seg_tri pe pf pa pb pc
                 || seg_tri pf pd pa pb pc
              then incr count
            end
          end) lst
      done done done) tris;
    !count
  end

let check_mesh (m : Mesh.mesh) : check =
  let r = Mesh.report m in
  { faces = r.Mesh.faces; verts = r.Mesh.verts;
    watertight = r.Mesh.watertight; boundary = r.Mesh.boundary;
    nonmanifold = r.Mesh.nonmanifold; shells = r.Mesh.shells;
    genus = r.Mesh.genus;
    volume = r.Mesh.volume; area = r.Mesh.area;
    self_intersections = count_self_intersections m }

let check_string (c : check) =
  Printf.sprintf
    "faces=%d verts=%d watertight=%s boundary=%d nonmanifold=%d \
     shells=%d genus=%d volume=%.6g area=%.6g self_intersections=%d"
    c.faces c.verts (if c.watertight then "ok" else "NO")
    c.boundary c.nonmanifold c.shells c.genus c.volume c.area
    c.self_intersections

(* Mesh-level repair after extraction: drop degenerate and
   duplicate triangles, resolve nonmanifold edges by keeping
   the two largest faces on each (the rest are voxel pinch
   artefacts), then fan-fill every boundary loop around its
   centroid.  Iterates because removal can expose new
   boundary; bounded so a pathological mesh fails honestly
   in the check report instead of looping. *)
let repair_mesh (m : Mesh.mesh) : Mesh.mesh =
  let verts = ref (Array.to_list m.Mesh.verts) in
  let nverts = ref (Array.length m.Mesh.verts) in
  let tri_area_arr vs (a, b, c) =
    0.5 *. len (cross (sub vs.(b) vs.(a)) (sub vs.(c) vs.(a))) in
  let current = ref (tris_of_mesh m |> Array.to_list) in
  for _round = 1 to 8 do
    let vs = Array.of_list !verts in
    (* degenerate + duplicate removal *)
    let seen = Hashtbl.create 4096 in
    let tris = List.filter (fun (a, b, c) ->
      if a = b || b = c || a = c then false
      else if tri_area_arr vs (a, b, c) <= 0. then false
      else begin
        let k = let s = List.sort compare [a; b; c] in
          (List.nth s 0, List.nth s 1, List.nth s 2) in
        if Hashtbl.mem seen k then false
        else begin Hashtbl.add seen k (); true end
      end) !current in
    (* nonmanifold edges: keep two largest faces *)
    let edge_faces : (int * int, int list) Hashtbl.t =
      Hashtbl.create 4096 in
    List.iteri (fun fi (a, b, c) ->
      List.iter (fun (u, v) ->
        let k = if u < v then (u, v) else (v, u) in
        Hashtbl.replace edge_faces k
          (fi :: (try Hashtbl.find edge_faces k
                  with Not_found -> [])))
        [(a, b); (b, c); (c, a)]) tris;
    let drop = Hashtbl.create 64 in
    let tris_arr = Array.of_list tris in
    Hashtbl.iter (fun _ fis ->
      if List.length fis > 2 then begin
        let sorted = List.sort (fun x y ->
          compare (tri_area_arr vs tris_arr.(y))
            (tri_area_arr vs tris_arr.(x))) fis in
        List.iteri (fun rank fi ->
          if rank >= 2 then Hashtbl.replace drop fi ()) sorted
      end) edge_faces;
    let tris = List.filteri (fun fi _ ->
      not (Hashtbl.mem drop fi)) tris in
    (* boundary loops -> centroid fans *)
    let directed : (int * int, int) Hashtbl.t =
      Hashtbl.create 4096 in
    List.iter (fun (a, b, c) ->
      List.iter (fun e ->
        Hashtbl.replace directed e
          ((try Hashtbl.find directed e with Not_found -> 0) + 1))
        [(a, b); (b, c); (c, a)]) tris;
    let next_of : (int, int list) Hashtbl.t = Hashtbl.create 256 in
    let boundary_edges = ref [] in
    Hashtbl.iter (fun (u, v) cnt ->
      let rev = try Hashtbl.find directed (v, u)
                with Not_found -> 0 in
      if cnt > rev then begin
        boundary_edges := (u, v) :: !boundary_edges;
        Hashtbl.replace next_of u
          (v :: (try Hashtbl.find next_of u with Not_found -> []))
      end) directed;
    if !boundary_edges = [] then current := tris
    else begin
      let used = Hashtbl.create 256 in
      let fans = ref [] in
      List.iter (fun (u0, v0) ->
        if not (Hashtbl.mem used (u0, v0)) then begin
          (* walk the loop u0 -> v0 -> ... -> u0 *)
          let loop = ref [u0] in
          Hashtbl.add used (u0, v0) ();
          let cur = ref v0 and guard = ref 0 in
          while !cur <> u0 && !guard < 100000 do
            incr guard;
            loop := !cur :: !loop;
            let nxts =
              try Hashtbl.find next_of !cur with Not_found -> [] in
            match List.find_opt (fun w ->
                    not (Hashtbl.mem used (!cur, w))) nxts with
            | Some w ->
                Hashtbl.add used (!cur, w) ();
                cur := w
            | None -> cur := u0
          done;
          let loop = List.rev !loop in
          if List.length loop >= 3 then begin
            let cen = List.fold_left (fun acc v ->
              add acc vs.(v)) zero loop in
            let cen = mul cen
                (1. /. float_of_int (List.length loop)) in
            let ci = !nverts in
            incr nverts;
            verts := !verts @ [cen];
            let arr = Array.of_list loop in
            for k = 0 to Array.length arr - 1 do
              (* fan face (next, cur, centroid) opposes the
                 boundary direction cur -> next *)
              fans := (arr.((k + 1) mod Array.length arr),
                       arr.(k), ci) :: !fans
            done
          end
        end) !boundary_edges;
      current := tris @ !fans
    end
  done;
  { Mesh.verts = Array.of_list !verts;
    faces = List.map (fun (a, b, c) -> [a; b; c]) !current }

(* extract + weld + repair; returns mesh, field (for clay
   sculpting), check before repair, check after, iso used.
   The clay field is the pre-repair field: a nonzero sculpt
   re-extracts from it (repair is an extraction-stage
   cleanup, not a field edit). *)
let lowpoly g ~cell ~iso =
  let (f, iso_used) = density_field g ~cell ~iso in
  let tris = Sculpt.extract_mesh f in
  let n = Array.length tris / 9 in
  if n = 0 then
    invalid_arg
      "gaussian: density never reaches iso; lower iso= or check scale";
  let verts = Array.init (n * 3) (fun i ->
    v3 tris.(i * 3) tris.(i * 3 + 1) tris.(i * 3 + 2)) in
  let faces = List.init n (fun i -> [i * 3; i * 3 + 1; i * 3 + 2]) in
  let m0 = Mesh.weld { Mesh.verts; faces } (cell *. 0.01) in
  let before = check_mesh m0 in
  let m = repair_mesh m0 in
  (m, f, before, check_mesh m, iso_used)
