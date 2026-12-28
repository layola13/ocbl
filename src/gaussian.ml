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

(* ---- rendering ---- *)

external render_kernel :
  float array -> float array -> bytes -> float array ->
  int -> int -> unit = "caml_gaussian_render_bc" "caml_gaussian_render"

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

(* flat kernel input: exp scales, sigmoid opacity, SH0 colour *)
let kernel_data g =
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
    let c = colour g i in
    d.(o + 11) <- c.x; d.(o + 12) <- c.y; d.(o + 13) <- c.z
  done;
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
  render_kernel (kernel_data g) par img depth w h

let render g cam ~w ~h ~bg ~threads =
  let img = Bytes.make (w * h * 4) '\000' in
  render_into g cam ~w ~h ~bg ~threads ~img ~depth:[||] ~tol:0.;
  img

(* flat-shaded mesh raster with depth, for mesh/hybrid
   preview and as the differential baseline.  Colour per
   face from colour_fn tri -> rgb, lambert vs camera. *)
let raster_mesh (m : Mesh.mesh) cam ~w ~h ~bg ~colour_fn =
  let img = Bytes.make (w * h * 4) '\000' in
  let depth = Array.make (w * h) 1e30 in
  for p = 0 to w * h - 1 do
    Bytes.set_uint8 img (p * 4)
      (int_of_float (max 0. (min 1. bg.x) *. 255. +. 0.5));
    Bytes.set_uint8 img (p * 4 + 1)
      (int_of_float (max 0. (min 1. bg.y) *. 255. +. 0.5));
    Bytes.set_uint8 img (p * 4 + 2)
      (int_of_float (max 0. (min 1. bg.z) *. 255. +. 0.5))
  done;
  let project p =
    let rel = sub p cam.pos in
    let xv = dot rel cam.right and yv = dot rel cam.up
    and zv = dot rel cam.fwd in
    if cam.ortho_h > 0. then
      let ppu = float_of_int h /. cam.ortho_h in
      (float_of_int w /. 2. +. xv *. ppu,
       float_of_int h /. 2. -. yv *. ppu, zv)
    else
      (float_of_int w /. 2. +. cam.focal_px *. xv /. zv,
       float_of_int h /. 2. -. cam.focal_px *. yv /. zv, zv) in
  let ti = ref 0 in
  List.iter (fun f ->
    match f with
    | a :: b :: rest ->
        let rec fan prev = function
          | [] -> ()
          | c :: tl ->
              let pa = m.Mesh.verts.(a) and pb = m.Mesh.verts.(prev)
              and pc = m.Mesh.verts.(c) in
              let (ax, ay, az) = project pa
              and (bx, by, bz) = project pb
              and (cx, cy, cz) = project pc in
              if cam.ortho_h > 0. || (az > 1e-6 && bz > 1e-6
                                      && cz > 1e-6) then begin
                let nrm = norm (cross (sub pb pa) (sub pc pa)) in
                let shade =
                  0.35 +. 0.65 *. abs_float (dot nrm cam.fwd) in
                let col = colour_fn !ti in
                let r = int_of_float
                    (max 0. (min 1. (col.x *. shade)) *. 255. +. 0.5)
                and gg = int_of_float
                    (max 0. (min 1. (col.y *. shade)) *. 255. +. 0.5)
                and bb = int_of_float
                    (max 0. (min 1. (col.z *. shade)) *. 255. +. 0.5) in
                let x0 = max 0 (int_of_float (floor (min ax (min bx cx))))
                and x1 = min (w - 1)
                    (int_of_float (ceil (max ax (max bx cx))))
                and y0 = max 0 (int_of_float (floor (min ay (min by cy))))
                and y1 = min (h - 1)
                    (int_of_float (ceil (max ay (max by cy)))) in
                let den = (by -. cy) *. (ax -. cx)
                          +. (cx -. bx) *. (ay -. cy) in
                if abs_float den > 1e-12 then
                  for y = y0 to y1 do
                    for x = x0 to x1 do
                      let px = float_of_int x +. 0.5
                      and py = float_of_int y +. 0.5 in
                      let w0 = ((by -. cy) *. (px -. cx)
                                +. (cx -. bx) *. (py -. cy)) /. den in
                      let w1 = ((cy -. ay) *. (px -. cx)
                                +. (ax -. cx) *. (py -. cy)) /. den in
                      let w2 = 1. -. w0 -. w1 in
                      if w0 >= 0. && w1 >= 0. && w2 >= 0. then begin
                        let z = w0 *. az +. w1 *. bz +. w2 *. cz in
                        let pix = y * w + x in
                        if z < depth.(pix) then begin
                          depth.(pix) <- z;
                          Bytes.set_uint8 img (pix * 4) r;
                          Bytes.set_uint8 img (pix * 4 + 1) gg;
                          Bytes.set_uint8 img (pix * 4 + 2) bb;
                          Bytes.set_uint8 img (pix * 4 + 3) 255
                        end
                      end
                    done
                  done
              end;
              incr ti;
              fan c tl in
        fan b rest
    | _ -> ()) m.Mesh.faces;
  (img, depth)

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
    volume = r.Mesh.volume; area = r.Mesh.area;
    self_intersections = count_self_intersections m }

let check_string (c : check) =
  Printf.sprintf
    "faces=%d verts=%d watertight=%s boundary=%d nonmanifold=%d \
     shells=%d volume=%.6g area=%.6g self_intersections=%d"
    c.faces c.verts (if c.watertight then "ok" else "NO")
    c.boundary c.nonmanifold c.shells c.volume c.area
    c.self_intersections

(* extract + weld; returns mesh, field (for clay sculpting),
   and the check report *)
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
  let m = Mesh.weld { Mesh.verts; faces } (cell *. 0.01) in
  (m, f, check_mesh m, iso_used)
