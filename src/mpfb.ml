(* MPFB / MakeHuman parametric head: base mesh loader and
   the AI-callable face() entry point.

   Data: Mpfb_data (CC0 asset, provenance there).  This
   module is original code; no MPFB (GPL) code is copied.

   Axes: MakeHuman (x right, y up, z front, decimetres)
   -> ocbl (x right, y back, z up, metres, face toward
   -y): X = x, Y = -z, Z = y, scaled by [scale]
   (default 0.1 = dm->m) about the head centre
   (0, 0.6, 7.27) dm, then translated by [at].

   Morph targets plug in through [offsets]: a function
   from the ORIGINAL base-mesh vertex index (Mpfb_data
   orig table) to a displacement in MakeHuman dm,
   applied before the axis/scale map.  [weights] names
   are validated against [known_weights] (empty until
   target threads register theirs): an unknown name
   fails loudly, never silently ignored.

   Presets (age/race/sex) resolve by default through
   [default_preset_offsets]: Morph.load_dir on
   demos/assets/mpfb/targets + Mpfb_macro.  NOTE the
   shipped .target indices address the base_head.obj
   SUBSET (0..5455, verified: nose-width entries land
   on the nose only under subset addressing), not the
   full mesh; index_map.txt (subset -> original) is
   the bridge to the orig table above, and deltas are
   metres in ocbl axes (x right, y back, z up), so
   they are converted to MakeHuman dm here.  A preset
   whose macro targets are not all shipped fails
   loudly listing the missing targets -- the base
   mesh is never silently passed off as the preset.

   [eyes]/[brows] append eyeball spheres / brow strips
   fitted to the measured socket geometry (constants
   and measurements at [eye_centre_mh] below). *)

open Math

let provenance =
  "MakeHuman base mesh hm08 (head+neck/shoulders), \
   makehumancommunity/mpfb2 src/mpfb/data/3dobjs/base.obj, \
   CC0 1.0 Universal"

let nv = Mpfb_data.nv
let nf = Mpfb_data.nf

(* ---- base64 + packed record decode (once, lazy) ---- *)

let b64_val c =
  match c with
  | 'A' .. 'Z' -> Char.code c - Char.code 'A'
  | 'a' .. 'z' -> Char.code c - Char.code 'a' + 26
  | '0' .. '9' -> Char.code c - Char.code '0' + 52
  | '+' -> 62
  | '/' -> 63
  | '=' -> 0
  | _ -> invalid_arg "Mpfb: bad base64 in packed data"

let decode_b64 s =
  let n = String.length s in
  if n mod 4 <> 0 then invalid_arg "Mpfb: packed data length";
  let pad =
    if n >= 2 && s.[n - 1] = '=' && s.[n - 2] = '=' then 2
    else if n >= 1 && s.[n - 1] = '=' then 1 else 0 in
  let out = Bytes.make (n / 4 * 3 - pad) '\000' in
  let o = ref 0 in
  for i = 0 to n / 4 - 1 do
    let a = b64_val s.[i * 4] and b = b64_val s.[i * 4 + 1]
    and c = b64_val s.[i * 4 + 2] and d = b64_val s.[i * 4 + 3] in
    let v = (a lsl 18) lor (b lsl 12) lor (c lsl 6) lor d in
    if !o < Bytes.length out then
      Bytes.set out !o (Char.chr ((v lsr 16) land 255));
    if !o + 1 < Bytes.length out then
      Bytes.set out (!o + 1) (Char.chr ((v lsr 8) land 255));
    if !o + 2 < Bytes.length out then
      Bytes.set out (!o + 2) (Char.chr (v land 255));
    o := !o + 3
  done;
  out

type base = {
  verts_mh : v3 array;      (* MakeHuman dm axes *)
  orig : int array;         (* full base-mesh index *)
  faces : int list list;
}

let load () =
  let raw = decode_b64 Mpfb_data.packed in
  let need = nv * 6 + nv * 2 + nf * 8 in
  if Bytes.length raw <> need then
    invalid_arg "Mpfb: packed data size mismatch";
  let i16 o =
    let v = Char.code (Bytes.get raw o)
            lor (Char.code (Bytes.get raw (o + 1)) lsl 8) in
    if v >= 32768 then v - 65536 else v in
  let u16 o =
    Char.code (Bytes.get raw o)
    lor (Char.code (Bytes.get raw (o + 1)) lsl 8) in
  let verts_mh = Array.init nv (fun i ->
    v3 (float_of_int (i16 (i * 6)) *. 1e-4)
       (float_of_int (i16 (i * 6 + 2)) *. 1e-4 +. 5.5)
       (float_of_int (i16 (i * 6 + 4)) *. 1e-4 +. 0.6)) in
  let orig = Array.init nv (fun i -> u16 (nv * 6 + i * 2)) in
  let fo = nv * 8 in
  let faces = List.init nf (fun i ->
    [ u16 (fo + i * 8); u16 (fo + i * 8 + 2);
      u16 (fo + i * 8 + 4); u16 (fo + i * 8 + 6) ]) in
  { verts_mh; orig; faces }

let base = lazy (load ())
let base_verts () = (Lazy.force base).verts_mh
let orig_indices () = (Lazy.force base).orig
let base_faces () = (Lazy.force base).faces

(* ---- auxiliary CC0 data (Mpfb_aux_data): true UVs,
   helper teeth/tongue, standard-rig skin weights ---- *)

type aux = {
  uv_primary : (float * float) array;
  uv_corner : (float * float) array array; (* per skin face *)
  helpers : (int array * v3 array * int list list) array;
    (* upper teeth, lower teeth, tongue: orig, verts_mh, faces *)
  weights : (int * float) list array;
    (* head, jaw, eye_l, eye_r, neck: (skin vertex, w) *)
}

let load_aux () =
  let raw = decode_b64 Mpfb_aux_data.packed in
  let pos = ref 0 in
  let u16 () =
    let v = Char.code (Bytes.get raw !pos)
            lor (Char.code (Bytes.get raw (!pos + 1)) lsl 8) in
    pos := !pos + 2; v in
  let i16 () =
    let v = u16 () in if v >= 32768 then v - 65536 else v in
  let uv () =
    let u = float_of_int (u16 ()) /. 65535. in
    let v = float_of_int (u16 ()) /. 65535. in (u, v) in
  let uv_primary = Array.init nv (fun _ -> uv ()) in
  let b = Lazy.force base in
  let uv_corner = Array.of_list
    (List.map (fun f ->
       Array.of_list (List.map (fun i -> uv_primary.(i)) f))
       b.faces) in
  let n_over = u16 () in
  for _ = 1 to n_over do
    let fi = u16 () in
    let ci = Char.code (Bytes.get raw !pos) in incr pos;
    let p = uv () in
    if fi < Array.length uv_corner
       && ci < Array.length uv_corner.(fi)
    then uv_corner.(fi).(ci) <- p
    else invalid_arg "Mpfb: aux UV override out of range"
  done;
  let helpers = Array.init 3 (fun _ ->
    let hnv = u16 () and hnf = u16 () in
    let orig = Array.make hnv 0 in
    let verts = Array.init hnv (fun i ->
      orig.(i) <- u16 ();
      let x = float_of_int (i16 ()) *. 1e-4 in
      let y = float_of_int (i16 ()) *. 1e-4 +. 5.5 in
      let z = float_of_int (i16 ()) *. 1e-4 +. 0.6 in
      v3 x y z) in
    let faces = List.init hnf (fun _ ->
      [ u16 (); u16 (); u16 (); u16 () ]) in
    (orig, verts, faces)) in
  let weights = Array.init 5 (fun _ ->
    let n = u16 () in
    List.init n (fun _ ->
      let i = u16 () in
      let w = float_of_int (u16 ()) /. 10000. in (i, w))) in
  if !pos <> Bytes.length raw then
    invalid_arg "Mpfb: aux packed data size mismatch";
  { uv_primary; uv_corner; helpers; weights }

let aux = lazy (load_aux ())

(* True MakeHuman UV layout (not a cylindrical unwrap):
   per-vertex primary UV and per-face-corner UV with
   seam corners resolved.  v is OBJ-style (0 = bottom
   of the diffuse image). *)
let skin_uv () = (Lazy.force aux).uv_primary
let skin_face_uv () =
  Array.to_list (Array.map Array.to_list
                   (Lazy.force aux).uv_corner)

(* One assembly piece: verts, faces (indices offset by
   the piece base) and per-face-corner UVs, parallel to
   faces.  Every piece carries its own parametric UV --
   no cylindrical fallback anywhere. *)
type piece = {
  pv : v3 array;
  pf : int list list;
  puv : (float * float) list list;
}

let piece_of_uv_array verts faces uv_of_vert =
  { pv = verts; pf = faces;
    puv = List.map (List.map (fun i -> uv_of_vert i)) faces }

(* Bilinear diffuse sampling at true UV.  [img] is
   row-major RGB triples, row 0 = top of image. *)
let diffuse_sample img ~w ~h u v =
  if w <= 0 || h <= 0 || Array.length img < w * h * 3 then
    invalid_arg "Mpfb.diffuse_sample: bad image buffer";
  let fx = (u -. floor u) *. float_of_int w -. 0.5 in
  let fy = (1. -. v) *. float_of_int h -. 0.5 in
  let x0 = int_of_float (floor fx)
  and y0 = int_of_float (floor fy) in
  let tx = fx -. floor fx and ty = fy -. floor fy in
  let px xx yy =
    let xx = ((xx mod w) + w) mod w in
    let yy = max 0 (min (h - 1) yy) in
    let i = (yy * w + xx) * 3 in
    (img.(i), img.(i + 1), img.(i + 2)) in
  let mix a b t = a +. (b -. a) *. t in
  let (r00, g00, b00) = px x0 y0 and (r10, g10, b10) = px (x0+1) y0
  and (r01, g01, b01) = px x0 (y0+1)
  and (r11, g11, b11) = px (x0+1) (y0+1) in
  (mix (mix r00 r10 tx) (mix r01 r11 tx) ty,
   mix (mix g00 g10 tx) (mix g01 g11 tx) ty,
   mix (mix b00 b10 tx) (mix b01 b11 tx) ty)

let skin_vertex_colors img ~w ~h =
  Array.map (fun (u, v) -> diffuse_sample img ~w ~h u v)
    (skin_uv ())

(* morph weight names registered by target threads *)
let known_weights : string list ref = ref []


(* ---- white-model presets: age / sex / race ----
   AI-selectable, e.g. "middleage_caucasian_female",
   "old_african_female", "young_asian_male" (spaces and
   hyphens accepted, case-insensitive).  A preset is the
   MakeHuman macro-target combination for that age/sex/
   race; [preset_offsets] holds the resolver (the
   shipped-data default below; replaceable by tests /
   other threads).  The base mesh is skin with eye
   sockets and lids but no eyeballs/brows; [eyes] and
   [brows] append those (see below). *)

type age = Baby | Child | Young | Middleage | Old
type sex = Female | Male
type race = Caucasian | African | Asian
type preset = { age : age; sex : sex; race : race }

let age_name = function
  | Baby -> "baby" | Child -> "child" | Young -> "young"
  | Middleage -> "middleage" | Old -> "old"
let sex_name = function Female -> "female" | Male -> "male"
let race_name = function
  | Caucasian -> "caucasian" | African -> "african"
  | Asian -> "asian"
let preset_name p =
  age_name p.age ^ "_" ^ race_name p.race ^ "_" ^ sex_name p.sex

let all_presets =
  List.concat_map (fun age ->
    List.concat_map (fun race ->
      List.map (fun sex -> { age; sex; race }) [Female; Male])
      [Caucasian; African; Asian])
    [Baby; Child; Young; Middleage; Old]

let preset_of_string s =
  let norm = String.map (fun c ->
    match c with ' ' | '-' -> '_' | c -> Char.lowercase_ascii c) s in
  match List.find_opt (fun p -> preset_name p = norm) all_presets with
  | Some p -> p
  | None -> invalid_arg
      ("Mpfb.face: unknown preset " ^ s
       ^ " (want age_race_sex, e.g. middleage_caucasian_female;           ages baby/child/young/middleage/old, races           caucasian/african/asian, sexes female/male)")

(* ---- preset resolver: shipped targets + macro ---- *)

(* Preset -> macro sliders.  Age sculpt points are
   baby/child/young/old; middleage has no sculpt, so it
   interpolates at 45 years on the macro age scale.
   Muscle/weight/height/proportions/cup/firmness stay
   neutral (0.5): a preset names age/race/sex only. *)
let params_of_preset p =
  let age = match p.age with
    | Baby -> 0. | Child -> 0.1875 | Young -> 0.5
    | Middleage -> Mpfb_macro.age_of_years 45.
    | Old -> 1. in
  { Mpfb_macro.default_params with
    gender = (match p.sex with Female -> 0. | Male -> 1.);
    age;
    african = (if p.race = African then 1. else 0.);
    asian = (if p.race = Asian then 1. else 0.);
    caucasian = (if p.race = Caucasian then 1. else 0.) }

(* Asset root: demos/assets/mpfb under the cwd (the repo
   root in normal use), overridable with MPFB_ASSETS. *)
let assets_root () =
  match Sys.getenv_opt "MPFB_ASSETS" with
  | Some d -> d
  | None -> "demos/assets/mpfb"

(* (registry, subset-index -> original-index), loaded
   once on first preset use; a missing tree is loud. *)
let shipped : (Morph.registry * int array) lazy_t = lazy (
  let root = assets_root () in
  let targets_dir = Filename.concat root "targets" in
  let reg =
    try Morph.load_dir targets_dir
    with Morph.Morph_error e ->
      invalid_arg ("Mpfb.face: cannot load morph targets: " ^ e
                   ^ " (run from the repo root or set MPFB_ASSETS)") in
  let map_path = Filename.concat root "index_map.txt" in
  let text =
    try Morph.read_file map_path
    with Morph.Morph_error e ->
      invalid_arg ("Mpfb.face: cannot load index map: " ^ e) in
  let index_map =
    String.split_on_char '\n' text
    |> List.concat_map (String.split_on_char ' ')
    |> List.concat_map (String.split_on_char '\t')
    |> List.filter (fun s -> s <> "" && s <> "\r")
    |> List.map (fun s ->
         match int_of_string_opt s with
         | Some i when i >= 0 -> i
         | _ -> invalid_arg
             ("Mpfb.face: bad index_map entry " ^ s
              ^ " in " ^ map_path))
    |> Array.of_list in
  if Array.length index_map = 0 then
    invalid_arg ("Mpfb.face: empty index map " ^ map_path);
  (reg, index_map))

(* Resolved offset tables, cached per preset name. *)
let preset_cache : (string, int -> v3) Hashtbl.t =
  Hashtbl.create 32

let rec default_preset_offsets p =
  let name = preset_name p in
  match Hashtbl.find_opt preset_cache name with
  | Some f -> f
  | None ->
      let (reg, index_map) = Lazy.force shipped in
      let (applied, missing) =
        Mpfb_macro.resolve reg (params_of_preset p) in
      if missing <> [] then
        invalid_arg
          ("Mpfb.face: preset " ^ name
           ^ " macro targets not shipped (missing: "
           ^ String.concat ", "
               (List.map (fun (fam, n, w) ->
                  Printf.sprintf "%s/%s=%.3f"
                    (Mpfb_macro.family_name fam) n w) missing)
           ^ "); refusing to pass off the base mesh as "
           ^ name);
      let f = offsets_of_weights applied in
      Hashtbl.replace preset_cache name f;
      f

(* Any shipped target weights [(name, weight)] -> orig-index
   -> dm offset function.  This is the one bridge every
   parameter layer (preset macro, 108 face params,
   expression) goes through, so index/unit conversion
   lives in exactly one place.  Unknown target names fail
   loudly via Morph.registry_find. *)
and offsets_of_weights applied =
  let (reg, index_map) = Lazy.force shipped in
  let table : (int, v3) Hashtbl.t = Hashtbl.create 4096 in
  List.iter (fun (tname, w) ->
    let t = Morph.registry_find reg tname in
    Array.iteri (fun k subset ->
      if subset >= Array.length index_map then
        invalid_arg
          (Printf.sprintf
             "Mpfb.face: target %s index %d outside \
              index_map (%d entries)"
             tname subset (Array.length index_map));
      (* subset -> original full-mesh index; delta
         metres ocbl (x, y-back, z-up) -> dm
         MakeHuman (x, y-up, z-front) *)
      let orig = index_map.(subset) in
      (* delta metres -> dm: x10 *)
      let d = v3 (10. *. w *. t.Morph.delta.(3 * k))
                 (10. *. w *. t.Morph.delta.(3 * k + 2))
                 (-10. *. w *. t.Morph.delta.(3 * k + 1)) in
      let old = match Hashtbl.find_opt table orig with
        | Some v -> v | None -> zero in
      Hashtbl.replace table orig (add old d)) t.Morph.idx)
    applied;
  fun orig -> match Hashtbl.find_opt table orig with
    | Some v -> v | None -> zero

(* The shipped target registry (for catalog/discovery). *)
let shipped_registry () = fst (Lazy.force shipped)

(* Macro sliders -> (offsets, warnings).  Missing
   race/universal targets are a loud error (the head
   itself would be wrong).  Missing breast/height/
   proportions targets are skipped WITH a named warning:
   those families act below the head cut / on body
   proportions, and the shipped CC0 subset does not
   carry them -- the skip is reported, never silent. *)
let macro_offsets (p : Mpfb_macro.params) =
  let reg = shipped_registry () in
  let (applied, missing) = Mpfb_macro.resolve reg p in
  let (fatal, soft) =
    List.partition (fun (fam, _, _) ->
      fam = Mpfb_macro.Race || fam = Mpfb_macro.Universal)
      missing in
  if fatal <> [] then
    invalid_arg
      ("Mpfb.face: macro targets not shipped (missing: "
       ^ String.concat ", "
           (List.map (fun (fam, n, w) ->
              Printf.sprintf "%s/%s=%.3f"
                (Mpfb_macro.family_name fam) n w) fatal)
       ^ "); check demos/assets/mpfb/targets");
  let warnings =
    if soft = [] then []
    else [ "macro families skipped (targets not shipped): "
           ^ String.concat ", "
               (List.map (fun (fam, n, w) ->
                  Printf.sprintf "%s/%s=%.3f"
                    (Mpfb_macro.family_name fam) n w) soft) ] in
  (offsets_of_weights applied, warnings)

(* Which presets fully resolve against the shipped
   subset (race/universal present). *)
let supported_presets () =
  let reg = shipped_registry () in
  List.filter (fun p ->
    let (_, missing) =
      Mpfb_macro.resolve reg (params_of_preset p) in
    not (List.exists (fun (fam, _, _) ->
           fam = Mpfb_macro.Race || fam = Mpfb_macro.Universal)
           missing)) all_presets

(* 108 face parameters [(name, value)] -> (offsets,
   warnings).  Unknown names are a loud error with
   suggestions (Mpfb_face.resolve). *)
let face_offsets assigns =
  let root = Filename.concat (assets_root ()) "targets" in
  match Mpfb_face.scan root with
  | Error e -> invalid_arg e
  | Ok cat ->
      (match Mpfb_face.resolve cat assigns with
       | Error e -> invalid_arg ("Mpfb.face: " ^ e)
       | Ok (weights, warnings) ->
           (offsets_of_weights weights, warnings))

(* Expression preset at intensity -> (offsets, missing).
   Missing detail targets are reported, not hidden. *)
let expr_offsets name intensity =
  let reg = shipped_registry () in
  let (applied, missing) =
    try Mpfb_macro.expression reg name intensity
    with Morph.Morph_error e -> invalid_arg ("Mpfb.face: " ^ e) in
  (offsets_of_weights applied, missing)

(* Expression units spec + race weights -> offsets.
   Unknown units fail loudly (Mpfb_macro.unit_weights). *)
let unit_offsets races spec =
  let reg = shipped_registry () in
  let weights =
    try Mpfb_macro.unit_weights reg races spec
    with Morph.Morph_error e -> invalid_arg ("Mpfb.face: " ^ e) in
  offsets_of_weights weights

let expression_unit_names () =
  Mpfb_macro.unit_names (shipped_registry ())

(* macro-target resolver: preset -> orig-index -> dm
   offset.  Defaults to the shipped-data resolver;
   assign None / another resolver to override. *)
let preset_offsets : (preset -> int -> v3) option ref =
  ref (Some default_preset_offsets)

let centre_x = 0. and centre_y = 7.27 and centre_z = 0.6 (* dm *)

(* MakeHuman dm -> ocbl output, same map as the skin. *)
let to_out ~scale ~at v =
  v3 (at.x +. scale *. (v.x -. centre_x))
     (at.y -. scale *. (v.z -. centre_z))
     (at.z +. scale *. (v.y -. centre_y))

(* ---- eyes ----
   Measured on demos/assets/mpfb/base_head.obj (metres,
   ocbl axes, face -y; skin = orig < 13380):
   - the eye-helper component (orig 14598..14669) is a
     sphere: centre (+-0.03078, -0.12454, 0.72841),
     every vertex at radius 0.01495 from it;
   - the skin aperture (ray scan) spans x 0.024..0.044,
     z 0.726..0.732 per eye; lid-margin front surface
     y = -0.1413 (upper) / -0.1405 (lower);
   - head width W = 0.1504 (max |x| over z 0.735..0.785,
     temple band, ears excluded), so IPD = 0.06156
     = 0.409 W (constraint 0.412 W).
   The helper sphere's front pole (-0.1395) sits behind
   the lid margins, so the centre is shifted 2.5 mm
   forward: pole -0.1420, convex past both margins,
   while the sphere still meets the skin inside the
   aperture rim -- only the iris cap shows.  Constants
   below are MakeHuman dm (x, y-up, z-front); the
   forward shift is +z there. *)
let eye_centre_mh side =
  v3 (side *. 0.3078) 7.2841 (1.2454 +. 0.025)
let eye_radius_dm = 0.1495

(* Mean morph offset of the socket skin, so preset /
   detail morphs carry the eyeball with the socket. *)
let socket_offset b offsets side =
  let c = eye_centre_mh side in
  let sum = ref zero and n = ref 0 in
  Array.iteri (fun i v ->
    if (v.x -. c.x) ** 2. +. (v.y -. c.y) ** 2.
       +. (v.z -. c.z) ** 2. < 0.18 ** 2.
       && v.z > 1.1 then begin
      sum := add !sum (offsets b.orig.(i)); incr n
    end) b.verts_mh;
  if !n = 0 then zero else mul !sum (1. /. float_of_int !n)

(* Complete convex sphere, poles on the front-back axis
   so the exposed cap is smooth.  Returns verts/faces
   with indices offset by [base_i]. *)
let eyeball ~scale ~at ~centre_mh ~base_i ?(gaze_yaw = 0.) ?(gaze_pitch = 0.) () : piece =
  let seg = 32 and rings = 24 in
  let r = eye_radius_dm in
  let pt theta phi =
    (* phi from +z (front) pole *)
    let sp = sin phi in
    to_out ~scale ~at
      (add centre_mh
         (v3 (r *. sp *. cos theta) (r *. sp *. sin theta)
             (r *. cos phi))) in
  let verts = ref [ pt 0. 0. ] in        (* front pole *)
  for j = 1 to rings - 1 do
    let phi = pi *. float_of_int j /. float_of_int rings in
    for i = 0 to seg - 1 do
      verts := pt (2. *. pi *. float_of_int i
                   /. float_of_int seg) phi :: !verts
    done
  done;
  verts := pt 0. pi :: !verts;            (* back pole *)
  let verts = Array.of_list (List.rev !verts) in
  let ring j i = base_i + 1 + (j - 1) * seg + (i mod seg) in
  let faces = ref [] in
  for i = 0 to seg - 1 do
    faces := [ base_i; ring 1 i; ring 1 (i + 1) ] :: !faces
  done;
  for j = 1 to rings - 2 do
    for i = 0 to seg - 1 do
      faces := [ ring j i; ring (j + 1) i;
                 ring (j + 1) (i + 1); ring j (i + 1) ]
               :: !faces
    done
  done;
  let back = base_i + Array.length verts - 1 in
  for i = 0 to seg - 1 do
    faces := [ back; ring (rings - 1) (i + 1);
               ring (rings - 1) i ] :: !faces
  done;
  (* iris cap: a flattened disc on the front pole, so gaze
     rotation is visible; pupil is the cap centre vertex
     raised slightly.  Cap radius 0.45 r (iris ~13 mm on a
     30 mm ball), sitting 0.002 dm proud of the sphere. *)
  let centre_out = to_out ~scale ~at centre_mh in
  let iris_base = base_i + Array.length verts in
  let iris_seg = 24 in
  let iris_r = 0.45 *. r in
  let iris_verts = ref
    [ to_out ~scale ~at
        (add centre_mh (v3 0. 0. (r +. 0.004))) ] in
  for i = 0 to iris_seg - 1 do
    let t = 2. *. pi *. float_of_int i /. float_of_int iris_seg in
    let lx = iris_r *. cos t and ly = iris_r *. sin t in
    let lz = sqrt (max 0. (r *. r -. iris_r *. iris_r)) +. 0.002 in
    iris_verts := to_out ~scale ~at
      (add centre_mh (v3 lx ly lz)) :: !iris_verts
  done;
  let iris_verts = Array.of_list (List.rev !iris_verts) in
  for i = 0 to iris_seg - 1 do
    faces := [ iris_base;
               iris_base + 1 + i;
               iris_base + 1 + ((i + 1) mod iris_seg) ] :: !faces
  done;
  let n_ball = Array.length verts in
  let verts = Array.append verts iris_verts in
  (* gaze skinning: ball+iris carry eye-bone weight 1,
     head weight 0, so the blend is the eye-bone
     rotation about the eye centre (see skin_blend).
     yaw degrees + = look to character's left (+x),
     pitch degrees + = look up.  Lids/lashes are a
     separate head-weighted piece and do not follow. *)
  let yaw = gaze_yaw *. pi /. 180.
  and pitch = gaze_pitch *. pi /. 180. in
  let verts =
    if yaw = 0. && pitch = 0. then verts
    else Array.map (fun v ->
      let eye_w = 1. in
      let d = sub v centre_out in
      let d = v3 d.x
                (d.y *. cos pitch +. d.z *. sin pitch)
                (-. d.y *. sin pitch +. d.z *. cos pitch) in
      let d = v3 (d.x *. cos yaw -. d.y *. sin yaw)
                 (d.x *. sin yaw +. d.y *. cos yaw) d.z in
      add (mul v (1. -. eye_w))
          (mul (add centre_out d) eye_w)) verts in
  (* spherical UV: u = azimuth/2pi, v = 1 - phi/pi
     (front pole v=1); iris cap gets disc UV so an
     iris texture maps as a disc, centre (0.5,0.5). *)
  let uv_of i =
    let li = i - base_i in
    if li = 0 then (0.5, 1.)
    else if li = n_ball - 1 then (0.5, 0.)
    else if li < n_ball then begin
      let j = (li - 1) / seg + 1 in
      let k = (li - 1) mod seg in
      (float_of_int k /. float_of_int seg,
       1. -. float_of_int j /. float_of_int rings)
    end else if li = n_ball then (0.5, 0.5)
    else begin
      let k = li - n_ball - 1 in
      let t = 2. *. pi *. float_of_int k
              /. float_of_int iris_seg in
      (0.5 +. 0.5 *. cos t, 0.5 +. 0.5 *. sin t)
    end in
  piece_of_uv_array verts !faces uv_of

(* Eyelids + lashes: head-weighted (gaze does not move
   them).  Lid shells are spherical bands hugging the
   eyeball (radius 1.03 r) over the upper/lower
   aperture; lash strands are tapered ribbons rooted
   on the upper lid margin, curling up/out.  UV: lid
   u along the arc, v across the band; lash u across,
   v along the strand.  [lash_length] 0..2 scales
   strand length (0 = no lashes).  [lid_close] 0..1
   is the blink articulation (see lid_travel). *)
let eyelids ~scale ~at ~centre_mh ~base_i ~lash_length
    ?(lid_close = 0.) () : piece =
  if not (lash_length >= 0. && lash_length <= 2.) then
    invalid_arg "Mpfb.face: lash_length outside 0..2";
  if not (lid_close >= 0. && lid_close <= 1.) then
    invalid_arg "Mpfb.face: lid_close outside 0..1";
  let r = eye_radius_dm in
  let centre = to_out ~scale ~at centre_mh in
  let verts = ref [] and faces = ref [] and uvs = ref []
  and next = ref base_i in
  (* direction in output axes: azimuth a around the
     front (-y) axis, polar phi from the front pole *)
  let dir a phi =
    v3 (sin phi *. cos a) (-. cos phi) (sin phi *. sin a) in
  (* blink articulation: lid margins slide over the
     eyeball sphere by rotation about the horizontal
     (x) axis through the eye centre.  Margin centres
     start at +-1.08 rad from the front axis; at
     lid_close=1 both reach -0.25 rad (closure line
     below centre, upper lid travelling 1.33 rad,
     lower 0.83), so the margins meet.  Travel is
     profiled by sin(pi*s) along the arc (corners stay
     anchored) and attenuates across the band (the
     back of the shell stays seated).  The eyeball is
     a separate piece and does not move. *)
  let rot_x ang v =
    let d = sub v centre in
    add centre (v3 d.x (d.y *. cos ang -. d.z *. sin ang)
                       (d.y *. sin ang +. d.z *. cos ang)) in
  let lid_travel upper s t =
    if lid_close <= 0. then 0.
    else
      let total = if upper then 1.33 else -0.83 in
      lid_close *. total
      *. (sin (pi *. s) ** 0.8)
      *. (1. -. 0.45 *. t) in
  let lid upper =
    let n_arc = 25 and n_band = 4 in
    let start = !next in
    for j = 0 to n_band - 1 do
      let t = float_of_int j /. float_of_int (n_band - 1) in
      (* margin phi ~62deg, band sweeps back over ball *)
      let phi = (1.08 +. 0.55 *. t) in
      for i = 0 to n_arc - 1 do
        let s = float_of_int i /. float_of_int (n_arc - 1) in
        let a =
          if upper then pi *. (0.08 +. 0.84 *. s)
          else pi *. (1.08 +. 0.84 *. s) in
        let rr = scale *. r *. (1.03 +. 0.05 *. t) in
        verts := rot_x (lid_travel upper s t)
                   (add centre (mul (dir a phi) rr)) :: !verts;
        incr next
      done
    done;
    let idx j i = start + j * n_arc + i in
    for j = 0 to n_band - 2 do
      for i = 0 to n_arc - 2 do
        let f = [ idx j i; idx j (i + 1);
                  idx (j + 1) (i + 1); idx (j + 1) i ] in
        let f = if upper then f else List.rev f in
        faces := f :: !faces;
        let u0 = float_of_int i /. float_of_int (n_arc - 1)
        and u1 = float_of_int (i + 1)
                 /. float_of_int (n_arc - 1)
        and v0 = float_of_int j /. float_of_int (n_band - 1)
        and v1 = float_of_int (j + 1)
                 /. float_of_int (n_band - 1) in
        uvs := [ (u0, v0); (u1, v0); (u1, v1); (u0, v1) ]
               :: !uvs
      done
    done in
  lid true; lid false;
  if lash_length > 0. then begin
    let n_lash = 21 and segs = 4 in
    for i = 0 to n_lash - 1 do
      let s = float_of_int i /. float_of_int (n_lash - 1) in
      let a = pi *. (0.14 +. 0.72 *. s) in
      let phi0 = 1.08 in
      let root = rot_x (lid_travel true s 0.)
          (add centre (mul (dir a phi0) (scale *. r *. 1.04))) in
      (* initial dir: forward + up, fanning with s;
         curl bends it up along the strand *)
      let d0 = norm (v3 (0.55 *. cos a) (-1.)
                        (0.45 +. 0.35 *. sin a)) in
      (* lash direction rotates with the upper margin *)
      let d0 =
        let ang = lid_travel true s 0. in
        if ang = 0. then d0
        else norm (v3 d0.x (d0.y *. cos ang -. d0.z *. sin ang)
                           (d0.y *. sin ang +. d0.z *. cos ang)) in
      let llen = scale *. r *. 0.55 *. lash_length
                 *. (0.65 +. 0.35 *. sin (pi *. s)) in
      let start = !next in
      let p = ref root and d = ref d0 in
      let pts = ref [ root ] in
      for k = 1 to segs do
        let t = float_of_int k /. float_of_int segs in
        d := norm (add !d (v3 0. 0. (0.9 *. t
                                      *. llen /. float_of_int segs
                                      /. (scale *. r))));
        p := add !p (mul !d (llen /. float_of_int segs));
        pts := !p :: !pts
      done;
      let pts = Array.of_list (List.rev !pts) in
      Array.iteri (fun k p ->
        let t = float_of_int k /. float_of_int segs in
        let tangent = norm (sub pts.(min segs (k + 1))
                                pts.(max 0 (k - 1))) in
        let side = norm (cross tangent (v3 0. (-1.) 0.)) in
        let side = if len side < 0.1 then v3 1. 0. 0.
                   else side in
        let hw = scale *. r *. 0.030 *. (1. -. 0.85 *. t) in
        verts := add p (mul side hw) :: !verts;
        verts := sub p (mul side hw) :: !verts;
        next := !next + 2) pts;
      for k = 0 to segs - 1 do
        let aa = start + 2 * k in
        let v0 = float_of_int k /. float_of_int segs
        and v1 = float_of_int (k + 1) /. float_of_int segs in
        faces := [ aa; aa + 2; aa + 3; aa + 1 ] :: !faces;
        uvs := [ (0., v0); (0., v1); (1., v1); (1., v0) ]
               :: !uvs;
        faces := [ aa + 1; aa + 3; aa + 2; aa ] :: !faces;
        uvs := [ (1., v0); (1., v1); (0., v1); (0., v0) ]
               :: !uvs
      done
    done
  end;
  { pv = Array.of_list (List.rev !verts);
    pf = !faces; puv = !uvs }

(* ---- brows ----
   Constraint values (docs/head-constraints.md): length
   0.311 W, interbrow 0.124 W, centreline 0.117 W above
   the pupil.  The strip is laid over the morphed skin:
   each station keeps its designed (x, z) -- so length
   and height hold exactly in projection -- and takes
   its depth + normal from a distance-weighted average
   of nearby front skin vertices, i.e. it follows the
   brow-ridge curvature instead of floating flat. *)

(* vertex normals of the morphed skin, output axes *)
let skin_normals verts faces =
  let n = Array.make (Array.length verts) zero in
  List.iter (fun f ->
    match f with
    | a :: b :: c :: _ ->
        let fn = cross (sub verts.(b) verts.(a))
                       (sub verts.(c) verts.(a)) in
        List.iter (fun i -> n.(i) <- add n.(i) fn) f
    | _ -> ()) faces;
  Array.map norm n

(* head width W in output units: temple band above the
   eye line (ears/shoulders excluded), as measured. *)
let head_width ~scale ~at verts =
  let xmax = ref 0. in
  Array.iter (fun v ->
    let dz = (v.z -. at.z) /. scale in  (* dm rel centre *)
    if dz > 0.08 && dz < 0.58 then
      xmax := max !xmax (abs_float (v.x -. at.x))) verts;
  2. *. !xmax

let brow_strands ~scale ~at ~verts ~faces ~normals ~w ~side
    ~brow_width ~base_i : piece =
  if not (brow_width >= 0.3 && brow_width <= 2.5) then
    invalid_arg "Mpfb.face: brow_width outside 0.3..2.5";
  let pupil_z = at.z +. scale *. (7.2841 -. centre_y) in
  let len = 0.311 *. w and inner = 0.062 *. w in
  let stations = 17 in
  let centre t =
    let x = at.x +. side *. (inner +. t *. len) in
    (* gentle arch, tail dropping past the outer third;
       offset is 0 at the pupil x (t ~ 0.46), so the
       centreline sits exactly 0.117 W above the pupil
       there, ~2.8 mm lower at the inner end and
       ~3.3 mm lower at the tail *)
    let z = pupil_z +. 0.117 *. w
            +. w *. (-0.015 *. (1. -. t) ** 2.
                     +. 0.010 *. sin (pi *. t ** 1.3)
                     -. 0.018 *. t ** 4. -. 0.0039) in
    (x, z) in
  (* Skin surface point + normal under (x, z), by ray
     cast along y against the morphed skin: the brow
     ridge vertices are sparse and the socket interior
     sits right below, so nearest-vertex depth jumps
     between exterior and interior surface.  Frontmost
     front-facing hit wins. *)
  let surface x z =
    let best_y = ref infinity and best_n = ref zero in
    List.iter (fun f ->
      match f with
      | a :: b :: c :: d :: _ ->
          List.iter (fun (i, j, k) ->
            let va = verts.(i) and vb = verts.(j)
            and vc = verts.(k) in
            let den = (vb.z -. vc.z) *. (va.x -. vc.x)
                      +. (vc.x -. vb.x) *. (va.z -. vc.z) in
            if abs_float den > 1e-12 then begin
              let l1 = ((vb.z -. vc.z) *. (x -. vc.x)
                        +. (vc.x -. vb.x) *. (z -. vc.z)) /. den in
              let l2 = ((vc.z -. va.z) *. (x -. vc.x)
                        +. (va.x -. vc.x) *. (z -. vc.z)) /. den in
              let l3 = 1. -. l1 -. l2 in
              if l1 >= -1e-9 && l2 >= -1e-9 && l3 >= -1e-9 then begin
                let y = l1 *. va.y +. l2 *. vb.y +. l3 *. vc.y in
                let fn = norm (cross (sub vb va) (sub vc va)) in
                if y < at.y -. scale *. 0.3 && fn.y < 0.
                   && y < !best_y then begin
                  best_y := y;
                  best_n := norm
                    (add (add (mul normals.(i) l1)
                              (mul normals.(j) l2))
                         (mul normals.(k) l3))
                end
              end
            end) [ (a, b, c); (a, c, d) ]
      | _ -> ()) faces;
    if !best_y = infinity then begin
      (* morphs that translate the whole head (height /
         proportions macro) can move the brow ridge off the
         designed station: fall back to the nearest front
         skin vertex instead of failing the build *)
      let best_d = ref infinity in
      Array.iteri (fun i v ->
        if v.y < at.y -. scale *. 0.3 then begin
          let d = (v.x -. x) ** 2. +. (v.z -. z) ** 2. in
          if d < !best_d then begin
            best_d := d; best_y := v.y; best_n := normals.(i)
          end
        end) verts;
      if !best_y = infinity then
        invalid_arg "Mpfb.face: brow station off the skin"
    end;
    (v3 x !best_y z, !best_n) in
  let pts =
    Array.init stations (fun j ->
      let t = float_of_int j /. float_of_int (stations - 1) in
      let (x, z) = centre t in
      let (sp, sn) = surface x z in
      (* keep designed x/z, depth from the skin *)
      let c = add (v3 x sp.y z) (mul sn (0.004 *. w)) in
      (t, c, sn)) in
  (* smooth station depth (nearest-vertex jitter) *)
  let pts = Array.mapi (fun j (t, c, sn) ->
    let (_, c0, _) = pts.(max 0 (j - 1)) in
    let (_, c1, _) = pts.(min (stations - 1) (j + 1)) in
    (t, { c with y = (c0.y +. 2. *. c.y +. c1.y) /. 4. }, sn))
    pts in
  (* strand ribbons on the brow direction field (same
     construction as hair): roots spread across the brow
     band, direction along the brow tangent sweeping
     outward/up at the head and flattening to the tail,
     slight gravity droop, tapered tips.  UV: u across
     the ribbon, v along the strand.  [brow_width]
     scales band spread and ribbon width. *)
  let across_of j =
    let (t, _, sn) = pts.(j) in
    let (_, c0, _) = pts.(max 0 (j - 1)) in
    let (_, c1, _) = pts.(min (stations - 1) (j + 1)) in
    let tangent = norm (sub c1 c0) in
    (t, tangent, norm (cross sn tangent), sn) in
  let interp t =
    let x = t *. float_of_int (stations - 1) in
    let j = min (stations - 2) (int_of_float x) in
    let f = x -. float_of_int j in
    let (_, c0, _) = pts.(j) and (_, c1, _) = pts.(j + 1) in
    let (_, tan0, acc0, sn0) = across_of j in
    let (_, tan1, acc1, sn1) = across_of (j + 1) in
    let mix a b = add (mul a (1. -. f)) (mul b f) in
    (mix c0 c1, norm (mix tan0 tan1),
     norm (mix acc0 acc1), norm (mix sn0 sn1)) in
  let verts_out = ref [] and faces_out = ref []
  and uvs_out = ref [] and next = ref base_i in
  let n_roots = 42 and segs = 5 in
  for i = 0 to n_roots - 1 do
    let t = float_of_int i /. float_of_int (n_roots - 1) in
    let (c, tangent, across, sn) = interp t in
    (* deterministic spread across the band *)
    let spread = (float_of_int ((i * 37) mod 11) /. 10. -. 0.5) in
    let band = 0.020 *. w *. brow_width
               *. (0.35 +. 0.65 *. sin (pi *. (0.15 +. 0.7 *. t))) in
    let root = add c (add (mul across (spread *. 2. *. band))
                          (mul sn (0.004 *. w))) in
    (* flow: head strands sweep up/out, tail flat;
       slight lift off the skin then droop *)
    let up = mul across (0.55 *. (1. -. t)) in
    let dir0 = norm (add tangent
                       (add up (mul sn 0.30))) in
    let slen = 0.055 *. w *. (0.7 +. 0.3 *. sin (pi *. t)) in
    let start = !next in
    let p = ref root and d = ref dir0 in
    let pts_s = ref [ root ] in
    for k = 1 to segs do
      let tt = float_of_int k /. float_of_int segs in
      d := norm (add !d (v3 0. 0. (-0.35 *. tt
                                    *. slen /. float_of_int segs
                                    /. (0.05 *. w))));
      p := add !p (mul !d (slen /. float_of_int segs));
      pts_s := !p :: !pts_s
    done;
    let pts_s = Array.of_list (List.rev !pts_s) in
    Array.iteri (fun k p ->
      let tt = float_of_int k /. float_of_int segs in
      let tangent = norm (sub pts_s.(min segs (k + 1))
                              pts_s.(max 0 (k - 1))) in
      let side_v = norm (cross tangent sn) in
      let side_v = if Math.len side_v < 0.1 then across else side_v in
      let hw = 0.0035 *. w *. brow_width *. (1. -. 0.85 *. tt) in
      verts_out := add p (mul side_v hw) :: !verts_out;
      verts_out := sub p (mul side_v hw) :: !verts_out;
      next := !next + 2) pts_s;
    for k = 0 to segs - 1 do
      let a = start + 2 * k in
      let v0 = float_of_int k /. float_of_int segs
      and v1 = float_of_int (k + 1) /. float_of_int segs in
      faces_out := [ a; a + 2; a + 3; a + 1 ] :: !faces_out;
      uvs_out := [ (0., v0); (0., v1); (1., v1); (1., v0) ]
                 :: !uvs_out;
      faces_out := [ a + 1; a + 3; a + 2; a ] :: !faces_out;
      uvs_out := [ (1., v0); (1., v1); (0., v1); (0., v0) ]
                 :: !uvs_out
    done
  done;
  { pv = Array.of_list (List.rev !verts_out);
    pf = !faces_out; puv = !uvs_out }

(* ---- hair: strand ribbons on a direction field ----
   Our own parametric model (no external hair data):
   roots sit on a scalp ellipsoid above the hairline;
   each strand is a tapered ribbon integrated through a
   direction field that starts along the scalp surface
   (front roots sweep back over the crown, side/back
   roots head down) and bends under gravity as it
   lengthens, so long hair hangs instead of sticking
   out as a shell/board.  [hairline] -1..1 raises (+)
   or lowers (-) the front hairline; styles: "cap",
   "short", "long" shoulder length all round,
   "ponytail" gathered at the back into segmented
   bent strands.  Groom parameters, uniform across
   styles: [density] 0.25..3 root density, [noise]
   0..1 deterministic direction-field perturbation
   (length/dir/tip wander, hash-seeded, reproducible),
   [subdiv] 1..3 ribbon segment subdivision. *)
let hair_styles = [ "none"; "cap"; "short"; "ponytail"; "long" ]

let hair_strands ~at ~w ~style ~hairline ~base_i
    ?(density = 1.) ?(noise = 0.3) ?(subdiv = 2) () : piece =
  if not (hairline >= -1. && hairline <= 1.) then
    invalid_arg "Mpfb.face: hairline outside -1..1";
  if not (density >= 0.25 && density <= 3.) then
    invalid_arg "Mpfb.face: hair_density outside 0.25..3";
  if not (noise >= 0. && noise <= 1.) then
    invalid_arg "Mpfb.face: hair_noise outside 0..1";
  if not (subdiv >= 1 && subdiv <= 3) then
    invalid_arg "Mpfb.face: hair_subdiv outside 1..3";
  (* deterministic groom hash in -1..1 (no RNG state:
     same character record, same hair, byte for byte) *)
  let hash i j k =
    let x = sin (float_of_int (i * 127 + j * 311 + k * 74)
                 *. 12.9898) *. 43758.5453 in
    2. *. (x -. floor x) -. 1. in
  let pupil_z = at.z +. 0.0014 in
  let centre = v3 at.x (at.y +. 0.06 *. w) (pupil_z +. 0.30 *. w) in
  let rad = v3 (0.565 *. w) (0.645 *. w) (0.605 *. w) in
  let length_of theta phi =
    match style with
    | "cap" -> 0.34 *. w
    | "short" ->
        (0.20 +. 0.08 *. (0.5 -. 0.5 *. cos theta)) *. w
        *. (0.8 +. 0.2 *. sin phi)
    | "long" ->
        (* longer at back/sides, shorter fringe at front *)
        (0.55 +. 0.75 *. (0.5 -. 0.5 *. cos theta)) *. w
        *. (0.7 +. 0.3 *. sin phi)
    | _ -> 0.30 *. w (* ponytail scalp part *) in
  let verts = ref [] and faces = ref [] and uvs = ref []
  and next = ref base_i in
  (* one ribbon: [root] on scalp, initial direction [dir0]
     (unit), integrated with gravity bend; [width] root
     half-width, tapering to a point *)
  let strand root dir0 slen width segs seed =
    let pts = ref [ root ] in
    let p = ref root and d = ref dir0 in
    let step = slen /. float_of_int segs in
    for k = 1 to segs do
      let t = float_of_int k /. float_of_int segs in
      (* gravity droop grows quadratically along strand *)
      let g = v3 0. 0. (-1.) in
      d := norm (add !d (mul g (2.4 *. t *. step /. (0.30 *. w))));
      (* groom noise: per-strand direction-field
         perturbation, growing along the strand so roots
         stay planted and tips wander (clumping/flyaway) *)
      if noise > 0. then begin
        let (h1, h2, h3) = seed in
        d := norm (add !d (mul (v3 h1 (0.6 *. h2) h3)
                             (noise *. 0.55 *. t
                              *. step /. (0.30 *. w))))
      end;
      (* keep off the scalp: push out along radial dir
         while still near the ellipsoid *)
      let radial = norm (v3 (( !p.x -. centre.x) /. rad.x)
                            (( !p.y -. centre.y) /. rad.y)
                            (( !p.z -. centre.z) /. rad.z)) in
      let ell = (( !p.x -. centre.x) /. rad.x) ** 2.
              +. (( !p.y -. centre.y) /. rad.y) ** 2.
              +. (( !p.z -. centre.z) /. rad.z) ** 2. in
      let push = if ell < 1.10 then 0.35 *. (1.10 -. ell) else 0. in
      p := add !p (add (mul !d step) (mul radial (push *. step)));
      pts := !p :: !pts
    done;
    let pts = Array.of_list (List.rev !pts) in
    let start = !next in
    Array.iteri (fun k p ->
      let t = float_of_int k /. float_of_int segs in
      let tangent =
        norm (sub pts.(min segs (k + 1)) pts.(max 0 (k - 1))) in
      (* ribbon side: horizontal-ish, perpendicular *)
      let side = norm (cross tangent (v3 0. 0. 1.)) in
      let side =
        if len side < 0.1 then v3 1. 0. 0. else side in
      let hw = width *. (1. -. 0.85 *. t) in
      verts := add p (mul side hw) :: !verts;
      verts := sub p (mul side hw) :: !verts;
      next := !next + 2) pts;
    (* strand UV: u across the ribbon, v along it *)
    for k = 0 to segs - 1 do
      let a = start + 2 * k in
      let v0 = float_of_int k /. float_of_int segs
      and v1 = float_of_int (k + 1) /. float_of_int segs in
      faces := [ a; a + 2; a + 3; a + 1 ] :: !faces;
      uvs := [ (0., v0); (0., v1); (1., v1); (1., v0) ] :: !uvs;
      faces := [ a + 1; a + 3; a + 2; a ] :: !faces;
      uvs := [ (1., v0); (1., v1); (0., v1); (0., v0) ] :: !uvs
    done in
  (* scalp roots: azimuth x polar grid above hairline.
     theta 0 = front, pi = back; phi 0 = crown. *)
  let n_theta = max 8 (int_of_float
                    (44. *. sqrt density +. 0.5))
  and n_phi = max 3 (int_of_float (9. *. sqrt density +. 0.5)) in
  for i = 0 to n_theta - 1 do
    let theta = 2. *. pi *. float_of_int i
                /. float_of_int n_theta in
    let front = max 0. (cos theta) in
    (* hairline: front phi limit shrinks as hairline
       rises; sides/back keep full coverage *)
    let phi_max = 2.00 -. (0.95 +. 0.35 *. hairline)
                          *. front ** 1.5 in
    for j = 0 to n_phi - 1 do
      let phi = 0.12 +. (phi_max -. 0.12)
                *. float_of_int j /. float_of_int (n_phi - 1) in
      let sp = sin phi in
      let root = v3 (centre.x +. rad.x *. sp *. sin theta)
                    (centre.y -. rad.y *. sp *. cos theta)
                    (centre.z +. rad.z *. cos phi) in
      let normal = norm (v3 (sp *. sin theta /. rad.x)
                            (-. sp *. cos theta /. rad.y)
                            (cos phi /. rad.z)) in
      (* surface flow: away from crown toward back/down;
         front roots sweep back (+y), others follow the
         meridian down *)
      let meridian = norm (v3 (cos phi *. sin theta)
                              (-. cos phi *. cos theta)
                              (-. sp)) in
      let back = v3 0. 1. 0. in
      let flow = norm (add (mul meridian (1. -. 0.75 *. front))
                           (mul back (0.85 *. front))) in
      (* initial dir: mostly flow, slightly off scalp *)
      let dir0 = norm (add flow (mul normal 0.25)) in
      let len = length_of theta phi
                *. (1. +. noise *. 0.30 *. hash i j 1) in
      let dir0 =
        if noise <= 0. then dir0
        else norm (add dir0
                     (mul (v3 (hash i j 2) (hash i j 3)
                              (hash i j 4))
                          (noise *. 0.22))) in
      strand root dir0 len (0.016 *. w) (6 * subdiv)
        (hash i j 5, hash i j 6, hash i j 7)
    done
  done;
  if style = "ponytail" then begin
    (* gathered bundle: strands start at the tie point
       and bend down the back in segments (gravity field
       in [strand] gives the segmented curve) *)
    let tie = v3 at.x (at.y +. 0.60 *. w) (pupil_z +. 0.38 *. w) in
    let n = max 6 (int_of_float (26. *. density +. 0.5)) in
    for i = 0 to n - 1 do
      let a = 2. *. pi *. float_of_int i /. float_of_int n in
      let r0 = 0.055 *. w in
      let root = v3 (tie.x +. r0 *. cos a)
                    (tie.y +. 0.4 *. r0 *. sin a)
                    (tie.z +. r0 *. sin a) in
      let dir0 = norm (v3 (0.35 *. cos a) 0.85
                          (0.25 +. 0.35 *. sin a)) in
      let dir0 =
        if noise <= 0. then dir0
        else norm (add dir0
                     (mul (v3 (hash i 0 2) (hash i 0 3)
                              (hash i 0 4))
                          (noise *. 0.18))) in
      strand root dir0
        (2.30 *. w *. (1. +. noise *. 0.18 *. hash i 0 1))
        (0.020 *. w) (12 * subdiv)
        (hash i 0 5, hash i 0 6, hash i 0 7)
    done
  end;
  { pv = Array.of_list (List.rev !verts);
    pf = !faces; puv = !uvs }


(* ---- mouth interior assembly (independent pieces) ----
   Teeth/tongue are the real CC0 helper meshes (below);
   cavity is a parametric oral-cavity surface (palate,
   cheek walls, throat) anchored at the measured mouth
   (centre 0.39 W below the pupil line,
   docs/head-constraints.md). *)

(* Oral cavity: cross-section rings from the lip opening
   back to the throat.  Each ring is an ellipse squashed
   at the top (palate vault) and flattened at the floor;
   the back rings narrow into the throat.  Winding faces
   inward (visible through the open mouth, not a solid
   blob).  The floor half follows the jaw rotation with
   weight by lowerness, so mouth_open opens the cavity
   with the lower teeth instead of clipping them.
   UV: u around the ring, v front->throat. *)
let oral_cavity ~at ~w ~jaw ~base_i : piece =
  let pupil_z = at.z +. 0.0014 in
  let mouth_z = pupil_z -. 0.39 *. w in
  let pivot = v3 at.x (at.y -. 0.10 *. w)
                (pupil_z -. 0.42 *. w) in
  let ang = jaw *. 0.45 in
  (* (depth y offset in W, half-width, half-height,
      centre z offset in W) front -> throat *)
  let rings =
    [ (-0.86, 0.155, 0.075, 0.00);
      (-0.78, 0.175, 0.095, 0.01);
      (-0.66, 0.185, 0.110, 0.02);
      (-0.54, 0.175, 0.120, 0.03);
      (-0.44, 0.150, 0.125, 0.04);
      (-0.36, 0.115, 0.115, 0.05);
      (-0.30, 0.075, 0.095, 0.06);
      (-0.27, 0.030, 0.060, 0.07) ] in
  let seg = 28 in
  let verts = ref [] and faces = ref [] and uvs = ref []
  and next = ref base_i in
  List.iteri (fun ri (dy, rx, rz, dz) ->
    let v_coord =
      float_of_int ri /. float_of_int (List.length rings - 1) in
    for i = 0 to seg - 1 do
      let t = 2. *. pi *. float_of_int i /. float_of_int seg in
      let cx = cos t and sz = sin t in
      (* palate vault: top rises extra; floor flattens *)
      let zoff =
        if sz > 0. then rz *. sz +. 0.035 *. w *. sz *. sz
        else rz *. sz *. 0.82 in
      let p0 = v3 (at.x +. rx *. w *. cx)
                  (at.y +. dy *. w)
                  (mouth_z +. dz *. w +. zoff) in
      (* jaw follow: floor (sz<0) rotates with the jaw,
         palate stays; weight fades at the sides *)
      let wt = if sz < 0. then -. sz else 0. in
      let p =
        if jaw <= 0. || wt <= 0. then p0
        else begin
          let d = sub p0 pivot in
          let rot = add pivot
              (v3 d.x (d.y *. cos ang -. d.z *. sin ang)
                      (d.y *. sin ang +. d.z *. cos ang)) in
          add (mul p0 (1. -. wt)) (mul rot wt)
        end in
      verts := p :: !verts; incr next;
      ignore v_coord
    done) rings;
  let idx ri i = base_i + ri * seg + (i mod seg) in
  for ri = 0 to List.length rings - 2 do
    let v0 = float_of_int ri
             /. float_of_int (List.length rings - 1)
    and v1 = float_of_int (ri + 1)
             /. float_of_int (List.length rings - 1) in
    for i = 0 to seg - 1 do
      (* inward winding *)
      faces := [ idx ri i; idx (ri + 1) i;
                 idx (ri + 1) (i + 1); idx ri (i + 1) ]
               :: !faces;
      let u0 = float_of_int i /. float_of_int seg
      and u1 = float_of_int (i + 1) /. float_of_int seg in
      uvs := [ (u0, v0); (u0, v1); (u1, v1); (u1, v0) ]
             :: !uvs
    done
  done;
  { pv = Array.of_list (List.rev !verts);
    pf = !faces; puv = !uvs }

(* Real CC0 helper geometry (Mpfb_aux_data): upper
   teeth, lower teeth and tongue from the base mesh,
   carried by the same morph offsets as the skin (their
   orig indices address the full base mesh).  Lower
   teeth + tongue rotate with the jaw about the ear
   axis, so mouth_open separates upper/lower arcs
   rigidly.  The packed helper data carries no UV, so
   UV is anatomical-parametric (arch arc length for
   teeth, longitudinal/across for tongue; see uv_of). *)
let helper_piece ~scale ~at ~offsets ~jaw ~w ~which ~base_i
    : piece =
  let (orig, verts_mh, faces) =
    (Lazy.force aux).helpers.(which) in
  let pupil_z = at.z +. 0.0014 in
  let pivot = v3 at.x (at.y -. 0.10 *. w)
                (pupil_z -. 0.42 *. w) in
  let ang = jaw *. 0.45 in
  let verts = Array.mapi (fun i v ->
    let p = to_out ~scale ~at (add v (offsets orig.(i))) in
    if which = 0 || jaw <= 0. then p
    else begin
      let d = sub p pivot in
      add pivot (v3 d.x
                    (d.y *. cos ang -. d.z *. sin ang)
                    (d.y *. sin ang +. d.z *. cos ang))
    end) verts_mh in
  let (xmin, xmax, ymin, ymax, zmin, zmax) =
    Array.fold_left (fun (a, b, c, d, e, f) v ->
      (min a v.x, max b v.x, min c v.y, max d v.y,
       min e v.z, max f v.z))
      (infinity, neg_infinity, infinity, neg_infinity,
       infinity, neg_infinity)
      verts_mh in
  (* UV by anatomy, not bbox (packed helper has no
     upstream vt): teeth u = dental-arch arc length --
     polar angle about the arch centre (0, zmin) in
     the x/z plane, so front teeth and molars at the
     same x land at different u and u runs evenly
     around the U; v = crown height (y).  Tongue
     u = across, normalised by the width profile at
     that depth (narrow tip/root, wide body), v =
     longitudinal tip->root arc (z with the dorsal
     rise folded in). *)
  let uv_of i =
    let li = i - base_i in
    let v = verts_mh.(li) in
    let clamp01 x = max 0. (min 1. x) in
    if which = 2 then begin
      let depth = clamp01 ((v.z -. zmin)
                           /. max 1e-9 (zmax -. zmin)) in
      let halfw = max 1e-9 ((xmax -. xmin) /. 2.
                    *. sqrt (max 0.05
                               (1. -. 0.55
                                      *. (2. *. depth -. 1.)
                                         ** 2.))) in
      (clamp01 (0.5 +. v.x /. (2. *. halfw)),
       clamp01 (depth *. 0.85
                +. 0.15 *. (v.y -. ymin)
                   /. max 1e-9 (ymax -. ymin)))
    end else begin
      let phi = atan2 v.x (v.z -. zmin +. 0.02) in
      (clamp01 ((phi +. pi /. 2.) /. pi),
       clamp01 ((v.y -. ymin) /. max 1e-9 (ymax -. ymin)))
    end in
  piece_of_uv_array verts
    (List.map (List.map (fun i -> base_i + i)) faces) uv_of

let mouth_pieces ~scale ~at ~w ~offsets ~teeth ~tongue
    ~cavity ~mouth_open ~base_i : piece =
  let pieces = ref [] and next = ref base_i in
  let add piece =
    pieces := piece :: !pieces;
    next := !next + Array.length piece.pv in
  if cavity then
    add (oral_cavity ~at ~w ~jaw:mouth_open ~base_i:!next);
  if teeth then begin
    add (helper_piece ~scale ~at ~offsets ~jaw:mouth_open
           ~w ~which:0 ~base_i:!next);
    add (helper_piece ~scale ~at ~offsets ~jaw:mouth_open
           ~w ~which:1 ~base_i:!next)
  end;
  if tongue then
    add (helper_piece ~scale ~at ~offsets ~jaw:mouth_open
           ~w ~which:2 ~base_i:!next);
  let pieces = List.rev !pieces in
  { pv = Array.concat (List.map (fun q -> q.pv) pieces);
    pf = List.concat (List.map (fun q -> q.pf) pieces);
    puv = List.concat (List.map (fun q -> q.puv) pieces) }

(* ---- rig: head bones + skin weights ----
   Bones: neck -> head, jaw, eye_l, eye_r.  Skin
   weights are the real CC0 standard-rig weights;
   assembly vertices get anatomical zone weights.
   Always normalised to sum 1.  Export JSON (mpfb_rig). *)
type bone = { bname : string; parent : string option;
              head_pos : v3; tail_pos : v3 }

let rig_bones ~at ~w =
  let pupil_z = at.z +. 0.0014 in
  [ { bname = "neck"; parent = None;
      head_pos = v3 at.x (at.y +. 0.10 *. w) (pupil_z -. 1.15 *. w);
      tail_pos = v3 at.x (at.y +. 0.10 *. w) (pupil_z -. 0.80 *. w) };
    { bname = "head"; parent = Some "neck";
      head_pos = v3 at.x (at.y +. 0.10 *. w) (pupil_z -. 0.80 *. w);
      tail_pos = v3 at.x (at.y +. 0.05 *. w) (pupil_z +. 0.75 *. w) };
    { bname = "jaw"; parent = Some "head";
      head_pos = v3 at.x (at.y -. 0.10 *. w) (pupil_z -. 0.42 *. w);
      tail_pos = v3 at.x (at.y -. 0.85 *. w) (pupil_z -. 0.52 *. w) };
    { bname = "eye_l"; parent = Some "head";
      head_pos = v3 (at.x -. 0.205 *. w) (at.y -. 0.83 *. w) pupil_z;
      tail_pos = v3 (at.x -. 0.205 *. w) (at.y -. 1.00 *. w) pupil_z };
    { bname = "eye_r"; parent = Some "head";
      head_pos = v3 (at.x +. 0.205 *. w) (at.y -. 0.83 *. w) pupil_z;
      tail_pos = v3 (at.x +. 0.205 *. w) (at.y -. 1.00 *. w) pupil_z } ]

let smoothstep a b x =
  let t = max 0. (min 1. ((x -. a) /. (b -. a))) in
  t *. t *. (3. -. 2. *. t)

(* Skin weights: the real CC0 standard-rig weights
   (Mpfb_aux_data), mapped head/jaw/eye_l/eye_r/neck
   and renormalised per vertex.  Anatomical by
   construction: jaw entries exist only on lower-face
   vertices, eye entries only in the sockets, neck
   only low -- no analytic falloff on the skin. *)
let rig_bone_names = [ "head"; "jaw"; "eye_l"; "eye_r"; "neck" ]

let skin_rig_weights : (string * float) list array lazy_t =
  lazy (
    let acc = Array.make nv [] in
    Array.iteri (fun bi entries ->
      let name = List.nth rig_bone_names bi in
      List.iter (fun (i, w) ->
        if i < nv && w > 0. then
          acc.(i) <- (name, w) :: acc.(i)) entries)
      (Lazy.force aux).weights;
    Array.map (fun ws ->
      let total = List.fold_left (fun a (_, x) -> a +. x) 0. ws in
      if total <= 0. then [ ("head", 1.) ]
      else List.map (fun (n, x) -> (n, x /. total)) ws) acc)

let rig_weights_index i =
  if i < 0 || i >= nv then
    invalid_arg "Mpfb.rig_weights_index: skin index out of range";
  (Lazy.force skin_rig_weights).(i)

(* Assembly vertices (eyes/brows/hair/mouth pieces) have
   no upstream weights: anatomical zone assignment with
   hard boundaries -- jaw only below the mouth line in
   front, eyes only inside the socket spheres, neck
   only below the jaw band, head elsewhere. *)
let rig_weights ~at ~w v =
  let pupil_z = at.z +. 0.0014 in
  let mouth_z = pupil_z -. 0.39 *. w in
  let eye_d side =
    len (sub v (v3 (at.x +. side *. 0.205 *. w)
                   (at.y -. 0.83 *. w) pupil_z)) in
  if eye_d (-1.) < 0.14 *. w then [ ("eye_l", 1.) ]
  else if eye_d 1. < 0.14 *. w then [ ("eye_r", 1.) ]
  else if v.z < mouth_z -. 0.05 *. w && v.y < at.y -. 0.25 *. w
          && v.z > pupil_z -. 0.85 *. w
  then [ ("jaw", 0.85); ("head", 0.15) ]
  else if v.z < pupil_z -. 0.80 *. w then
    let t = smoothstep (pupil_z -. 1.05 *. w)
              (pupil_z -. 0.80 *. w) v.z in
    [ ("neck", 1. -. t); ("head", t) ]
  else [ ("head", 1.) ]

(* ---- rig skinning: jaw / gaze by bone weights ----
   Linear-blend skinning with the real CC0 weights:
   v' = sum_b w_b * T_b(v), head bone = identity, jaw
   bone = rotation about the ear axis.  A vertex with
   jaw weight 0 is bit-identical after skinning.
   [jaw_skin_analytic] is the previous height/frontness
   falloff, kept only as the differential reference. *)
let jaw_pivot ~at ~w =
  let pupil_z = at.z +. 0.0014 in
  v3 at.x (at.y -. 0.10 *. w) (pupil_z -. 0.42 *. w)

let rot_jaw ~pivot ~ang v =
  let d = sub v pivot in
  add pivot (v3 d.x (d.y *. cos ang -. d.z *. sin ang)
                    (d.y *. sin ang +. d.z *. cos ang))

let jaw_skin_rig ~at ~w ~jaw skin =
  if jaw <= 0. then skin
  else begin
    let pivot = jaw_pivot ~at ~w in
    let ang = jaw *. 0.45 in
    Array.mapi (fun i v ->
      let wj =
        if i < nv then
          (match List.assoc_opt "jaw" (rig_weights_index i) with
           | Some x -> x | None -> 0.)
        else 0. in
      if wj <= 0. then v
      else add (mul v (1. -. wj))
               (mul (rot_jaw ~pivot ~ang v) wj)) skin
  end

let jaw_skin_analytic ~at ~w ~jaw skin =
  if jaw <= 0. then skin
  else begin
    let pupil_z = at.z +. 0.0014 in
    let mouth_z = pupil_z -. 0.39 *. w in
    let pivot = jaw_pivot ~at ~w in
    let ang = jaw *. 0.45 in
    Array.map (fun v ->
      let zw = smoothstep (mouth_z +. 0.06 *. w)
                 (mouth_z -. 0.18 *. w) v.z in
      let fw = smoothstep (at.y +. 0.05 *. w)
                 (at.y -. 0.55 *. w) v.y in
      let wt = zw *. fw in
      if wt <= 0. then v
      else add (mul v (1. -. wt))
               (mul (rot_jaw ~pivot ~ang v) wt)) skin
  end

(* ---- pose library: whole-head rotations about the
   neck pivot (skin + assemblies move together). ---- *)
let pose_names =
  [ "neutral"; "nod"; "look_up"; "look_down";
    "turn_left"; "turn_right"; "tilt_left"; "tilt_right";
    "jaw_open"; "look_left"; "look_right"; "blink" ]

(* (pitch about x, yaw about z, roll about y) radians *)
let pose_angles = function
  | "neutral" -> (0., 0., 0.)
  | "nod" | "look_down" -> (0.28, 0., 0.)
  | "look_up" -> (-0.24, 0., 0.)
  | "turn_left" -> (0., 0.45, 0.)
  | "turn_right" -> (0., -0.45, 0.)
  | "tilt_left" -> (0., 0., 0.22)
  | "tilt_right" -> (0., 0., -0.22)
  | "jaw_open" | "look_left" | "look_right" | "blink" ->
      (0., 0., 0.)
  | other ->
      invalid_arg ("Mpfb.face: unknown pose " ^ other
                   ^ " (want " ^ String.concat ", " pose_names ^ ")")

let apply_pose ~at ~w ~pose (m : Mesh.mesh) : Mesh.mesh =
  let (pitch, yaw, roll) = pose_angles pose in
  if pitch = 0. && yaw = 0. && roll = 0. then m
  else begin
    let pupil_z = at.z +. 0.0014 in
    let pivot = v3 at.x (at.y +. 0.10 *. w)
                  (pupil_z -. 0.80 *. w) in
    let rot v =
      let d = sub v pivot in
      (* roll about y (front axis), pitch about x, yaw z *)
      let d = v3 (d.x *. cos roll +. d.z *. sin roll) d.y
                 (-. d.x *. sin roll +. d.z *. cos roll) in
      let d = v3 d.x (d.y *. cos pitch -. d.z *. sin pitch)
                 (d.y *. sin pitch +. d.z *. cos pitch) in
      let d = v3 (d.x *. cos yaw -. d.y *. sin yaw)
                 (d.x *. sin yaw +. d.y *. cos yaw) d.z in
      add pivot d in
    { m with Mesh.verts = Array.map rot m.Mesh.verts }
  end

let face_with_uv ?(scale = 0.1) ?(at = zero) ?(weights = [])
    ?preset ?(eyes = false) ?(brows = false) ?(hair = "none")
    ?(hairline = 0.) ?(brow_width = 1.) ?(lash_length = 1.)
    ?(teeth = false) ?(tongue = false) ?(cavity = false)
    ?(mouth_open = 0.) ?(jaw_open = 0.)
    ?(gaze_yaw = 0.) ?(gaze_pitch = 0.)
    ?(lid_close = 0.)
    ?(hair_density = 1.) ?(hair_noise = 0.3)
    ?(hair_subdiv = 2)
    ?(offsets = fun _ -> zero) ()
    : Mesh.mesh * (float * float) list list =
  if scale <= 0. then
    invalid_arg "Mpfb.face: scale must be positive";
  let offsets = match preset with
    | None -> offsets
    | Some name ->
        let p = preset_of_string name in
        (match !preset_offsets with
         | None -> invalid_arg
             ("Mpfb.face: preset " ^ preset_name p
              ^ " requested but preset_offsets is unset")
         | Some resolve ->
             let po = resolve p in
             fun i -> add (offsets i) (po i)) in
  List.iter (fun (name, _w) ->
    if not (List.mem name !known_weights) then
      invalid_arg ("Mpfb.face: unknown morph weight " ^ name))
    weights;
  if not (jaw_open >= 0. && jaw_open <= 1.) then
    invalid_arg "Mpfb.face: jaw_open outside 0..1";
  if abs_float gaze_yaw > 45. || abs_float gaze_pitch > 35. then
    invalid_arg "Mpfb.face: gaze_yaw/gaze_pitch outside +-45/+-35 deg";
  if not (lid_close >= 0. && lid_close <= 1.) then
    invalid_arg "Mpfb.face: lid_close outside 0..1";
  let jaw = max mouth_open jaw_open in
  let b = Lazy.force base in
  let skin0 = Array.mapi (fun i v ->
    to_out ~scale ~at (add v (offsets b.orig.(i)))) b.verts_mh in
  (* jaw articulation: rig skinning with the real CC0
     jaw weights (jaw_skin_rig); chin/lower lip drop
     and swing back, weight-0 skin bit-identical. *)
  let skin =
    if jaw <= 0. then skin0
    else begin
      let w = head_width ~scale ~at skin0 in
      if w <= 0. then skin0
      else jaw_skin_rig ~at ~w ~jaw skin0
    end in
  let verts = ref [ skin ] and faces = ref [ b.faces ]
  and uvs = ref [ skin_face_uv () ] in
  let next = ref (Array.length skin) in
  let append piece =
    verts := piece.pv :: !verts; faces := piece.pf :: !faces;
    uvs := piece.puv :: !uvs;
    next := !next + Array.length piece.pv in
  if eyes then
    List.iter (fun side ->
      let centre_mh =
        add (eye_centre_mh side) (socket_offset b offsets side) in
      append (eyeball ~scale ~at ~centre_mh ~base_i:!next
                ~gaze_yaw ~gaze_pitch ());
      append (eyelids ~scale ~at ~centre_mh ~base_i:!next
                ~lash_length ~lid_close ()))
      [ 1.; -1. ];
  if brows then begin
    let normals = skin_normals skin b.faces in
    let w = head_width ~scale ~at skin in
    if w <= 0. then
      invalid_arg "Mpfb.face: cannot measure head width";
    List.iter (fun side ->
      append (brow_strands ~scale ~at ~verts:skin
                ~faces:b.faces ~normals ~w ~side ~brow_width
                ~base_i:!next))
      [ 1.; -1. ]
  end;
  (match hair with
   | "none" | "" -> ()
   | "cap" | "short" | "ponytail" | "long" ->
       let w = head_width ~scale ~at skin in
       if w <= 0. then
         invalid_arg "Mpfb.face: cannot measure head width";
       append (hair_strands ~at ~w ~style:hair ~hairline
                 ~base_i:!next ~density:hair_density
                 ~noise:hair_noise ~subdiv:hair_subdiv ())
   | other ->
       invalid_arg
         ("Mpfb.face: unknown hair style " ^ other
          ^ " (want none, cap, short, ponytail or long)"));
  if teeth || tongue || cavity then begin
    if not (mouth_open >= 0. && mouth_open <= 1.) then
      invalid_arg "Mpfb.face: mouth_open outside 0..1";
    let w = head_width ~scale ~at skin in
    if w <= 0. then
      invalid_arg "Mpfb.face: cannot measure head width";
    append (mouth_pieces ~scale ~at ~w ~offsets ~teeth
              ~tongue ~cavity ~mouth_open:jaw ~base_i:!next)
  end;
  ({ Mesh.verts = Array.concat (List.rev !verts);
     faces = List.concat (List.rev !faces) },
   List.concat (List.rev !uvs))

let face ?scale ?at ?weights ?preset ?eyes ?brows ?hair
    ?hairline ?brow_width ?lash_length ?teeth ?tongue
    ?cavity ?mouth_open ?jaw_open ?gaze_yaw ?gaze_pitch
    ?lid_close ?hair_density ?hair_noise ?hair_subdiv
    ?offsets () : Mesh.mesh =
  fst (face_with_uv ?scale ?at ?weights ?preset ?eyes
         ?brows ?hair ?hairline ?brow_width ?lash_length
         ?teeth ?tongue ?cavity ?mouth_open ?jaw_open
         ?gaze_yaw ?gaze_pitch ?lid_close ?hair_density
         ?hair_noise ?hair_subdiv ?offsets ())
