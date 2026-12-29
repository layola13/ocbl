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
let eyeball ~scale ~at ~centre_mh ~base_i ?(gaze_yaw = 0.) ?(gaze_pitch = 0.) () =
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
  let verts = Array.append verts iris_verts in
  (* gaze: rotate ball+iris about the eye centre.
     yaw degrees + = look to character's left (+x),
     pitch degrees + = look up. *)
  let yaw = gaze_yaw *. pi /. 180.
  and pitch = gaze_pitch *. pi /. 180. in
  let verts =
    if yaw = 0. && pitch = 0. then verts
    else Array.map (fun v ->
      let d = sub v centre_out in
      (* pitch about x: front (-y) rises with +pitch *)
      let d = v3 d.x
                (d.y *. cos pitch +. d.z *. sin pitch)
                (-. d.y *. sin pitch +. d.z *. cos pitch) in
      let d = v3 (d.x *. cos yaw -. d.y *. sin yaw)
                 (d.x *. sin yaw +. d.y *. cos yaw) d.z in
      add centre_out d) verts in
  (verts, !faces)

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

let brow_strip ~scale ~at ~verts ~faces ~normals ~w ~side ~base_i =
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
  (* rectangular cross-section: half-width across the
     brow (tapered at both ends), half-thickness along
     the skin normal, back face embedded in the skin *)
  let half_thick = 0.007 *. w in
  let verts_out = ref [] in
  Array.iteri (fun j (t, c, sn) ->
    let tangent =
      let (_, c0, _) = pts.(max 0 (j - 1)) in
      let (_, c1, _) = pts.(min (stations - 1) (j + 1)) in
      norm (sub c1 c0) in
    let across = norm (cross sn tangent) in
    let half_w =
      0.020 *. w *. (0.35 +. 0.65 *. sin (pi *. (0.15 +. 0.7 *. t))) in
    let corner a b =
      add c (add (mul across (a *. half_w))
                 (mul sn (b *. half_thick))) in
    (* front-top, front-bottom, back-bottom, back-top;
       "top" = +across, flipped for the mirrored side so
       winding stays outward on both brows *)
    let s = if side > 0. then 1. else -1. in
    verts_out := corner s 1. :: !verts_out;
    verts_out := corner (-. s) 1. :: !verts_out;
    verts_out := corner (-. s) (-1.) :: !verts_out;
    verts_out := corner s (-1.) :: !verts_out) pts;
  let verts_out = Array.of_list (List.rev !verts_out) in
  let v j k = base_i + j * 4 + k in
  let faces = ref [] in
  for j = 0 to stations - 2 do
    for k = 0 to 3 do
      let k' = (k + 1) mod 4 in
      faces := [ v j k; v (j + 1) k; v (j + 1) k'; v j k' ]
               :: !faces
    done
  done;
  faces := [ v 0 0; v 0 1; v 0 2; v 0 3 ] :: !faces;
  let last = stations - 1 in
  faces := [ v last 3; v last 2; v last 1; v last 0 ] :: !faces;
  (* station order runs inner->outer, i.e. +x on the
     right brow and -x on the left: flip one side so
     both windings face outward *)
  let faces =
    if side > 0. then List.map List.rev !faces else !faces in
  (verts_out, faces)

(* ---- hair assembly (independent piece, no CSG) ----
   Styles: "cap" (scalp shell swept back, forehead bare)
   and "ponytail" (cap + tapered tube down the back).
   Geometry is parametric in head width W so it follows
   preset/macro size; it is an asset switch, not a
   hairstyle fit -- strand detail is fur()'s job. *)
let hair_styles = [ "none"; "cap"; "ponytail" ]

let hair_cap ~at ~w ~base_i =
  let pupil_z = at.z +. 0.0014 in
  let seg = 48 and rings = 20 in
  let centre = v3 at.x (at.y +. 0.06 *. w) (pupil_z +. 0.30 *. w) in
  let rad = v3 (0.56 *. w) (0.64 *. w) (0.60 *. w) in
  (* phi: 0 at crown, grows downward; the hairline phi
     limit varies with azimuth: high at the front
     (forehead bare), low at sides/back. *)
  let pt theta phi =
    let sp = sin phi in
    v3 (centre.x +. rad.x *. sp *. sin theta)
       (centre.y -. rad.y *. sp *. cos theta)
       (centre.z +. rad.z *. cos phi) in
  let phi_max theta =
    (* theta 0 = front (-y), pi = back *)
    let front = max 0. (cos theta) in
    1.95 -. 0.85 *. front ** 1.5 in
  let verts = ref [ pt 0. 0. ] in
  for j = 1 to rings do
    for i = 0 to seg - 1 do
      let theta = 2. *. pi *. float_of_int i /. float_of_int seg in
      let phi = phi_max theta *. float_of_int j
                /. float_of_int rings in
      verts := pt theta phi :: !verts
    done
  done;
  let verts = Array.of_list (List.rev !verts) in
  let ring j i = base_i + 1 + (j - 1) * seg + (i mod seg) in
  let faces = ref [] in
  for i = 0 to seg - 1 do
    faces := [ base_i; ring 1 (i + 1); ring 1 i ] :: !faces
  done;
  for j = 1 to rings - 1 do
    for i = 0 to seg - 1 do
      faces := [ ring j i; ring j (i + 1);
                 ring (j + 1) (i + 1); ring (j + 1) i ] :: !faces
    done
  done;
  (verts, !faces)

let ponytail ~at ~w ~base_i =
  let pupil_z = at.z +. 0.0014 in
  let path =
    [ (0.52 *. w, pupil_z +. 0.42 *. w, 0.16 *. w);
      (0.66 *. w, pupil_z +. 0.18 *. w, 0.15 *. w);
      (0.70 *. w, pupil_z -. 0.25 *. w, 0.13 *. w);
      (0.68 *. w, pupil_z -. 0.70 *. w, 0.11 *. w);
      (0.62 *. w, pupil_z -. 1.15 *. w, 0.07 *. w) ] in
  (* path entries: (y offset, z, radius) *)
  let seg = 16 in
  let verts = ref [] in
  List.iter (fun (yo, z, r) ->
    for i = 0 to seg - 1 do
      let t = 2. *. pi *. float_of_int i /. float_of_int seg in
      verts := v3 (at.x +. r *. cos t) (at.y +. yo +. r *. sin t) z
               :: !verts
    done) path;
  let verts = Array.of_list (List.rev !verts) in
  let ring j i = base_i + j * seg + (i mod seg) in
  let faces = ref [] in
  for j = 0 to List.length path - 2 do
    for i = 0 to seg - 1 do
      faces := [ ring j i; ring (j + 1) i;
                 ring (j + 1) (i + 1); ring j (i + 1) ] :: !faces
    done
  done;
  (verts, !faces)


(* ---- mouth interior assembly (independent pieces) ----
   Parametric in head width W, anchored at the measured
   mouth: centre 0.39 W below the pupil line, width
   0.332 W (docs/head-constraints.md).  Teeth are two
   arcs of tapered boxes, tongue a flattened ellipsoid,
   cavity a dark ellipsoid shell behind the lips.
   [mouth_open] 0..1 drops the lower arc + tongue. *)
let ellipsoid ~centre ~rad ~base_i =
  let seg = 24 and rings = 16 in
  let pt theta phi =
    let sp = sin phi in
    v3 (centre.x +. rad.x *. sp *. cos theta)
       (centre.y +. rad.y *. sp *. sin theta)
       (centre.z +. rad.z *. cos phi) in
  let verts = ref [ pt 0. 0. ] in
  for j = 1 to rings - 1 do
    let phi = pi *. float_of_int j /. float_of_int rings in
    for i = 0 to seg - 1 do
      verts := pt (2. *. pi *. float_of_int i
                   /. float_of_int seg) phi :: !verts
    done
  done;
  verts := pt 0. pi :: !verts;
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
  (verts, !faces)

let tooth ~centre ~angle ~size ~base_i =
  let ca = cos angle and sa = sin angle in
  let corner sx sy sz =
    let lx = sx *. size.x /. 2. and ly = sy *. size.y /. 2. in
    v3 (centre.x +. lx *. ca -. ly *. sa)
       (centre.y +. lx *. sa +. ly *. ca)
       (centre.z +. sz *. size.z /. 2.) in
  let verts = Array.of_list
    [ corner (-1.) (-1.) (-1.); corner 1. (-1.) (-1.);
      corner 1. 1. (-1.); corner (-1.) 1. (-1.);
      corner (-1.) (-1.) 1.; corner 1. (-1.) 1.;
      corner 1. 1. 1.; corner (-1.) 1. 1. ] in
  let f a b c d = [ base_i + a; base_i + b; base_i + c; base_i + d ] in
  (verts, [ f 0 3 2 1; f 4 5 6 7; f 0 1 5 4;
            f 1 2 6 5; f 2 3 7 6; f 3 0 4 7 ])

let teeth_arc ~at ~w ~upper ~mouth_open ~base_i =
  let pupil_z = at.z +. 0.0014 in
  let mouth_z = pupil_z -. 0.39 *. w in
  let drop = if upper then 0. else mouth_open *. 0.16 *. w in
  let zc = mouth_z +. (if upper then 0.035 else -0.035) *. w -. drop in
  let n = 14 in
  let verts = ref [] and faces = ref [] and next = ref base_i in
  for i = 0 to n - 1 do
    let t = (float_of_int i +. 0.5) /. float_of_int n in
    let ang = pi *. (t -. 0.5) *. 1.15 in (* arc sweep *)
    let cx = at.x +. 0.155 *. w *. sin ang in
    let cy = at.y -. 0.86 *. w +. 0.20 *. w *. (1. -. cos ang) in
    let front = 1. -. abs_float (t -. 0.5) *. 2. in
    let size = v3 (0.030 *. w) (0.035 *. w)
                 ((0.055 +. 0.035 *. front) *. w) in
    let (vs, fs) = tooth ~centre:(v3 cx cy zc) ~angle:ang
                     ~size ~base_i:!next in
    verts := vs :: !verts; faces := fs @ !faces;
    next := !next + Array.length vs
  done;
  (Array.concat (List.rev !verts), !faces)

let mouth_pieces ~at ~w ~teeth ~tongue ~cavity ~mouth_open ~base_i =
  let pupil_z = at.z +. 0.0014 in
  let mouth_z = pupil_z -. 0.39 *. w in
  let pieces = ref [] and next = ref base_i in
  let add piece =
    pieces := piece :: !pieces;
    next := !next + Array.length (fst piece) in
  if cavity then
    add (ellipsoid
           ~centre:(v3 at.x (at.y -. 0.72 *. w) mouth_z)
           ~rad:(v3 (0.17 *. w) (0.22 *. w) (0.10 *. w))
           ~base_i:!next);
  if teeth then begin
    add (teeth_arc ~at ~w ~upper:true ~mouth_open ~base_i:!next);
    add (teeth_arc ~at ~w ~upper:false ~mouth_open ~base_i:!next)
  end;
  if tongue then
    add (ellipsoid
           ~centre:(v3 at.x (at.y -. 0.70 *. w)
                      (mouth_z -. (0.05 +. 0.10 *. mouth_open) *. w))
           ~rad:(v3 (0.11 *. w) (0.20 *. w) (0.045 *. w))
           ~base_i:!next);
  (Array.concat (List.rev_map fst !pieces),
   List.concat (List.rev_map snd !pieces))

(* ---- rig: head bones + smooth weights ----
   Bones: neck -> head, jaw, eye_l, eye_r.  Weights are
   analytic (z-band head/neck blend, jaw falloff around
   the mouth, eye falloff around the sockets), always
   normalised to sum 1.  Export is JSON (mpfb_rig). *)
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

(* [(bone, weight)] for one vertex, normalised. *)
let rig_weights ~at ~w v =
  let pupil_z = at.z +. 0.0014 in
  let head_w = smoothstep (pupil_z -. 0.95 *. w)
                 (pupil_z -. 0.55 *. w) v.z in
  let jaw_c = v3 at.x (at.y -. 0.80 *. w) (pupil_z -. 0.50 *. w) in
  let jaw_w = head_w *. exp (-. (len (sub v jaw_c)
                                 /. (0.38 *. w)) ** 2.) in
  let eye_w side =
    let c = v3 (at.x +. side *. 0.205 *. w)
              (at.y -. 0.90 *. w) pupil_z in
    head_w *. exp (-. (len (sub v c) /. (0.16 *. w)) ** 2.) in
  let raw = [ ("neck", 1. -. head_w);
              ("head", max 0. (head_w -. jaw_w
                               -. eye_w 1. -. eye_w (-1.)));
              ("jaw", jaw_w);
              ("eye_l", eye_w (-1.)); ("eye_r", eye_w 1.) ] in
  let total = List.fold_left (fun s (_, x) -> s +. x) 0. raw in
  if total <= 0. then [ ("head", 1.) ]
  else List.map (fun (n, x) -> (n, x /. total)) raw

(* ---- pose library: whole-head rotations about the
   neck pivot (skin + assemblies move together). ---- *)
let pose_names =
  [ "neutral"; "nod"; "look_up"; "look_down";
    "turn_left"; "turn_right"; "tilt_left"; "tilt_right";
    "jaw_open"; "look_left"; "look_right" ]

(* (pitch about x, yaw about z, roll about y) radians *)
let pose_angles = function
  | "neutral" -> (0., 0., 0.)
  | "nod" | "look_down" -> (0.28, 0., 0.)
  | "look_up" -> (-0.24, 0., 0.)
  | "turn_left" -> (0., 0.45, 0.)
  | "turn_right" -> (0., -0.45, 0.)
  | "tilt_left" -> (0., 0., 0.22)
  | "tilt_right" -> (0., 0., -0.22)
  | "jaw_open" | "look_left" | "look_right" -> (0., 0., 0.)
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

let face ?(scale = 0.1) ?(at = zero) ?(weights = [])
    ?preset ?(eyes = false) ?(brows = false) ?(hair = "none")
    ?(teeth = false) ?(tongue = false) ?(cavity = false)
    ?(mouth_open = 0.) ?(jaw_open = 0.)
    ?(gaze_yaw = 0.) ?(gaze_pitch = 0.)
    ?(offsets = fun _ -> zero) () : Mesh.mesh =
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
  let jaw = max mouth_open jaw_open in
  let b = Lazy.force base in
  let skin0 = Array.mapi (fun i v ->
    to_out ~scale ~at (add v (offsets b.orig.(i)))) b.verts_mh in
  (* jaw articulation: lower-face skin rotates about the
     ear axis (jaw bone head), weight by height below the
     mouth line and frontness, so chin/lower lip drop and
     swing back while cheeks/neck stay.  Angle 0.45 rad
     at jaw=1 (~26 deg, wide open). *)
  let skin =
    if jaw <= 0. then skin0
    else begin
      let w = head_width ~scale ~at skin0 in
      if w <= 0. then skin0
      else begin
        let pupil_z = at.z +. 0.0014 in
        let mouth_z = pupil_z -. 0.39 *. w in
        let pivot = v3 at.x (at.y -. 0.10 *. w)
                      (pupil_z -. 0.42 *. w) in
        let ang = jaw *. 0.45 in
        Array.map (fun v ->
          let zw = smoothstep (mouth_z +. 0.06 *. w)
                     (mouth_z -. 0.18 *. w) v.z in
          let fw = smoothstep (at.y +. 0.05 *. w)
                     (at.y -. 0.55 *. w) v.y in
          let wt = zw *. fw in
          if wt <= 0. then v
          else begin
            let d = sub v pivot in
            (* rotate about x: front (-y) swings down *)
            let d' = v3 d.x
                       (d.y *. cos ang -. d.z *. sin ang)
                       (d.y *. sin ang +. d.z *. cos ang) in
            let rot = add pivot d' in
            add (mul v (1. -. wt)) (mul rot wt)
          end) skin0
      end
    end in
  let verts = ref [ skin ] and faces = ref [ b.faces ] in
  let next = ref (Array.length skin) in
  let append (vs, fs) =
    verts := vs :: !verts; faces := fs :: !faces;
    next := !next + Array.length vs in
  if eyes then
    List.iter (fun side ->
      let centre_mh =
        add (eye_centre_mh side) (socket_offset b offsets side) in
      append (eyeball ~scale ~at ~centre_mh ~base_i:!next ~gaze_yaw ~gaze_pitch ()))
      [ 1.; -1. ];
  if brows then begin
    let normals = skin_normals skin b.faces in
    let w = head_width ~scale ~at skin in
    if w <= 0. then
      invalid_arg "Mpfb.face: cannot measure head width";
    List.iter (fun side ->
      append (brow_strip ~scale ~at ~verts:skin ~faces:b.faces
                ~normals ~w ~side ~base_i:!next))
      [ 1.; -1. ]
  end;
  (match hair with
   | "none" | "" -> ()
   | "cap" | "ponytail" ->
       let w = head_width ~scale ~at skin in
       if w <= 0. then
         invalid_arg "Mpfb.face: cannot measure head width";
       append (hair_cap ~at ~w ~base_i:!next);
       if hair = "ponytail" then
         append (ponytail ~at ~w ~base_i:!next)
   | other ->
       invalid_arg
         ("Mpfb.face: unknown hair style " ^ other
          ^ " (want none, cap or ponytail)"));
  if teeth || tongue || cavity then begin
    if not (mouth_open >= 0. && mouth_open <= 1.) then
      invalid_arg "Mpfb.face: mouth_open outside 0..1";
    let w = head_width ~scale ~at skin in
    if w <= 0. then
      invalid_arg "Mpfb.face: cannot measure head width";
    append (mouth_pieces ~at ~w ~teeth ~tongue ~cavity
              ~mouth_open:jaw ~base_i:!next)
  end;
  { Mesh.verts = Array.concat (List.rev !verts);
    faces = List.concat (List.rev !faces) }
