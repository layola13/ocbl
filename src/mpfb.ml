(* MPFB / MakeHuman parametric head: base mesh loader and
   the AI-callable face() entry point.

   Data: Mpfb_data (CC0 asset, provenance there).  This
   module is original code; no MPFB (GPL) code is copied.

   Axes: MakeHuman (x right, y up, z front, decimetres)
   -> ocbl (x right, y back, z up, metres, face toward
   -y): X = x, Y = -z, Z = y, scaled by [scale]
   (default 0.1 = dm->m) about the head centre
   (0, 0.6, 7.27) dm, then translated by [at].

   Morph targets (other MPFB threads) plug in through
   [offsets]: a function from the ORIGINAL base-mesh
   vertex index (Mpfb_data orig table) to a displacement
   in MakeHuman dm, applied before the axis/scale map.
   [weights] names are validated against [known_weights]
   (empty until target threads register theirs): an
   unknown name fails loudly, never silently ignored. *)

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
   race; the macro thread registers the resolver in
   [preset_offsets].  Until then requesting a preset
   fails loudly instead of silently returning the base.
   Skin first: the base mesh is skin with eye sockets
   and lids but no eyeballs/brows; [eyes]/[brows] are
   reserved switches for the later eye/brow threads and
   requesting them now also fails loudly. *)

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

(* macro-target resolver: preset -> orig-index -> dm offset *)
let preset_offsets : (preset -> int -> v3) option ref = ref None

let centre_x = 0. and centre_y = 7.27 and centre_z = 0.6 (* dm *)

let face ?(scale = 0.1) ?(at = zero) ?(weights = [])
    ?preset ?(eyes = false) ?(brows = false)
    ?(offsets = fun _ -> zero) () : Mesh.mesh =
  if eyes then invalid_arg
    "Mpfb.face: eyes not yet (skin first, eyeballs later)";
  if brows then invalid_arg
    "Mpfb.face: brows not yet (skin first, brows later)";
  let offsets = match preset with
    | None -> offsets
    | Some name ->
        let p = preset_of_string name in
        (match !preset_offsets with
         | None -> invalid_arg
             ("Mpfb.face: preset " ^ preset_name p
              ^ " targets not loaded yet (macro thread)")
         | Some resolve ->
             let po = resolve p in
             fun i -> add (offsets i) (po i)) in
  List.iter (fun (name, _w) ->
    if not (List.mem name !known_weights) then
      invalid_arg ("Mpfb.face: unknown morph weight " ^ name))
    weights;
  let b = Lazy.force base in
  let verts = Array.mapi (fun i v ->
    let d = offsets b.orig.(i) in
    v3 (at.x +. scale *. (v.x +. d.x -. centre_x))
       (at.y -. scale *. (v.z +. d.z -. centre_z))
       (at.z +. scale *. (v.y +. d.y -. centre_y)))
    b.verts_mh in
  { Mesh.verts; faces = b.faces }
