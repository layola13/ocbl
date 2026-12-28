(* MPFB / MakeHuman face-target classification + AI-friendly
   parameter naming (thread 3/8 of the MPFB import).

   Data licence: MakeHuman base mesh and .target files are
   CC0 1.0 (copied with provenance); MPFB2 code is GPL-3.0
   and is NOT copied -- this module is an original
   re-implementation of the classification/naming layer only.

   The six face categories imported here are the MPFB
   data/targets subdirectories:
     nose/ mouth/ chin/ eyes/ forehead/ head/
   (upstream counts at import time: nose 42, mouth 44,
   eyes 68, head 27, chin 15, forehead 8 = 204 targets.)

   Naming contract for AI callers
   ------------------------------
   Raw target stems look like
     nose-width1-incr        l-eye-scale-incr
     mouth-lowerlip-volume-decr   head-scale-horiz-incr
   This module folds them into semantic parameters:
     nose.width1        in [-1, 1]   (incr/decr pair merged)
     eyes.scale         in [-1, 1]   (l-/r- pair merged,
                                      symmetric by default)
     eyes.scale_left / eyes.scale_right   (asymmetry)
     mouth.lowerlip_volume in [-1, 1]
     head.width         in [-1, 1]   (scale-horiz -> width)
   Rules:
   - "-incr"/"-decr" suffix pair  -> one bipolar param,
     value v>0 applies incr target at weight v,
     v<0 applies decr target at weight -v, 0 = base mesh.
   - unpaired target (e.g. chin-triangle) -> unipolar
     param in [0, 1].
   - "l-"/"r-" prefix pair -> one symmetric param driving
     both sides, plus _left/_right params for asymmetry.
   - token dictionary: scale-horiz->width, scale-vert->
     height, horiz->width, vert->height, trans->move,
     dist->distance, rot->rotate.
   - a trailing-digit name also registers a digit-free
     alias when unique (nose.width -> nose.width1).
   Unknown parameter names are a loud error with
   suggestions, never silently dropped. *)

type category = Nose | Mouth | Chin | Eyes | Forehead | Head

let all_categories = [Nose; Mouth; Chin; Eyes; Forehead; Head]

let dir_of_category = function
  | Nose -> "nose" | Mouth -> "mouth" | Chin -> "chin"
  | Eyes -> "eyes" | Forehead -> "forehead" | Head -> "head"

let category_of_dir = function
  | "nose" -> Some Nose | "mouth" -> Some Mouth
  | "chin" -> Some Chin | "eyes" -> Some Eyes
  | "forehead" -> Some Forehead | "head" -> Some Head
  | _ -> None

type side = Both | Left | Right

(* one raw .target file, classified *)
type target = {
  category : category;
  file : string;        (* path relative to targets root *)
  stem : string;        (* e.g. "l-eye-scale-incr" *)
  stem_base : string;        (* stem minus side/direction *)
  side : side;
  direction : int;      (* +1 incr, -1 decr, 0 unpaired *)
}

(* one AI-facing semantic parameter *)
type param = {
  name : string;              (* "nose.width1" *)
  category : category;
  bipolar : bool;             (* true: [-1,1], false: [0,1] *)
  lo : float; hi : float;
  drives : (target * float) list;
    (* target, sign: applied weight = sign * value,
       kept only when in (0,1] after clamping *)
}

type catalog = {
  skipped : int;  (* flat-layout non-face targets ignored *)
  targets : target list;
  params : param list;
  by_name : (string, param) Hashtbl.t;  (* incl. aliases *)
}

(* ---------- stem parsing ---------- *)

let split_dash s = String.split_on_char '-' s

let strip_suffix suf s =
  let n = String.length s and m = String.length suf in
  if n > m && String.sub s (n - m) m = suf
  then Some (String.sub s 0 (n - m)) else None

let parse_stem category file stem =
  let side, rest =
    if String.length stem > 2 && String.sub stem 0 2 = "l-"
    then (Left, String.sub stem 2 (String.length stem - 2))
    else if String.length stem > 2 && String.sub stem 0 2 = "r-"
    then (Right, String.sub stem 2 (String.length stem - 2))
    else (Both, stem) in
  let antonyms =
    [("-incr", 1); ("-decr", -1); ("-up", 1); ("-down", -1);
     ("-out", 1); ("-in", -1); ("-forward", 1);
     ("-backward", -1); ("-convex", 1); ("-concave", -1);
     ("-uncompress", 1); ("-compress", -1)] in
  let direction, base =
    let rec go = function
      | [] -> (0, rest)
      | (suf, d) :: tl ->
          (match strip_suffix suf rest with
           | Some b -> (d, b) | None -> go tl) in
    go antonyms in
  { category; file; stem; stem_base = base; side; direction }

(* ---------- AI-friendly name derivation ---------- *)

let singular = function
  | Eyes -> "eye" | c -> dir_of_category c

let token_map = function
  | "horiz" -> "width" | "vert" -> "height"
  | "trans" -> "move" | "dist" -> "distance"
  | "rot" -> "rotate" | "vol" -> "volume"
  | t -> t

let friendly_base category base =
  let toks = split_dash base in
  let toks =
    match toks with
    | t :: rest when t = singular category -> rest
    | _ -> toks in
  (* phrase folds: scale-width -> width, scale-height ->
     height, scale-depth -> depth, bare scale stays *)
  let rec fold = function
    | "scale" :: ("width" | "height" | "depth" as d) :: rest ->
        d :: fold rest
    | t :: rest -> t :: fold rest
    | [] -> [] in
  let toks = fold (List.map token_map toks) in
  let toks = if toks = [] then ["shape"] else toks in
  String.concat "_" toks

let param_name category base =
  dir_of_category category ^ "." ^ friendly_base category base

(* ---------- catalog construction ---------- *)

let build_catalog (entries : (category * string * string) list)
    : catalog =
  let targets =
    List.map (fun (c, file, stem) -> parse_stem c file stem)
      entries in
  (* group by (category, base, side-class): symmetric group
     holds Both targets and l/r pairs together *)
  let groups : (string, target list) Hashtbl.t =
    Hashtbl.create 256 in
  List.iter (fun (t : target) ->
    let key = dir_of_category t.category ^ "/" ^ t.stem_base in
    let old = try Hashtbl.find groups key with Not_found -> [] in
    Hashtbl.replace groups key (t :: old)) targets;
  let params = ref [] in
  let add_param name category drives =
    let bipolar =
      List.exists (fun (_, s) -> s < 0.) drives in
    params := { name; category; bipolar;
                lo = (if bipolar then -1. else 0.); hi = 1.;
                drives } :: !params in
  Hashtbl.iter (fun _ (ts : target list) ->
    let t0 : target = List.hd ts in
    let name = param_name t0.category t0.stem_base in
    let sign t = if t.direction = 0 then 1.
                 else float_of_int t.direction in
    (* symmetric param: every side, sign = direction *)
    add_param name t0.category
      (List.map (fun t -> (t, sign t)) ts);
    (* asymmetry params when an l/r pair exists *)
    let has side = List.exists (fun (t : target) -> t.side = side) ts in
    if has Left && has Right then begin
      add_param (name ^ "_left") t0.category
        (List.map (fun t -> (t, sign t))
           (List.filter (fun (t : target) -> t.side = Left) ts));
      add_param (name ^ "_right") t0.category
        (List.map (fun t -> (t, sign t))
           (List.filter (fun (t : target) -> t.side = Right) ts))
    end) groups;
  let params =
    List.sort (fun a b -> String.compare a.name b.name) !params in
  let by_name = Hashtbl.create 512 in
  List.iter (fun p -> Hashtbl.replace by_name p.name p) params;
  (* digit-free alias when unique: nose.width1 -> nose.width *)
  let alias_count = Hashtbl.create 64 in
  let digit_free name =
    let n = String.length name in
    let i = ref n in
    while !i > 0 && name.[!i - 1] >= '0' && name.[!i - 1] <= '9'
    do decr i done;
    if !i = n || !i = 0 then None
    else Some (String.sub name 0 !i) in
  List.iter (fun p ->
    match digit_free p.name with
    | Some a ->
        let c = try Hashtbl.find alias_count a with Not_found -> 0 in
        Hashtbl.replace alias_count a (c + 1)
    | None -> ()) params;
  List.iter (fun p ->
    match digit_free p.name with
    | Some a when (try Hashtbl.find alias_count a
                   with Not_found -> 0) = 1
                  && not (Hashtbl.mem by_name a) ->
        Hashtbl.replace by_name a p
    | _ -> ()) params;
  { skipped = 0; targets; params; by_name }

(* classify a flat-layout stem by prefix; None = not one of
   the six face categories (cheek/ear/brow/neck/macro...) *)
let category_of_stem stem =
  let has p =
    String.length stem > String.length p
    && String.sub stem 0 (String.length p) = p in
  if has "nose-" then Some Nose
  else if has "mouth-" then Some Mouth
  else if has "chin-" then Some Chin
  else if has "forehead-" then Some Forehead
  else if has "head-" then Some Head
  else if has "l-eye-" || has "r-eye-" then Some Eyes
  else None

(* scan a targets root.  Two layouts:
   - flat (this repo, assets/mpfb/targets/*.target):
     classified by stem prefix, non-face targets counted
     in [skipped];
   - upstream subdirs (root/nose/*.target ...): a missing
     category dir is a loud error.
   target.file is the Morph registry name (relative path
   without .target), ready for Morph.registry_find /
   Morph.eval_spec. *)
let scan (root : string) : (catalog, string) result =
  if not (Sys.file_exists root && Sys.is_directory root) then
    Error ("mpfb_face: targets root not found: " ^ root)
  else begin
    let flat =
      Array.to_list (Sys.readdir root)
      |> List.filter (fun f -> Filename.check_suffix f ".target") in
    if flat <> [] then begin
      let entries = ref [] and skipped = ref 0 in
      List.iter (fun f ->
        let stem = Filename.chop_suffix f ".target" in
        match category_of_stem stem with
        | Some c -> entries := (c, stem, stem) :: !entries
        | None -> incr skipped) flat;
      let cat = build_catalog !entries in
      Ok { cat with skipped = !skipped }
    end else begin
      let entries = ref [] and missing = ref [] in
      List.iter (fun c ->
        let dir = Filename.concat root (dir_of_category c) in
        if not (Sys.file_exists dir && Sys.is_directory dir)
        then missing := dir :: !missing
        else
          Array.iter (fun f ->
            if Filename.check_suffix f ".target" then
              let stem = Filename.chop_suffix f ".target" in
              entries := (c, dir_of_category c ^ "/" ^ stem, stem)
                         :: !entries)
            (Sys.readdir dir)) all_categories;
      match !missing with
      | [] -> Ok (build_catalog !entries)
      | ms -> Error ("mpfb_face: missing target dirs: "
                     ^ String.concat ", " (List.rev ms))
    end
  end

(* ---------- AI call surface ---------- *)

let find_param cat name =
  try Some (Hashtbl.find cat.by_name name) with Not_found -> None

let contains_sub s sub =
  let n = String.length s and m = String.length sub in
  let rec go i =
    i + m <= n && (String.sub s i m = sub || go (i + 1)) in
  m = 0 || go 0

let suggestions cat name =
  (* same category prefix, or shared token *)
  let prefix =
    match String.split_on_char '.' name with
    | p :: _ -> p ^ "." | [] -> "" in
  cat.params
  |> List.filter (fun p ->
       contains_sub p.name prefix
       || List.exists (contains_sub p.name)
            (String.split_on_char '_' name))
  |> List.map (fun p -> p.name)
  |> (fun l -> if List.length l > 8
               then List.filteri (fun i _ -> i < 8) l else l)

(* Resolve AI assignments [(name, value)] to raw target
   weights [(file, weight)] for the morph evaluator
   (vertex += weight * offset, weight in [0,1]).
   Returns (weights, warnings) or Error with every unknown
   name + suggestions.  Out-of-range values clamp with a
   warning; duplicate files sum then clamp to 1. *)
let resolve (cat : catalog) (assigns : (string * float) list)
    : ((string * float) list * string list, string) result =
  let weights : (string, float) Hashtbl.t = Hashtbl.create 64 in
  let warnings = ref [] and errors = ref [] in
  List.iter (fun (name, v) ->
    match find_param cat name with
    | None ->
        errors := Printf.sprintf
          "unknown parameter %s (did you mean: %s)"
          name (String.concat ", " (suggestions cat name))
          :: !errors
    | Some p ->
        let v' = max p.lo (min p.hi v) in
        if v' <> v then
          warnings := Printf.sprintf
            "%s=%g clamped to %g (range %g..%g)"
            name v v' p.lo p.hi :: !warnings;
        List.iter (fun (t, sign) ->
          let w = sign *. v' in
          if w > 0. then begin
            let old = try Hashtbl.find weights t.file
                      with Not_found -> 0. in
            Hashtbl.replace weights t.file (min 1. (old +. w))
          end) p.drives) assigns;
  match !errors with
  | [] ->
      let ws = Hashtbl.fold (fun f w acc -> (f, w) :: acc)
                 weights [] in
      Ok (List.sort (fun a b -> String.compare (fst a) (fst b)) ws,
          List.rev !warnings)
  | es -> Error (String.concat "\n" (List.rev es))

(* ---------- discovery JSON for AI callers ---------- *)

let json_escape s =
  let b = Buffer.create (String.length s + 8) in
  String.iter (fun c ->
    match c with
    | '"' -> Buffer.add_string b "\\\""
    | '\\' -> Buffer.add_string b "\\\\"
    | c when Char.code c < 0x20 ->
        Buffer.add_string b (Printf.sprintf "\\u%04x" (Char.code c))
    | c -> Buffer.add_char b c) s;
  Buffer.contents b

let catalog_json (cat : catalog) : string =
  let b = Buffer.create 8192 in
  Buffer.add_string b
    "{\"interface\":\"mpfb_face\",\"version\":1,\
     \"value_semantics\":\"0=base mesh; bipolar -1..1 \
     (negative applies the decr target); unipolar 0..1\",\
     \"categories\":[";
  Buffer.add_string b
    (String.concat ","
       (List.map (fun c ->
          Printf.sprintf "\"%s\"" (dir_of_category c))
          all_categories));
  Buffer.add_string b "],\"parameters\":[";
  let first = ref true in
  List.iter (fun p ->
    if not !first then Buffer.add_char b ',';
    first := false;
    Buffer.add_string b (Printf.sprintf
      "{\"name\":\"%s\",\"category\":\"%s\",\"range\":[%g,%g],\
       \"default\":0,\"targets\":[%s]}"
      (json_escape p.name) (dir_of_category p.category)
      p.lo p.hi
      (String.concat ","
         (List.map (fun (t, s) ->
            Printf.sprintf "{\"file\":\"%s\",\"sign\":%g}"
              (json_escape t.file) s) p.drives)))) cat.params;
  Buffer.add_string b "]}";
  Buffer.contents b

let summary (cat : catalog) : string =
  let count c =
    List.length (List.filter (fun (t : target) -> t.category = c)
                   cat.targets) in
  String.concat " "
    (List.map (fun c ->
       Printf.sprintf "%s=%d" (dir_of_category c) (count c))
       all_categories)
  ^ Printf.sprintf " targets=%d params=%d skipped=%d"
      (List.length cat.targets) (List.length cat.params)
      cat.skipped
