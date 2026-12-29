(* cli.ml — 1:1 counterpart of upstream bob src/cli.rt (1629 lines):
   batch eval, oracle JSON / --full, --strict parsing copied here.
   Wiring into bob_cli.ml is a separate segment; this module is
   self-contained so it compiles in the src/*.ml order. *)

type opts = {
  mutable json : bool;
  mutable outs : string list;
  mutable format : string;
  mutable renders : string list;
  mutable scene : bool;
  (* upstream 1.3.3 --merge: --scene, but a GLB is one mesh
     with one material, colours in a small picture *)
  mutable merge : bool;
  mutable visibility : bool;
  mutable spp : int;
  mutable size : int * int;
  mutable script : string;
  mutable quiet : bool;
  mutable frames : int;
  mutable fps : int;
  (* --json with every field at full precision *)
  mutable full : bool;
  mutable preview : bool;
  mutable fast : bool;
  mutable wire : string;
  mutable wire_hidden : bool;
  mutable wire_step : int;
  mutable res : int;
  (* Strict validation rejects self-crossing outlines and discarded
     parts; default on, --no-strict turns it off. *)
  mutable strict : bool;
  (* Every script named; more than one, --out-dir, --ext or
     --variant runs a batch. *)
  mutable scripts : string list;
  mutable sets : string list;
  mutable variants : string list;
  mutable out_dir : string;
  mutable exts : string list;
  mutable units : string * string;
}

let default_opts () = {
  json = false; outs = []; format = ""; renders = []; scene = false;
  merge = false;
  visibility = false; spp = 0; size = (0, 0); script = "-";
  quiet = false; frames = 0; fps = 0; full = false; preview = false; fast = false; wire = ""; wire_hidden = true; wire_step = 1; res = 0;
  strict = true; scripts = []; sets = []; variants = [];
  out_dir = ""; exts = []; units = ("", "");
}

let reads = "stl obj ply off 3mf glb gltf"
let writes = "stl obj glb 3mf step stp ply off amf dae x3d wrl usda usdz svg"

let ends_with_ci path suffix =
  let p = String.lowercase_ascii path in
  let s = String.lowercase_ascii suffix in
  let n = String.length s in
  String.length p >= n && String.sub p (String.length p - n) n = s

let starts_with s pre =
  String.length s >= String.length pre
  && String.sub s 0 (String.length pre) = pre

let once lst v = if List.mem v !lst then () else lst := !lst @ [v]

(* parse_opts: same flags, same error strings as upstream. *)
let parse_opts args =
  let o = default_opts () in
  let outs = ref [] and renders = ref [] and exts = ref [] in
  let rec go = function
    | [] -> Ok o
    | "--json" :: r -> o.json <- true; go r
    | "--full" :: r -> o.json <- true; o.full <- true; go r
    | "--preview" :: r -> o.preview <- true; go r
    | "--fast" :: r -> o.fast <- true; go r
    | "--wire" :: r ->
        (match r with
         | ("wire" | "wireframe" | "mesh" | "overlay" | "solid"
            | "solid+wire" | "flat" | "off") as v :: r ->
             o.wire <- v; go r
         | _ -> o.wire <- "wire"; go r)
    | a :: r when starts_with a "--wire=" ->
        let v = String.sub a 7 (String.length a - 7) in
        if List.mem v ["wire";"wireframe";"mesh";"overlay";"solid";
                       "solid+wire";"flat";"off"]
        then (o.wire <- v; go r)
        else Error ("--wire expects wire|overlay|solid|off, not " ^ v)
    | "--wireframe" :: r -> o.wire <- "wire"; go r
    | "--overlay" :: r -> o.wire <- "overlay"; go r
    | "--solid" :: r -> o.wire <- "solid"; go r
    | "--hidden" :: r -> o.wire_hidden <- true; go r
    | ("--no-hidden" | "--xray") :: r ->
        o.wire_hidden <- false;
        if o.wire = "" then o.wire <- "wire"; go r
    | "--wire-step" :: r ->
        (match r with
         | [] -> Error "--wire-step needs a value"
         | v :: r ->
             (match int_of_string_opt v with
              | Some n when n >= 1 -> o.wire_step <- n; go r
              | _ -> Error "--wire-step needs a number >= 1"))
    | ("--quiet" | "-q") :: r -> o.quiet <- true; go r
    | "--scene" :: r -> o.scene <- true; go r
    | "--merge" :: r -> o.scene <- true; o.merge <- true; go r
    | "--visibility" :: r -> o.visibility <- true; go r
    | "--strict" :: r -> o.strict <- true; go r
    | "--no-strict" :: r -> o.strict <- false; go r
    | (("--out" | "-o" | "--draw") as a) :: r ->
        (match r with
         | [] -> Error (a ^ " needs a value")
         | v :: r ->
             if ends_with_ci v ".png" || ends_with_ci v ".gif"
                || ends_with_ci v ".y4m"
             then once renders v else outs := !outs @ [v];
             go r)
    | (("--render" | "--set" | "--variant" | "--ext" | "--out-dir"
       | "--format" | "--from" | "--to") as a) :: r ->
        (match r with
         | [] -> Error (a ^ " needs a value")
         | v :: r ->
             (match a with
              | "--render" ->
                  let ext =
                    try
                      let d = String.rindex v '.' in
                      String.sub v (d + 1) (String.length v - d - 1)
                    with Not_found -> "" in
                  if List.mem ext
                       ["jpg";"jpeg";"webp";"exr";"hdr";"tif";"tiff";
                        "bmp";"avif";"mp4";"mov";"webm";"mkv";"avi";
                        "JPG";"MP4"]
                  then Error ("--render writes .png, .gif or .y4m \
                               (for a video: ffmpeg -i f.y4m f.mp4), \
                               not " ^ v)
                  else (once renders v; go r)
              | "--set" -> o.sets <- o.sets @ [v]; go r
              | "--from" -> o.units <- (v, snd o.units); go r
              | "--to" -> o.units <- (fst o.units, v); go r
              | "--variant" -> o.variants <- o.variants @ [v]; go r
              | "--ext" ->
                  let e = if starts_with v "."
                    then String.sub v 1 (String.length v - 1) else v in
                  once exts e; go r
              | "--format" ->
                  if List.mem v (String.split_on_char ' ' writes)
                  then (o.format <- v; go r)
                  else Error ("--format expects one of " ^ writes
                              ^ ", not '" ^ v ^ "'")
              | _ -> o.out_dir <- v; go r))
    | (("--spp" | "--frames" | "--fps" | "--res") as a) :: r ->
        (match r with
         | [] -> Error (a ^ " needs a value")
         | v :: r ->
             (match int_of_string_opt v with
              | None -> Error (a ^ " needs a number")
              | Some n ->
                  if a = "--spp" then (o.spp <- n; go r)
                  else if n = 0 then Error (a ^ " must be at least 1")
                  else if a = "--frames" then (o.frames <- n; go r)
                  else if a = "--res" then
                    (if List.mem n [140;240;360;480;640;720;1080;1280]
                     then (o.res <- n; go r)
                     else Error
                       "--res expects 140, 240, 360, 480, 640, 720, 1080 or 1280 (1280 is a width tier, the rest are heights)")
                  else (o.fps <- n; go r)))
    | "--size" :: r ->
        (match r with
         | [] -> Error "--size needs a value"
         | v :: r ->
             (match String.split_on_char 'x' v with
              | [w; h] ->
                  (match int_of_string_opt w, int_of_string_opt h with
                   | Some w, Some h -> o.size <- (w, h); go r
                   | _ -> Error "bad --size")
              | [w] ->
                  (match int_of_string_opt w with
                   | Some w -> o.size <- (w, w); go r
                   | None -> Error "bad --size")
              | _ -> Error "bad --size"))
    | a :: r ->
        if starts_with a "--" then Error ("unknown option " ^ a)
        else (o.script <- a; o.scripts <- o.scripts @ [a]; go r)
  in
  match go args with
  | Ok o -> o.outs <- !outs; o.renders <- !renders; o.exts <- !exts; Ok o
  | Error _ as e -> e

let is_batch o =
  List.length o.scripts > 1
  || not (o.out_dir = "" && o.exts = [] && o.variants = [])

(* run_all validation, same strings. *)
let validate_batch o =
  if is_batch o && not (o.outs = [] && o.renders = []) then
    Error "a batch writes with --out-dir DIR and --ext, not --out"
  else if is_batch o && o.format <> "" then
    Error "a batch writes with --ext, not --format"
  else Ok ()

(* File name without folder and extension. *)
let stem s =
  let base =
    try
      let d = String.rindex s '/' in
      String.sub s (d + 1) (String.length s - d - 1)
    with Not_found -> s in
  try
    let d = String.rindex base '.' in
    if d > 0 then String.sub base 0 d else base
  with Not_found -> base

type job = {
  script : string;
  variant : string option;
  variant_index : int;
  tag : string;          (* JSON prefix fields, batch only *)
  outs : string list;
  renders : string list;
}

let quoted s =
  let b = Buffer.create (String.length s + 2) in
  Buffer.add_char b '"';
  String.iter (fun c ->
    match c with
    | '"' -> Buffer.add_string b "\\\""
    | '\\' -> Buffer.add_string b "\\\\"
    | '\n' -> Buffer.add_string b "\\n"
    | '\r' -> Buffer.add_string b "\\r"
    | '\t' -> Buffer.add_string b "\\t"
    | c when Char.code c < 0x20 ->
        Buffer.add_string b (Printf.sprintf "\\u%04x" (Char.code c))
    | c -> Buffer.add_char b c) s;
  Buffer.add_char b '"';
  Buffer.contents b

(* Batch plan: each script x each variant (variant k -> stem_k),
   outs DIR/<stem>.<ext>, png/gif/y4m go to renders. A batch
   forces json and not quiet, as upstream run_all. *)
let plan o =
  match validate_batch o with
  | Error _ as e -> e
  | Ok () ->
      let batch = is_batch o in
      if batch then (o.json <- true; o.quiet <- false);
      let exts =
        if o.exts = [] && o.out_dir <> "" then ["glb"] else o.exts in
      let scripts = if o.scripts = [] then ["-"] else o.scripts in
      let jobs = ref [] in
      List.iter (fun s ->
        let name0 = stem s in
        let ks =
          if o.variants = [] then [(0, None)]
          else List.mapi (fun k v -> (k, Some v)) o.variants in
        List.iter (fun (k, variant) ->
          let name =
            match variant with
            | Some _ -> name0 ^ "_" ^ string_of_int k
            | None -> name0 in
          let tag =
            if not batch then ""
            else "\"script\":" ^ quoted s ^ ","
                 ^ (match variant with
                    | Some v -> "\"set\":" ^ quoted v ^ ","
                    | None -> "") in
          let outs = ref [] and renders = ref [] in
          if batch then
            List.iter (fun e ->
              let p =
                if o.out_dir = "" then name ^ "." ^ e
                else o.out_dir ^ "/" ^ name ^ "." ^ e in
              if e = "png" || e = "gif" || e = "y4m"
              then renders := !renders @ [p]
              else outs := !outs @ [p]) exts;
          jobs := !jobs @ [{ script = s; variant; variant_index = k;
                             tag;
                             outs = if batch then !outs else o.outs;
                             renders =
                               if batch then !renders else o.renders }])
          ks) scripts;
      Ok !jobs

(* G: exact with full, else 4 significant digits, near-zero as 0,
   non-finite as null. *)
let g x full =
  if full || not (abs_float x < 1e15) then
    if Float.is_finite x then
      let s = Printf.sprintf "%.17g" x in
      (* trim to shortest round-trip like upstream Real printing *)
      let rec try_p p =
        if p >= 17 then s
        else
          let t = Printf.sprintf "%.*g" p x in
          if float_of_string t = x then t else try_p (p + 1) in
      try_p 1
    else "null"
  else if abs_float x < 1e-9 then "0"
  else begin
    let a = abs_float x in
    let y = ref a and d = ref 3 in
    while !y >= 10. && !d > 0 do y := !y /. 10.; decr d done;
    while !y < 1. && !d < 15 do y := !y *. 10.; incr d done;
    let s = Printf.sprintf "%.*f" !d x in
    let n = ref (String.length s) in
    while !d > 0 && !n > 0 && s.[!n - 1] = '0' do decr n done;
    let n = if !n > 0 && s.[!n - 1] = '.' then !n - 1 else !n in
    String.sub s 0 n
  end

let jv (x, y, z) full =
  "[" ^ g x full ^ "," ^ g y full ^ "," ^ g z full ^ "]"

type part = {
  name : string;
  faces : int;
  watertight : bool;
  components : int;
  genus : int;
  volume : float;
  bbox_min : float * float * float;
  bbox_max : float * float * float;
  verts : int;
  tris : int;
  surface_area : float;
  material : string;
  boundary_edges : int;
  non_manifold_edges : int;
  open_at : (float * float * float) option;
}

(* part_json: compact leaves out the plain, full keeps every field. *)
let part_json p full =
  let b = Buffer.create 256 in
  let add s = Buffer.add_string b s in
  add (quoted p.name);
  add (Printf.sprintf ":{\"faces\":%d,\"watertight\":%s"
         p.faces (if p.watertight then "true" else "false"));
  if full || p.components <> 1 then
    add (Printf.sprintf ",\"components\":%d" p.components);
  if full || p.genus <> 0 then
    add (Printf.sprintf ",\"genus\":%d" p.genus);
  add (",\"volume\":" ^ g p.volume full
       ^ ",\"bbox_min\":" ^ jv p.bbox_min full
       ^ ",\"bbox_max\":" ^ jv p.bbox_max full);
  if full then
    add (Printf.sprintf ",\"verts\":%d,\"tris\":%d,\"surface_area\":%s"
           p.verts p.tris (g p.surface_area true));
  if full || p.material <> "default" then
    add (",\"material\":" ^ quoted p.material);
  if full || not p.watertight then
    add (Printf.sprintf
           ",\"boundary_edges\":%d,\"non_manifold_edges\":%d"
           p.boundary_edges p.non_manifold_edges);
  (match p.open_at with
   | Some v when not p.watertight ->
       add (",\"open_at\":" ^ jv v full)
   | _ -> ());
  add "}";
  Buffer.contents b

(* eval_with success line: tag first, elapsed_ms (full adds
   eval_ms), parts, then lights/warnings/log/written/render
   when full or non-empty. *)
let ok_json ~tag ~full ~elapsed_ms ~eval_ms ~parts ~lights
    ~warnings ~log ~written ~render =
  let b = Buffer.create 512 in
  let add s = Buffer.add_string b s in
  add ("{" ^ tag ^ "\"ok\":true,\"elapsed_ms\":");
  if full then
    add (g elapsed_ms true ^ ",\"eval_ms\":" ^ g eval_ms true)
  else
    add (Printf.sprintf "%.0f" elapsed_ms);
  add ",\"parts\":{";
  add (String.concat "," (List.map (fun p -> part_json p full) parts));
  add "}";
  if full || lights > 0 then
    add (Printf.sprintf ",\"lights\":%d" lights);
  List.iter (fun (key, xs) ->
    if full || xs <> [] then
      add (",\"" ^ key ^ "\":["
           ^ String.concat "," (List.map quoted xs) ^ "]"))
    [("warnings", warnings); ("log", log); ("written", written)];
  if full || render <> "" then
    add (",\"render\":" ^ quoted render);
  add "}\n";
  Buffer.contents b

let error_json ~tag ~full ~elapsed_ms e =
  "{" ^ tag ^ "\"ok\":false,\"error\":" ^ quoted e
  ^ (if full then ",\"elapsed_ms\":" ^ g elapsed_ms true else "")
  ^ "}\n"

(* Parse our text report lines back into parts, for the JSON
   surface until blender_common hands structured reports:
   - name: F=6 WT=ok g=1 vol=1.0000 bbox=[..]..[..] *)
let part_of_report_line line =
  try
    let name =
      let d = String.index line ':' in
      String.trim (String.sub line 2 (d - 2)) in
    let field key =
      let pat = key ^ "=" in
      let i = ref 0 in
      let n = String.length line and m = String.length pat in
      let found = ref (-1) in
      while !i + m <= n && !found < 0 do
        if String.sub line !i m = pat then found := !i + m;
        incr i
      done;
      if !found < 0 then raise Not_found;
      let j = ref !found in
      while !j < n && line.[!j] <> ' ' do incr j done;
      String.sub line !found (!j - !found) in
    let bbox =
      let pat = "bbox=[" in
      let i = ref 0 in
      let n = String.length line and m = String.length pat in
      let found = ref (-1) in
      while !i + m <= n && !found < 0 do
        if String.sub line !i m = pat then found := !i + m;
        incr i
      done;
      if !found < 0 then raise Not_found;
      let rest = String.sub line !found (n - !found) in
      match String.split_on_char ']' rest with
      | a :: b :: _ ->
          let nums s =
            match List.map float_of_string
                    (String.split_on_char ','
                       (String.trim
                          (String.map (fun c ->
                             if c = '[' || c = '.' && false
                             then ' ' else c) s))) with
            | [x; y; z] -> (x, y, z)
            | _ -> raise Not_found in
          let b =
            if String.length b >= 3
            then String.sub b 3 (String.length b - 3) else b in
          (nums a, nums b)
      | _ -> raise Not_found in
    let genus =
      try int_of_string (field "g") with _ -> 0 in
    Some { name;
           faces = int_of_string (field "F");
           watertight = field "WT" = "ok";
           components = 1; genus;
           volume = float_of_string (field "vol");
           bbox_min = fst bbox; bbox_max = snd bbox;
           verts = 0; tris = 0; surface_area = 0.;
           material = "default";
           boundary_edges = 0; non_manifold_edges = 0;
           open_at = None }
  with _ -> None

let parts_of_report report =
  String.split_on_char '\n' report
  |> List.filter_map (fun l ->
       if starts_with l "- " then part_of_report_line l else None)
