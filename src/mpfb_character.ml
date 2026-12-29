(* MPFB character: the plugin's usable closed loop.
   One character record drives everything: preset
   (age/race/sex) -> macro sliders -> 108 face params ->
   expression -> eye/brow/hair assembly switches ->
   diffuse slot, with save/load JSON and constraint
   validation.  AI callers use this through the pipe ops
   mpfb_face / load_character / save_character /
   mpfb_catalog / mpfb_validate (blender_common), or
   directly from OCaml.

   Character JSON (version 1), every field optional:
     {"version":1,"preset":"young_asian_female",
      "macro":"weight=0.4,age=25y",
      "face":{"nose.width":0.2,"mouth.smile":0.5},
      "expr":"smile","intensity":0.8,
      "eyes":true,"brows":true,"hair":"ponytail",
      "diffuse":"skin.png","roughness":0.6,
      "scale":0.1,"at":[0,0,0]}
   Unknown keys / bad types / unknown preset, face
   parameter, macro name, expression or hair style are
   loud errors, never silently ignored. *)

open Math

type character = {
  preset : string option;
  macro : string;               (* "" = preset sliders *)
  face : (string * float) list; (* 108-param assignments *)
  expr : string;                (* "" / "neutral" = none *)
  intensity : float;
  eyes : bool;
  brows : bool;
  hair : string;                (* none|cap|short|ponytail|long *)
  hairline : float;             (* -1..1, front hairline *)
  hair_density : float;         (* 0.25..3 root density *)
  hair_noise : float;           (* 0..1 groom perturbation *)
  hair_subdiv : int;            (* 1..3 ribbon subdivision *)
  brow_width : float;           (* 0.3..2.5 *)
  lash_length : float;          (* 0..2, 0 = no lashes *)
  teeth : bool; tongue : bool; cavity : bool;
  mouth_open : float;           (* 0..1 *)
  jaw_open : float;             (* 0..1, jaw articulation *)
  gaze_yaw : float;             (* degrees, +-45 *)
  gaze_pitch : float;           (* degrees, +-35 *)
  lid_close : float;            (* 0..1 blink articulation *)
  units : string;               (* expression units spec *)
  pose : string;                (* Mpfb.pose_names *)
  diffuse : string option;
  roughness : float;
  scale : float;
  at : v3;
}

let default = {
  preset = None; macro = ""; face = []; expr = "";
  intensity = 1.; eyes = false; brows = false;
  hair = "none"; hairline = 0.; hair_density = 1.;
  hair_noise = 0.3; hair_subdiv = 2; brow_width = 1.;
  lash_length = 1.; teeth = false; tongue = false;
  cavity = false; mouth_open = 0.; jaw_open = 0.;
  gaze_yaw = 0.; gaze_pitch = 0.; lid_close = 0.;
  units = "";
  pose = "neutral";
  diffuse = None; roughness = 0.6;
  scale = 0.1; at = zero;
}

let err fmt = Printf.ksprintf (fun s -> invalid_arg s) fmt

(* ---------- validation of the record itself ---------- *)

let check c =
  (match c.preset with
   | Some p -> ignore (Mpfb.preset_of_string p)
   | None -> ());
  if c.expr <> "" && not (List.mem c.expr Mpfb_macro.expression_names)
  then err "mpfb_character: unknown expression %s (have: %s)"
         c.expr (String.concat ", " Mpfb_macro.expression_names);
  if not (List.mem c.hair Mpfb.hair_styles) then
    err "mpfb_character: unknown hair style %s (want %s)"
      c.hair (String.concat ", " Mpfb.hair_styles);
  if not (List.mem c.pose Mpfb.pose_names) then
    err "mpfb_character: unknown pose %s (want %s)"
      c.pose (String.concat ", " Mpfb.pose_names);
  if not (c.hairline >= -1. && c.hairline <= 1.) then
    err "mpfb_character: hairline %g outside -1..1" c.hairline;
  if not (c.hair_density >= 0.25 && c.hair_density <= 3.) then
    err "mpfb_character: hair_density %g outside 0.25..3"
      c.hair_density;
  if not (c.hair_noise >= 0. && c.hair_noise <= 1.) then
    err "mpfb_character: hair_noise %g outside 0..1" c.hair_noise;
  if not (c.hair_subdiv >= 1 && c.hair_subdiv <= 3) then
    err "mpfb_character: hair_subdiv %d outside 1..3"
      c.hair_subdiv;
  if not (c.lid_close >= 0. && c.lid_close <= 1.) then
    err "mpfb_character: lid_close %g outside 0..1" c.lid_close;
  if not (c.brow_width >= 0.3 && c.brow_width <= 2.5) then
    err "mpfb_character: brow_width %g outside 0.3..2.5"
      c.brow_width;
  if not (c.lash_length >= 0. && c.lash_length <= 2.) then
    err "mpfb_character: lash_length %g outside 0..2"
      c.lash_length;
  if not (c.mouth_open >= 0. && c.mouth_open <= 1.) then
    err "mpfb_character: mouth_open %g outside 0..1" c.mouth_open;
  if not (c.jaw_open >= 0. && c.jaw_open <= 1.) then
    err "mpfb_character: jaw_open %g outside 0..1" c.jaw_open;
  if abs_float c.gaze_yaw > 45. || abs_float c.gaze_pitch > 35. then
    err "mpfb_character: gaze %g/%g outside +-45/+-35 deg"
      c.gaze_yaw c.gaze_pitch;
  if not (c.scale > 0.) then
    err "mpfb_character: scale must be positive";
  if not (c.intensity >= 0. && c.intensity <= 2.) then
    err "mpfb_character: intensity %g outside 0..2" c.intensity;
  if not (c.roughness >= 0. && c.roughness <= 1.) then
    err "mpfb_character: roughness %g outside 0..1" c.roughness;
  (* macro spec parses (unknown names loud) *)
  if String.trim c.macro <> "" then
    (try ignore (Mpfb_macro.parse_params c.macro)
     with Morph.Morph_error e -> err "mpfb_character: %s" e);
  c

(* face= spec string: "nose.width=0.2,mouth.smile=0.5" *)
let parse_face_spec spec =
  if String.trim spec = "" then []
  else
    String.split_on_char ',' spec
    |> List.map (fun part ->
         let part = String.trim part in
         match String.index_opt part '=' with
         | None ->
             err "mpfb_character: face item %S wants name=value" part
         | Some i ->
             let name = String.trim (String.sub part 0 i) in
             let vs = String.trim
                 (String.sub part (i + 1)
                    (String.length part - i - 1)) in
             (match float_of_string_opt vs with
              | Some v -> (name, v)
              | None ->
                  err "mpfb_character: face %s: bad number %S"
                    name vs))

(* ---------- build ---------- *)

(* Macro sliders for a character: preset sliders first,
   then the macro spec overrides individual sliders. *)
let macro_params c =
  let base = match c.preset with
    | Some p -> Mpfb.params_of_preset (Mpfb.preset_of_string p)
    | None -> Mpfb_macro.default_params in
  if String.trim c.macro = "" then base
  else begin
    (* parse onto a copy of base by reusing parse_params
       on each item: parse_params starts from defaults,
       so apply only the named sliders from its result *)
    let named =
      String.split_on_char ',' c.macro
      |> List.map (fun part ->
           match String.index_opt (String.trim part) '=' with
           | Some i -> String.trim (String.sub (String.trim part) 0 i)
           | None -> "") in
    let over =
      try Mpfb_macro.parse_params c.macro
      with Morph.Morph_error e -> err "mpfb_character: %s" e in
    let pick name get =
      if List.mem name named then get over else get base in
    Mpfb_macro.normalize
      { gender = pick "gender" (fun p -> p.Mpfb_macro.gender);
        age = pick "age" (fun p -> p.Mpfb_macro.age);
        muscle = pick "muscle" (fun p -> p.Mpfb_macro.muscle);
        weight = pick "weight" (fun p -> p.Mpfb_macro.weight);
        height = pick "height" (fun p -> p.Mpfb_macro.height);
        proportions =
          pick "proportions" (fun p -> p.Mpfb_macro.proportions);
        cupsize = pick "cupsize" (fun p -> p.Mpfb_macro.cupsize);
        firmness = pick "firmness" (fun p -> p.Mpfb_macro.firmness);
        african = pick "african" (fun p -> p.Mpfb_macro.african);
        asian = pick "asian" (fun p -> p.Mpfb_macro.asian);
        caucasian =
          pick "caucasian" (fun p -> p.Mpfb_macro.caucasian) }
  end

(* Build the mesh; returns (mesh, warnings).  Warnings
   cover clamped face values and missing expression
   detail targets -- surfaced, never hidden. *)
let build_with_uv c =
  let c = check c in
  let warnings = ref [] in
  let layers = ref [] in
  (* preset/macro layer: macro_offsets covers the preset
     sliders too, so preset alone and preset+macro take
     the same path *)
  if c.preset <> None || String.trim c.macro <> "" then begin
    let (off, ws) = Mpfb.macro_offsets (macro_params c) in
    warnings := ws @ !warnings;
    layers := off :: !layers
  end;
  if c.face <> [] then begin
    let (off, ws) = Mpfb.face_offsets c.face in
    warnings := ws @ !warnings;
    layers := off :: !layers
  end;
  if c.expr <> "" && c.expr <> "neutral" then begin
    let (off, missing) = Mpfb.expr_offsets c.expr c.intensity in
    if missing <> [] then
      warnings :=
        ("expression " ^ c.expr ^ ": detail targets not shipped: "
         ^ String.concat ", " missing) :: !warnings;
    layers := off :: !layers
  end;
  if String.trim c.units <> "" then begin
    let p = macro_params c in
    let total = p.Mpfb_macro.african +. p.Mpfb_macro.asian
                +. p.Mpfb_macro.caucasian in
    let races =
      if total <= 1e-9 then [ ("caucasian", 1.) ]
      else [ ("african", p.Mpfb_macro.african /. total);
             ("asian", p.Mpfb_macro.asian /. total);
             ("caucasian", p.Mpfb_macro.caucasian /. total) ] in
    layers := Mpfb.unit_offsets races c.units :: !layers
  end;
  let layers = !layers in
  let offsets i =
    List.fold_left (fun acc f -> add acc (f i)) zero layers in
  let jaw = max c.jaw_open
              (if c.pose = "jaw_open" then 0.8 else 0.) in
  let lid_close = max c.lid_close
                    (if c.pose = "blink" then 1. else 0.) in
  let gaze_yaw = c.gaze_yaw +. (match c.pose with
                   | "look_left" -> 30. | "look_right" -> -30.
                   | _ -> 0.) in
  let (mesh, face_uv) =
    Mpfb.face_with_uv ~scale:c.scale ~at:c.at ~eyes:c.eyes
      ~brows:c.brows ~hair:c.hair ~hairline:c.hairline
      ~hair_density:c.hair_density ~hair_noise:c.hair_noise
      ~hair_subdiv:c.hair_subdiv ~lid_close
      ~brow_width:c.brow_width ~lash_length:c.lash_length
      ~teeth:c.teeth
      ~tongue:c.tongue ~cavity:c.cavity
      ~mouth_open:c.mouth_open ~jaw_open:jaw
      ~gaze_yaw ~gaze_pitch:c.gaze_pitch ~offsets () in
  let mesh =
    if c.pose = "neutral" || c.pose = "jaw_open"
       || c.pose = "look_left" || c.pose = "look_right"
       || c.pose = "blink"
    then mesh
    else
      let skin = Array.sub mesh.Mesh.verts 0
                   (min 4497 (Array.length mesh.Mesh.verts)) in
      let w = Mpfb.head_width ~scale:c.scale ~at:c.at skin in
      Mpfb.apply_pose ~at:c.at ~w ~pose:c.pose mesh in
  ((mesh, face_uv), List.rev !warnings)

let build c =
  let ((mesh, _), warnings) = build_with_uv c in
  (mesh, warnings)

(* ---------- JSON save / load ---------- *)

let esc = Mpfb_face.json_escape

let to_json c =
  let c = check c in
  let b = Buffer.create 512 in
  Buffer.add_string b "{\"version\":1";
  (match c.preset with
   | Some p ->
       Buffer.add_string b
         (Printf.sprintf ",\"preset\":\"%s\"" (esc p))
   | None -> ());
  if c.macro <> "" then
    Buffer.add_string b
      (Printf.sprintf ",\"macro\":\"%s\"" (esc c.macro));
  if c.face <> [] then begin
    Buffer.add_string b ",\"face\":{";
    Buffer.add_string b
      (String.concat ","
         (List.map (fun (k, v) ->
            Printf.sprintf "\"%s\":%g" (esc k) v) c.face));
    Buffer.add_char b '}'
  end;
  if c.expr <> "" then
    Buffer.add_string b
      (Printf.sprintf ",\"expr\":\"%s\",\"intensity\":%g"
         (esc c.expr) c.intensity);
  Buffer.add_string b
    (Printf.sprintf
       ",\"eyes\":%b,\"brows\":%b,\"hair\":\"%s\",\"hairline\":%g,\
        \"hair_density\":%g,\"hair_noise\":%g,\"hair_subdiv\":%d,\
        \"brow_width\":%g,\"lash_length\":%g"
       c.eyes c.brows (esc c.hair) c.hairline
       c.hair_density c.hair_noise c.hair_subdiv
       c.brow_width c.lash_length);
  Buffer.add_string b
    (Printf.sprintf
       ",\"teeth\":%b,\"tongue\":%b,\"cavity\":%b,\
        \"mouth_open\":%g,\"pose\":\"%s\""
       c.teeth c.tongue c.cavity c.mouth_open (esc c.pose));
  if c.jaw_open <> 0. || c.gaze_yaw <> 0. || c.gaze_pitch <> 0.
     || c.lid_close <> 0. || c.units <> "" then
    Buffer.add_string b
      (Printf.sprintf
         ",\"jaw_open\":%g,\"gaze_yaw\":%g,\"gaze_pitch\":%g,\
          \"lid_close\":%g,\"units\":\"%s\""
         c.jaw_open c.gaze_yaw c.gaze_pitch c.lid_close
         (esc c.units));
  (match c.diffuse with
   | Some d ->
       Buffer.add_string b
         (Printf.sprintf ",\"diffuse\":\"%s\",\"roughness\":%g"
            (esc d) c.roughness)
   | None -> ());
  Buffer.add_string b
    (Printf.sprintf ",\"scale\":%g,\"at\":[%g,%g,%g]}"
       c.scale c.at.x c.at.y c.at.z);
  Buffer.contents b

(* Minimal JSON reader for character files: objects,
   arrays, strings, numbers, booleans, null.  Anything
   else is a loud error with the byte offset. *)
type json =
  | JObj of (string * json) list
  | JArr of json list
  | JStr of string
  | JNum of float
  | JBool of bool
  | JNull

let parse_json text =
  let n = String.length text and i = ref 0 in
  let fail msg = err "mpfb_character: JSON at byte %d: %s" !i msg in
  let skip () =
    while !i < n && (match text.[!i] with
                     | ' ' | '\t' | '\n' | '\r' -> true
                     | _ -> false) do incr i done in
  let rec value () =
    skip ();
    if !i >= n then fail "unexpected end";
    match text.[!i] with
    | '{' -> incr i; obj []
    | '[' -> incr i; arr []
    | '"' -> JStr (str ())
    | 't' -> lit "true" (JBool true)
    | 'f' -> lit "false" (JBool false)
    | 'n' -> lit "null" JNull
    | '-' | '0' .. '9' -> num ()
    | c -> fail (Printf.sprintf "unexpected %c" c)
  and lit word v =
    let m = String.length word in
    if !i + m > n || String.sub text !i m <> word
    then fail ("expected " ^ word);
    i := !i + m; v
  and str () =
    incr i;
    let b = Buffer.create 32 in
    let rec go () =
      if !i >= n then fail "unterminated string";
      match text.[!i] with
      | '"' -> incr i
      | '\\' ->
          incr i;
          if !i >= n then fail "unterminated escape";
          (match text.[!i] with
           | '"' -> Buffer.add_char b '"'
           | '\\' -> Buffer.add_char b '\\'
           | '/' -> Buffer.add_char b '/'
           | 'n' -> Buffer.add_char b '\n'
           | 't' -> Buffer.add_char b '\t'
           | 'r' -> Buffer.add_char b '\r'
           | 'b' -> Buffer.add_char b '\b'
           | 'f' -> Buffer.add_char b '\012'
           | 'u' ->
               if !i + 4 >= n then fail "bad \\u escape";
               let hex = String.sub text (!i + 1) 4 in
               (match int_of_string_opt ("0x" ^ hex) with
                | Some code when code < 128 ->
                    Buffer.add_char b (Char.chr code)
                | _ -> fail "only ASCII \\u escapes supported");
               i := !i + 4
           | c -> fail (Printf.sprintf "bad escape \\%c" c));
          incr i; go ()
      | c -> Buffer.add_char b c; incr i; go () in
    go (); Buffer.contents b
  and num () =
    let start = !i in
    while !i < n && (match text.[!i] with
                     | '-' | '+' | '.' | 'e' | 'E' | '0' .. '9' -> true
                     | _ -> false) do incr i done;
    let s = String.sub text start (!i - start) in
    match float_of_string_opt s with
    | Some f -> JNum f
    | None -> fail ("bad number " ^ s)
  and obj acc =
    skip ();
    if !i < n && text.[!i] = '}' then (incr i; JObj (List.rev acc))
    else begin
      skip ();
      if !i >= n || text.[!i] <> '"' then fail "expected object key";
      let k = str () in
      skip ();
      if !i >= n || text.[!i] <> ':' then fail "expected ':'";
      incr i;
      let v = value () in
      skip ();
      if !i < n && text.[!i] = ',' then (incr i; obj ((k, v) :: acc))
      else if !i < n && text.[!i] = '}' then
        (incr i; JObj (List.rev ((k, v) :: acc)))
      else fail "expected ',' or '}'"
    end
  and arr acc =
    skip ();
    if !i < n && text.[!i] = ']' then (incr i; JArr (List.rev acc))
    else begin
      let v = value () in
      skip ();
      if !i < n && text.[!i] = ',' then (incr i; arr (v :: acc))
      else if !i < n && text.[!i] = ']' then
        (incr i; JArr (List.rev (v :: acc)))
      else fail "expected ',' or ']'"
    end in
  let v = value () in
  skip ();
  if !i <> n then fail "trailing content";
  v

let of_json text =
  match parse_json text with
  | JObj fields ->
      let c = ref default in
      List.iter (fun (k, v) ->
        let bad () =
          err "mpfb_character: field %s has the wrong type" k in
        match k, v with
        | "version", JNum 1. -> ()
        | "version", JNum v ->
            err "mpfb_character: unsupported version %g (want 1)" v
        | "preset", JStr s -> c := { !c with preset = Some s }
        | "preset", JNull -> c := { !c with preset = None }
        | "macro", JStr s -> c := { !c with macro = s }
        | "face", JObj assigns ->
            c := { !c with face =
                     List.map (fun (name, v) ->
                       match v with
                       | JNum x -> (name, x)
                       | _ -> err
                           "mpfb_character: face.%s must be a number"
                           name) assigns }
        | "expr", JStr s -> c := { !c with expr = s }
        | "intensity", JNum x -> c := { !c with intensity = x }
        | "eyes", JBool b -> c := { !c with eyes = b }
        | "brows", JBool b -> c := { !c with brows = b }
        | "hair", JStr s -> c := { !c with hair = s }
        | "hairline", JNum x -> c := { !c with hairline = x }
        | "hair_density", JNum x ->
            c := { !c with hair_density = x }
        | "hair_noise", JNum x -> c := { !c with hair_noise = x }
        | "hair_subdiv", JNum x ->
            c := { !c with hair_subdiv = int_of_float x }
        | "brow_width", JNum x -> c := { !c with brow_width = x }
        | "lash_length", JNum x ->
            c := { !c with lash_length = x }
        | "teeth", JBool b -> c := { !c with teeth = b }
        | "tongue", JBool b -> c := { !c with tongue = b }
        | "cavity", JBool b -> c := { !c with cavity = b }
        | "mouth_open", JNum x -> c := { !c with mouth_open = x }
        | "jaw_open", JNum x -> c := { !c with jaw_open = x }
        | "gaze_yaw", JNum x -> c := { !c with gaze_yaw = x }
        | "gaze_pitch", JNum x -> c := { !c with gaze_pitch = x }
        | "lid_close", JNum x -> c := { !c with lid_close = x }
        | "units", JStr s -> c := { !c with units = s }
        | "pose", JStr s -> c := { !c with pose = s }
        | "diffuse", JStr s -> c := { !c with diffuse = Some s }
        | "diffuse", JNull -> c := { !c with diffuse = None }
        | "roughness", JNum x -> c := { !c with roughness = x }
        | "scale", JNum x -> c := { !c with scale = x }
        | "at", JArr [JNum x; JNum y; JNum z] ->
            c := { !c with at = v3 x y z }
        | ("version" | "preset" | "macro" | "face" | "expr"
          | "intensity" | "eyes" | "brows" | "hair" | "hairline"
          | "hair_density" | "hair_noise" | "hair_subdiv"
          | "brow_width" | "lash_length" | "teeth"
          | "tongue" | "cavity" | "mouth_open" | "pose"
          | "jaw_open" | "gaze_yaw" | "gaze_pitch" | "lid_close"
          | "units"
          | "diffuse"
          | "roughness" | "scale" | "at"), _ -> bad ()
        | _ -> err "mpfb_character: unknown field %s" k) fields;
      check !c
  | _ -> err "mpfb_character: character file must be a JSON object"

let save path c =
  let oc = open_out path in
  output_string oc (to_json c);
  output_char oc '\n';
  close_out oc

let load path =
  let ic =
    try open_in path
    with Sys_error e -> err "mpfb_character: cannot load %s: %s" path e in
  let text = really_input_string ic (in_channel_length ic) in
  close_in ic;
  of_json text

(* ---------- catalog for AI discovery ---------- *)

let catalog_json () =
  let root = Filename.concat (Mpfb.assets_root ()) "targets" in
  let face_json =
    match Mpfb_face.scan root with
    | Ok cat -> Mpfb_face.catalog_json cat
    | Error e -> err "%s" e in
  Printf.sprintf
    "{\"interface\":\"mpfb_character\",\"version\":1,\
     \"presets\":[%s],\"supported_presets\":[%s],\
     \"macro\":[\"gender\",\"age\",\"muscle\",\
     \"weight\",\"height\",\"proportions\",\"cupsize\",\
     \"firmness\",\"african\",\"asian\",\"caucasian\"],\
     \"expressions\":[%s],\"hair\":[%s],\
     \"assembly\":[\"eyes\",\"brows\",\"hair\",\"teeth\",\
     \"tongue\",\"cavity\"],\"poses\":[%s],\
     \"expression_units\":[%s],\
     \"articulation\":[\"jaw_open\",\"gaze_yaw\",\"gaze_pitch\",\"lid_close\"],\
     \"hairline\":\"-1..1\",\"hair_density\":\"0.25..3\",\
     \"hair_noise\":\"0..1\",\"hair_subdiv\":\"1..3\",\
     \"brow_width\":\"0.3..2.5\",\
     \"lash_length\":\"0..2\",\"lid_close\":\"0..1\",\
     \"uv\":\"skin makehuman-true-uv seam-resolved; assemblies parametric (strand u-across v-along, eyeball spherical + iris disc, teeth arch-arc-length, tongue longitudinal/across, cavity ring)\",\
     \"mouth\":\"cc0 helper teeth/tongue + parametric oral cavity (palate/cheek/throat)\",\
     \"rig_weights\":\"cc0 standard-rig skin weights; jaw/gaze linear-blend skinned\",\
     \"face\":%s}"
    (String.concat ","
       (List.map (fun p ->
          Printf.sprintf "\"%s\"" (Mpfb.preset_name p))
          Mpfb.all_presets))
    (String.concat ","
       (List.map (fun p ->
          Printf.sprintf "\"%s\"" (Mpfb.preset_name p))
          (Mpfb.supported_presets ())))
    (String.concat ","
       (List.map (Printf.sprintf "\"%s\"")
          Mpfb_macro.expression_names))
    (String.concat ","
       (List.map (Printf.sprintf "\"%s\"") Mpfb.hair_styles))
    (String.concat ","
       (List.map (Printf.sprintf "\"%s\"") Mpfb.pose_names))
    (String.concat ","
       (List.map (Printf.sprintf "\"%s\"")
          (Mpfb.expression_unit_names ())))
    face_json

(* ---------- constraint validation on a built mesh ----------
   OCaml-side subset of bench/head2/validate_morph.py:
   proportions, symmetry, chin/neck separation and mesh
   sanity, each item measured + target + warn.  The
   Python validator remains the full 76-item referee;
   this is the in-plugin gate an AI call can run. *)

type check_item = {
  name : string; measured : float; target : string; warn : bool;
}

let validate_mesh (m : Mesh.mesh) =
  let verts = m.Mesh.verts in
  let items = ref [] in
  let add name measured target warn =
    items := { name; measured; target; warn } :: !items in
  if Array.length verts = 0 then
    [ { name = "nonempty"; measured = 0.; target = ">0 verts";
        warn = true } ]
  else begin
    let lo = ref verts.(0) and hi = ref verts.(0) in
    Array.iter (fun v ->
      lo := v3 (min !lo.x v.x) (min !lo.y v.y) (min !lo.z v.z);
      hi := v3 (max !hi.x v.x) (max !hi.y v.y) (max !hi.z v.z))
      verts;
    let lo = !lo and hi = !hi in
    let w = hi.x -. lo.x and h = hi.z -. lo.z in
    (* head width: temple band, as in Mpfb.head_width but
       scale-free -- use the top 40% of the bbox height
       band below the crown, shoulders excluded by
       taking the 90th percentile |x| there *)
    let band =
      Array.to_list verts
      |> List.filter (fun v ->
           v.z > hi.z -. 0.45 *. h && v.z < hi.z -. 0.08 *. h)
      |> List.map (fun v -> abs_float v.x)
      |> List.sort compare in
    let head_w =
      match band with
      | [] -> w
      | _ ->
          2. *. List.nth band
                  (min (List.length band - 1)
                     (int_of_float (0.9 *. float_of_int
                                      (List.length band)))) in
    add "head_width_m" head_w "0.10..0.22"
      (head_w < 0.10 || head_w > 0.22);
    (* symmetry: mirror RMS via a coarse spatial hash *)
    let cell = 0.01 in
    let grid : (int * int * int, v3 list) Hashtbl.t =
      Hashtbl.create 4096 in
    let key v =
      (int_of_float (floor (v.x /. cell)),
       int_of_float (floor (v.y /. cell)),
       int_of_float (floor (v.z /. cell))) in
    Array.iter (fun v ->
      let k = key v in
      Hashtbl.replace grid k
        (v :: (match Hashtbl.find_opt grid k with
               | Some l -> l | None -> []))) verts;
    let cx = (lo.x +. hi.x) /. 2. in
    let sum = ref 0. and cnt = ref 0 in
    Array.iter (fun v ->
      if v.x > cx then begin
        let mirror = v3 (2. *. cx -. v.x) v.y v.z in
        let (kx, ky, kz) = key mirror in
        let best = ref infinity in
        for dx = -1 to 1 do for dy = -1 to 1 do
          for dz = -1 to 1 do
            match Hashtbl.find_opt grid (kx + dx, ky + dy, kz + dz)
            with
            | Some l ->
                List.iter (fun u ->
                  let d = len (sub u mirror) in
                  if d < !best then best := d) l
            | None -> ()
          done done done;
        if !best < infinity then begin
          sum := !sum +. !best *. !best; incr cnt
        end
      end) verts;
    let sym_rms =
      if !cnt = 0 then 0. else sqrt (!sum /. float_of_int !cnt) in
    add "symmetry_rms_m" sym_rms "<=0.004" (sym_rms > 0.004);
    (* chin/neck separation: width profile must narrow
       between jaw and shoulders (fusion = no neck waist) *)
    let width_at z0 z1 =
      let xmax = ref 0. in
      Array.iter (fun v ->
        if v.z >= z0 && v.z < z1 then
          xmax := max !xmax (abs_float (v.x -. cx))) verts;
      2. *. !xmax in
    (* jaw band above, neck waist below it, shoulders
       (bottom flare) excluded from both *)
    let jaw_w = width_at (lo.z +. 0.45 *. h) (lo.z +. 0.72 *. h) in
    let neck_w =
      let best = ref infinity in
      for i = 0 to 9 do
        let z0 = lo.z +. (0.24 +. 0.021 *. float_of_int i) *. h in
        let w = width_at z0 (z0 +. 0.021 *. h) in
        if w > 0. && w < !best then best := w
      done;
      if !best = infinity then jaw_w else !best in
    let ratio = if jaw_w > 0. then neck_w /. jaw_w else 1. in
    add "chin_neck_fusion_warn" ratio "neck/jaw < 0.95"
      (ratio >= 0.95);
    (* mesh sanity *)
    let boundary = ref 0 in
    let edges : (int * int, int) Hashtbl.t = Hashtbl.create 8192 in
    List.iter (fun f ->
      let rec go = function
        | a :: (b :: _ as rest) ->
            let k = if a < b then (a, b) else (b, a) in
            Hashtbl.replace edges k
              (1 + (match Hashtbl.find_opt edges k with
                    | Some n -> n | None -> 0));
            go rest
        | [a] ->
            (match f with
             | b :: _ ->
                 let k = if a < b then (a, b) else (b, a) in
                 Hashtbl.replace edges k
                   (1 + (match Hashtbl.find_opt edges k with
                         | Some n -> n | None -> 0))
             | [] -> ())
        | [] -> () in
      go f) m.Mesh.faces;
    Hashtbl.iter (fun _ n -> if n = 1 then incr boundary) edges;
    add "boundary_edges" (float_of_int !boundary)
      "reported (head cut is open)" false;
    List.rev !items
  end

let validate_json m =
  let items = validate_mesh m in
  let warns = List.length (List.filter (fun i -> i.warn) items) in
  Printf.sprintf "{\"warns\":%d,\"items\":[%s]}" warns
    (String.concat ","
       (List.map (fun i ->
          Printf.sprintf
            "{\"name\":\"%s\",\"measured\":%g,\"target\":\"%s\",\
             \"warn\":%b}"
            (esc i.name) i.measured (esc i.target) i.warn) items))

(* ---------- rig export: bones + per-vertex weights ---------- *)

let rig_json c =
  let (mesh, _) = build { c with pose = "neutral" } in
  let skin = Array.sub mesh.Mesh.verts 0
               (min 4497 (Array.length mesh.Mesh.verts)) in
  let w = Mpfb.head_width ~scale:c.scale ~at:c.at skin in
  if w <= 0. then err "mpfb_character: cannot measure head width";
  let bones = Mpfb.rig_bones ~at:c.at ~w in
  let bone_json b =
    Printf.sprintf
      "{\"name\":\"%s\",\"parent\":%s,\"head\":[%g,%g,%g],\"tail\":[%g,%g,%g]}"
      (esc b.Mpfb.bname)
      (match b.Mpfb.parent with
       | Some p -> Printf.sprintf "\"%s\"" (esc p)
       | None -> "null")
      b.Mpfb.head_pos.x b.Mpfb.head_pos.y b.Mpfb.head_pos.z
      b.Mpfb.tail_pos.x b.Mpfb.tail_pos.y b.Mpfb.tail_pos.z in
  let weights =
    Array.mapi (fun i v ->
      (if i < 4497 then Mpfb.rig_weights_index i
       else Mpfb.rig_weights ~at:c.at ~w v)
      |> List.filter (fun (_, x) -> x > 0.001)
      |> List.map (fun (n, x) ->
           Printf.sprintf "[\"%s\",%g]" (esc n) x)
      |> String.concat ","
      |> Printf.sprintf "[%s]") mesh.Mesh.verts in
  Printf.sprintf
    "{\"interface\":\"mpfb_rig\",\"version\":1,\"verts\":%d,\
     \"bones\":[%s],\"weights\":[%s]}"
    (Array.length mesh.Mesh.verts)
    (String.concat "," (List.map bone_json bones))
    (String.concat "," (Array.to_list weights))

(* ---------- OBJ export with UV ----------
   Every face carries face-corner UVs (vt + f v/vt):
   skin = real MakeHuman layout, assemblies = their
   parametric UV.  When the character names a diffuse,
   an mtllib/usemtl pair is emitted and the .mtl
   written beside the .obj. *)
let export_obj path c =
  let ((mesh, face_uv), warnings) = build_with_uv c in
  let oc = open_out path in
  Printf.fprintf oc "# ocbl MPFB character\n";
  (match c.diffuse with
   | Some d ->
       let mtl_path =
         (try Filename.chop_extension path
          with Invalid_argument _ -> path) ^ ".mtl" in
       let mc = open_out mtl_path in
       Printf.fprintf mc
         "newmtl skin\nKd 1 1 1\nmap_Kd %s\n" d;
       close_out mc;
       Printf.fprintf oc "mtllib %s\nusemtl skin\n"
         (Filename.basename mtl_path)
   | None -> ());
  Array.iter (fun v ->
    Printf.fprintf oc "v %.6f %.6f %.6f\n" v.x v.y v.z)
    mesh.Mesh.verts;
  List.iter (fun uvs ->
    List.iter (fun (u, v) ->
      Printf.fprintf oc "vt %.6f %.6f\n" u v) uvs) face_uv;
  let vt_base = ref 1 in
  List.iter (fun f ->
    Printf.fprintf oc "f";
    List.iteri (fun ci vi ->
      Printf.fprintf oc " %d/%d" (vi + 1) (!vt_base + ci)) f;
    Printf.fprintf oc "\n";
    vt_base := !vt_base + List.length f) mesh.Mesh.faces;
  close_out oc;
  warnings
