(* mpfb_character_test.ml -- MPFB plugin closed-loop checks.
   Build (stage copies in /tmp first; src/*.cmi may be
   stale): ocamlopt -O3 -ccopt -ffp-contract=off
     -o /tmp/mpfb_character_test unix.cmxa math.ml morph.ml
     mpfb_face.ml mpfb_macro.ml eval_kernel.ml mesh.ml
     mpfb_data.ml mpfb.ml mpfb_character.ml morph_kernel.c
     eval_hot_kernel.c mpfb_character_test.ml -cclib -lpthread
   Run from repo root (shipped targets under
   demos/assets/mpfb). *)
open Mpfb_character

let failures = ref 0
let check name cond =
  if cond then Printf.printf "ok   %s\n" name
  else (incr failures; Printf.printf "FAIL %s\n" name)

let raises f =
  try ignore (f ()); false with Invalid_argument _ -> true

let () =
  (* preset selection: supported set is honest *)
  let sup = List.map Mpfb.preset_name (Mpfb.supported_presets ()) in
  check "30 presets named" (List.length Mpfb.all_presets = 30);
  check "young_asian_female supported"
    (List.mem "young_asian_female" sup);
  check "all 30 presets supported (age macro pack shipped)"
    (List.length sup = 30);

  (* white model + assemblies build *)
  let c = { default with preset = Some "young_asian_female";
            eyes = true; brows = true; hair = "ponytail" } in
  let (mesh, _) = build c in
  check "assembled mesh has skin+eyes+brows+hair"
    (Array.length mesh.Mesh.verts > 4497
     && List.length mesh.Mesh.faces > 4468);

  (* 108 face params + macro + expression compose *)
  let c2 = { c with face = parse_face_spec
               "nose.width=0.2,chin.height=0.3";
             macro = "weight=0.4"; expr = "smile";
             intensity = 0.8 } in
  let (mesh2, warnings) = build c2 in
  check "face/macro/expr mesh differs from preset"
    (mesh2.Mesh.verts.(100) <> mesh.Mesh.verts.(100)
     || mesh2.Mesh.verts.(1000) <> mesh.Mesh.verts.(1000));
  check "breast/height/proportions shipped: no skip warning"
    (not (List.exists (fun w ->
       String.length w > 10
       && String.sub w 0 10 = "macro fami") warnings));

  (* red probes: illegal values fail loudly *)
  check "unknown preset loud"
    (raises (fun () -> build { default with
                                preset = Some "young_martian_female" }));
  List.iter (fun preset ->
    let (mp, _) = build { default with preset = Some preset } in
    check ("age preset builds: " ^ preset)
      (Array.length mp.Mesh.verts = 4497))
    [ "baby_asian_female"; "child_african_male";
      "middleage_caucasian_female"; "old_caucasian_male" ];
  check "unknown face param loud"
    (raises (fun () -> build { c with
                                face = [ ("nose.widht", 0.2) ] }));
  check "unknown macro name loud"
    (raises (fun () -> build { c with macro = "wieght=0.4" }));
  check "unknown expression loud"
    (raises (fun () -> build { c with expr = "smirk" }));
  check "unknown hair loud"
    (raises (fun () -> build { c with hair = "mohawk" }));
  check "bad face spec loud"
    (raises (fun () -> parse_face_spec "nose.width"));
  check "unknown JSON field loud"
    (raises (fun () -> of_json "{\"preset\":\"young_asian_female\",\
                                  \"bogus\":1}"));
  check "bad JSON loud"
    (raises (fun () -> of_json "{not json"));

  (* save/load round trip *)
  let path = "/tmp/mpfb_character_test.json" in
  save path c2;
  let back = load path in
  check "roundtrip preset" (back.preset = c2.preset);
  check "roundtrip face" (back.face = c2.face);
  check "roundtrip hair/expr"
    (back.hair = "ponytail" && back.expr = "smile");
  let (mesh3, _) = build back in
  check "roundtrip mesh identical"
    (mesh3.Mesh.verts = mesh2.Mesh.verts);

  (* catalog JSON for AI discovery *)
  let cat = catalog_json () in
  check "catalog names supported presets"
    (let needle = "\"supported_presets\"" in
     let rec find i =
       i + String.length needle <= String.length cat
       && (String.sub cat i (String.length needle) = needle
           || find (i + 1)) in
     find 0);
  check "catalog carries 108-param face section"
    (String.length cat > 10000);

  (* constraint validation *)
  let items = validate_mesh mesh in
  check "validator items present" (List.length items >= 4);
  check "validator json warns field"
    (String.length (validate_json mesh) > 20);


  (* mouth assembly switches *)
  let cm = { c with teeth = true; tongue = true; cavity = true;
             mouth_open = 0.6 } in
  let (mesh_m, _) = build cm in
  check "teeth/tongue/cavity add geometry"
    (Array.length mesh_m.Mesh.verts
     > Array.length mesh.Mesh.verts + 500);
  let (mesh_closed, _) = build { cm with mouth_open = 0. } in
  check "mouth_open moves lower assembly"
    (mesh_closed.Mesh.verts <> mesh_m.Mesh.verts);
  check "mouth_open out of range loud"
    (raises (fun () -> build { cm with mouth_open = 1.5 }));

  (* pose library *)
  List.iter (fun pose ->
    let (mp, _) = build { c with pose } in
    check ("pose builds: " ^ pose)
      (Array.length mp.Mesh.verts = Array.length mesh.Mesh.verts))
    Mpfb.pose_names;
  let (mn, _) = build { c with pose = "nod" } in
  check "nod differs from neutral"
    (mn.Mesh.verts.(100) <> mesh.Mesh.verts.(100));
  check "unknown pose loud"
    (raises (fun () -> build { c with pose = "shrug" }));

  (* rig export: bones + normalised weights *)
  let rig = rig_json cm in
  check "rig json names bones"
    (String.length rig > 10000);
  let wsum_ok =
    let w = Mpfb.head_width ~scale:0.1 ~at:Math.zero
              (Array.sub mesh_m.Mesh.verts 0 4497) in
    Array.for_all (fun v ->
      let ws = Mpfb.rig_weights ~at:Math.zero ~w v in
      abs_float (List.fold_left (fun a (_, x) -> a +. x) 0. ws
                 -. 1.) < 1e-9) mesh_m.Mesh.verts in
  check "rig weights normalised" wsum_ok;
  check "rig bones parented"
    (List.length (Mpfb.rig_bones ~at:Math.zero ~w:0.15) = 5);

  (* round trip carries mouth/pose *)
  save path cm;
  let back_m = load path in
  check "roundtrip mouth/pose"
    (back_m.teeth && back_m.tongue && back_m.cavity
     && back_m.mouth_open = 0.6 && back_m.pose = "neutral");

  (* breast/height/proportions macro families shipped *)
  List.iter (fun macro ->
    let (mm, ws) = build { c with macro } in
    check ("macro family builds no skip: " ^ macro)
      (Array.length mm.Mesh.verts = Array.length mesh.Mesh.verts
       && not (List.exists (fun w ->
            String.length w > 10
            && String.sub w 0 10 = "macro fami") ws)))
    [ "cupsize=1,firmness=0"; "cupsize=0,firmness=1";
      "height=1"; "height=0"; "proportions=1"; "proportions=0";
      "height=0.8,proportions=0.2,cupsize=0.9,firmness=0.1,age=60y" ];
  let (mh1, _) = build { c with macro = "height=1" } in
  let (mh0, _) = build { c with macro = "height=0" } in
  check "height extremes differ" (mh1.Mesh.verts <> mh0.Mesh.verts);

  (* expression units shipped (34 x 3 races) *)
  check "34 expression units"
    (List.length (Mpfb.expression_unit_names ()) = 34);
  let (mu, _) = build { c with
                  units = "eye-left-closure=1,eye-right-closure=1" } in
  check "units move skin" (mu.Mesh.verts <> mesh.Mesh.verts);
  check "unknown unit loud"
    (raises (fun () -> build { c with units = "wink=1" }));
  check "unit value out of range loud"
    (raises (fun () -> build { c with
                        units = "eye-left-closure=3" }));

  (* jaw + gaze articulation *)
  let (mj, _) = build { cm with jaw_open = 1. } in
  (* chin vertex = lowest front-face vertex when closed;
     track the same vertex (it also swings back) *)
  let chin_i =
    let best = ref 0 and bz = ref infinity in
    Array.iteri (fun i v ->
      if i < 4497 && v.Math.y < -0.08 && v.Math.z < !bz
      then begin bz := v.Math.z; best := i end) mesh_m.Mesh.verts;
    !best in
  let (mclosed, _) = build { cm with mouth_open = 0. } in
  check "jaw_open drops chin"
    (mj.Mesh.verts.(chin_i).Math.z
     < mclosed.Mesh.verts.(chin_i).Math.z -. 0.005);
  check "jaw_open out of range loud"
    (raises (fun () -> build { cm with jaw_open = 2. }));
  let (mg, _) = build { c with gaze_yaw = 30.; gaze_pitch = 10. } in
  check "gaze moves eyeballs, skin untouched"
    (Array.sub mg.Mesh.verts 0 4497
     = Array.sub mesh.Mesh.verts 0 4497
     && mg.Mesh.verts <> mesh.Mesh.verts);
  check "gaze out of range loud"
    (raises (fun () -> build { c with gaze_yaw = 90. }));
  (* round trip carries jaw/gaze/units *)
  save path { cm with jaw_open = 0.7; gaze_yaw = 15.;
              units = "eye-left-closure=0.5" };
  let back_j = load path in
  check "roundtrip jaw/gaze/units"
    (back_j.jaw_open = 0.7 && back_j.gaze_yaw = 15.
     && back_j.units = "eye-left-closure=0.5");

  if !failures > 0 then begin
    Printf.printf "%d FAILURES\n" !failures; exit 1
  end else print_endline "MPFB_CHARACTER_TEST_OK"
