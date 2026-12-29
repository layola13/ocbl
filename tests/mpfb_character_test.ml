(* mpfb_character_test.ml -- MPFB plugin closed-loop checks.
   Build (stage copies in /tmp first; src/*.cmi may be
   stale): ocamlopt -O3 -ccopt -ffp-contract=off
     -o /tmp/mpfb_character_test unix.cmxa math.ml morph.ml
     mpfb_face.ml mpfb_macro.ml eval_kernel.ml mesh.ml
     mpfb_data.ml mpfb_aux_data.ml mpfb.ml mpfb_character.ml
     num.ml rig.ml export.ml morph_kernel.c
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
  (* chin = lowest front vertex carrying jaw weight
     (rig skinning: weight-0 neck skin must not move) *)
  let chin_i =
    let best = ref 0 and bz = ref infinity in
    Array.iteri (fun i v ->
      let wj = if i >= 4497 then 0.
               else match List.assoc_opt "jaw"
                            (Mpfb.rig_weights_index i) with
                    | Some x -> x | None -> 0. in
      if i < 4497 && wj > 0.3 && v.Math.y < -0.05
         && v.Math.z < !bz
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

  (* true UV: face-corner layout, seams, non-cylindrical *)
  let face_uv = Mpfb.skin_face_uv () in
  check "skin face UV count = skin faces"
    (List.length face_uv = 4468
     && List.for_all (fun uvs -> List.length uvs = 4) face_uv);
  check "UVs inside 0..1"
    (List.for_all (List.for_all (fun (u, v) ->
       u >= 0. && u <= 1. && v >= 0. && v <= 1.)) face_uv);
  let seam_corners =
    let primary = Mpfb.skin_uv () in
    let n = ref 0 in
    List.iteri (fun fi uvs ->
      let f = List.nth (Mpfb.base_faces ()) fi in
      List.iter2 (fun vi uv ->
        if uv <> primary.(vi) then incr n) f uvs) face_uv;
    !n in
  check "seam corners resolved (376 overrides)"
    (seam_corners = 376);
  (* nose tip (frontmost skin vertex) true UV sits in the
     face island, far from where a cylindrical unwrap of
     its azimuth/height would put the crown/back; and two
     vertices at the same azimuth but different anatomy
     (forehead vs chin) get very different v *)
  let skin = Array.sub mesh.Mesh.verts 0 4497 in
  let nose_i =
    let best = ref 0 and by = ref infinity in
    Array.iteri (fun i v ->
      if v.Math.y < !by then begin by := v.Math.y; best := i end)
      skin;
    !best in
  let (nu, nv_) = (Mpfb.skin_uv ()).(nose_i) in
  check "nose tip UV in face island"
    (nu > 0.75 && nu < 0.95 && nv_ > 0.3 && nv_ < 0.7);
  (* diffuse sampling at true UV: gradient image, nose
     colour follows its UV, not its cylindrical angle *)
  let img = Array.init (64 * 64 * 3) (fun i ->
    let px = i / 3 in
    match i mod 3 with
    | 0 -> float_of_int (px mod 64) /. 63.
    | 1 -> float_of_int (px / 64) /. 63.
    | _ -> 0.) in
  let (r, g, _) = Mpfb.diffuse_sample img ~w:64 ~h:64 nu nv_ in
  check "diffuse sample follows true UV"
    (abs_float (r -. nu) < 0.03
     && abs_float (g -. (1. -. nv_)) < 0.03);
  check "diffuse bad buffer loud"
    (raises (fun () ->
       Mpfb.diffuse_sample [||] ~w:4 ~h:4 0.5 0.5));
  (* OBJ export carries vt *)
  let obj_path = "/tmp/mpfb_export_test.obj" in
  ignore (export_obj obj_path
            { cm with diffuse = Some "skin.png" });
  let obj_text =
    let ic = open_in obj_path in
    let t = really_input_string ic (in_channel_length ic) in
    close_in ic; t in
  let count_prefix p =
    String.split_on_char '\n' obj_text
    |> List.filter (fun l ->
         String.length l >= String.length p
         && String.sub l 0 (String.length p) = p)
    |> List.length in
  check "OBJ export vt + f v/vt (all faces)"
    (count_prefix "vt "
     = List.fold_left (fun a f -> a + List.length f) 0
         mesh_m.Mesh.faces
     && count_prefix "usemtl" = 1);

  (* real helper teeth/tongue: jaw separation *)
  let mouth_only open_ =
    let (mm, _) = build { default with
                          preset = Some "young_asian_female";
                          teeth = true; tongue = true;
                          mouth_open = open_ } in
    mm.Mesh.verts in
  let closed_v = mouth_only 0. and open_v = mouth_only 1. in
  (* layout: skin 4497, upper 68, lower 68, tongue 226 *)
  check "helper vertex counts (68/68/226)"
    (Array.length closed_v = 4497 + 68 + 68 + 226);
  let zmin vs a b =
    let m = ref infinity in
    for i = a to b - 1 do m := min !m vs.(i).Math.z done; !m in
  let zmax vs a b =
    let m = ref neg_infinity in
    for i = a to b - 1 do m := max !m vs.(i).Math.z done; !m in
  check "upper teeth rigid under jaw"
    (Array.sub closed_v 4497 68 = Array.sub open_v 4497 68);
  check "mouth_open separates lower teeth downward"
    (zmin open_v (4497 + 68) (4497 + 136)
     < zmin closed_v (4497 + 68) (4497 + 136) -. 0.01
     && zmax open_v (4497 + 68) (4497 + 136)
        < zmax closed_v (4497 + 68) (4497 + 136));
  let zmean vs a b =
    let s = ref 0. in
    for i = a to b - 1 do s := !s +. vs.(i).Math.z done;
    !s /. float_of_int (b - a) in
  check "tongue follows jaw"
    (zmean open_v (4497 + 136) (4497 + 362)
     < zmean closed_v (4497 + 136) (4497 + 362) -. 0.003);

  (* rig weights: real CC0, anatomical zones *)
  let jaw_verts = ref 0 and jaw_high = ref 0 in
  let eye_verts = ref 0 in
  for i = 0 to 4496 do
    let ws = Mpfb.rig_weights_index i in
    let get n = match List.assoc_opt n ws with
      | Some x -> x | None -> 0. in
    if get "jaw" > 0.01 then begin
      incr jaw_verts;
      (* jaw-weighted skin must be lower face, not crown *)
      if skin.(i).Math.z > 0.05 then incr jaw_high
    end;
    if get "eye_l" > 0.01 || get "eye_r" > 0.01 then
      incr eye_verts
  done;
  check "jaw weights exist on lower face only"
    (!jaw_verts > 100 && !jaw_high = 0);
  check "eye weights exist in sockets" (!eye_verts > 10);
  check "skin rig weights normalised (real)"
    (Array.for_all (fun i ->
       let ws = Mpfb.rig_weights_index i in
       abs_float (List.fold_left (fun a (_, x) -> a +. x)
                    0. ws -. 1.) < 1e-9)
       (Array.init 4497 (fun i -> i)));
  check "rig index out of range loud"
    (raises (fun () -> Mpfb.rig_weights_index 4497));

  (* hair direction field: long hangs below cap, ponytail
     bends down the back, hairline raises the front *)
  let hair_extent style hairline =
    let (mh, _) = build { c with hair = style; hairline } in
    let vs = mh.Mesh.verts in
    let n = Array.length vs in
    (* hair is appended last; use whole-mesh lowest z of
       verts beyond skin+eyes+brows *)
    let lo = ref infinity and front_lo = ref infinity in
    for i = 4497 to n - 1 do
      lo := min !lo vs.(i).Math.z;
      if vs.(i).Math.y < -0.06 then
        front_lo := min !front_lo vs.(i).Math.z
    done;
    (!lo, !front_lo, n) in
  let (cap_lo, _, _) = hair_extent "cap" 0. in
  let (long_lo, _, _) = hair_extent "long" 0. in
  let (pony_lo, _, _) = hair_extent "ponytail" 0. in
  check "long hair hangs below cap" (long_lo < cap_lo -. 0.05);
  check "ponytail reaches down the back"
    (pony_lo < cap_lo -. 0.10);
  (* forehead coverage: hair verts in the front-centre
     band; a raised hairline covers less forehead *)
  let forehead_cover hairline =
    let (mh, _) = build { c with hair = "cap"; hairline } in
    let vs = mh.Mesh.verts in
    let n = ref 0 in
    for i = 4497 to Array.length vs - 1 do
      let v = vs.(i) in
      if v.Math.y < -0.055 && abs_float v.Math.x < 0.035
         && v.Math.z > 0.0 && v.Math.z < 0.07 then incr n
    done;
    !n in
  check "hairline raises front hair (less forehead cover)"
    (forehead_cover 1. < forehead_cover (-1.));
  check "hairline out of range loud"
    (raises (fun () -> build { c with hairline = 2. }));
  save path { c with hair = "long"; hairline = 0.5 };
  let back_h = load path in
  check "roundtrip hair/hairline"
    (back_h.hair = "long" && back_h.hairline = 0.5);


  (* assembly UV: every face carries UV, in 0..1 *)
  let full = { c with teeth = true; tongue = true;
               cavity = true; mouth_open = 0.5 } in
  let ((mf, fuv), _) = build_with_uv full in
  check "face UV covers every face"
    (List.length fuv = List.length mf.Mesh.faces
     && List.for_all2 (fun f uvs ->
          List.length f = List.length uvs) mf.Mesh.faces fuv);
  check "assembly UVs inside 0..1"
    (List.for_all (List.for_all (fun (u, v) ->
       u >= -1e-9 && u <= 1.000001
       && v >= -1e-9 && v <= 1.000001)) fuv);
  (* strand UV convention: some assembly face has
     u in {0,1} and v spanning a strand segment *)
  check "strand UV u-across v-along present"
    (List.exists (fun uvs ->
       List.exists (fun (u, _) -> u = 0.) uvs
       && List.exists (fun (u, _) -> u = 1.) uvs
       && List.exists (fun (_, v) -> v > 0. && v < 1.) uvs)
       (List.filteri (fun i _ -> i >= 4468) fuv));
  (* eyeball spherical UV: front pole v=1 exists in
     assembly UVs, iris centre (0.5,0.5) present *)
  check "eyeball spherical + iris disc UV"
    (let asm = List.filteri (fun i _ -> i >= 4468) fuv in
     List.exists (List.exists (fun (_, v) -> v = 1.)) asm
     && List.exists (List.exists
          (fun (u, v) -> u = 0.5 && v = 0.5)) asm);

  (* oral cavity surface: palate above floor, throat
     behind teeth, floor follows jaw, palate stays *)
  let cav_only open_ =
    let (mm, _) = build { default with
                          preset = Some "young_asian_female";
                          cavity = true; mouth_open = open_ } in
    Array.sub mm.Mesh.verts 4497
      (Array.length mm.Mesh.verts - 4497) in
  let cav0 = cav_only 0. and cav1 = cav_only 1. in
  check "cavity ring geometry (8 rings x 28)"
    (Array.length cav0 = 224);
  let czmax vs = Array.fold_left (fun a v -> max a v.Math.z)
                   neg_infinity vs in
  let czmin vs = Array.fold_left (fun a v -> min a v.Math.z)
                   infinity vs in
  let cymax vs = Array.fold_left (fun a v -> max a v.Math.y)
                   neg_infinity vs in
  let cymin vs = Array.fold_left (fun a v -> min a v.Math.y)
                   infinity vs in
  check "cavity palate above floor, throat behind lips"
    (czmax cav0 > czmin cav0 +. 0.02
     && cymax cav0 > cymin cav0 +. 0.05
     && cymin cav0 > -0.16);
  check "cavity floor follows jaw, palate stays"
    (czmin cav1 < czmin cav0 -. 0.005
     && abs_float (czmax cav1 -. czmax cav0) < 0.002);

  (* rig skinning: weight-0 bit-identical, differential
     vs analytic falloff bounded, chin drops *)
  let (mskin0, _) = build { default with
                            preset = Some "young_asian_female" } in
  let skin0 = mskin0.Mesh.verts in
  let w_head = Mpfb.head_width ~scale:0.1 ~at:Math.zero skin0 in
  let rigged = Mpfb.jaw_skin_rig ~at:Math.zero ~w:w_head
                 ~jaw:1. skin0 in
  let analytic = Mpfb.jaw_skin_analytic ~at:Math.zero
                   ~w:w_head ~jaw:1. skin0 in
  let w0_identical = ref true and moved = ref 0 in
  let diff2 = ref 0. in
  for i = 0 to 4496 do
    let wj = match List.assoc_opt "jaw"
                     (Mpfb.rig_weights_index i) with
             | Some x -> x | None -> 0. in
    if wj = 0. && rigged.(i) <> skin0.(i) then
      w0_identical := false;
    if rigged.(i) <> skin0.(i) then incr moved;
    let d = Math.len (Math.sub rigged.(i) analytic.(i)) in
    diff2 := !diff2 +. d *. d
  done;
  check "jaw skinning weight-0 bit-identical" !w0_identical;
  check "jaw skinning moves lower face" (!moved > 100);
  check "rig vs analytic jaw RMS bounded"
    (sqrt (!diff2 /. 4497.) < 0.01);
  (* gaze: lids/lashes (head-weighted) do not follow;
     eyeball verts move, skin untouched (checked above) *)
  let (mg0, _) = build { default with
                         preset = Some "young_asian_female";
                         eyes = true } in
  let (mg1, _) = build { default with
                         preset = Some "young_asian_female";
                         eyes = true; gaze_yaw = 40. } in
  check "gaze moves eyeball assembly"
    (mg0.Mesh.verts <> mg1.Mesh.verts
     && Array.sub mg0.Mesh.verts 0 4497
        = Array.sub mg1.Mesh.verts 0 4497);

  (* brow strands + lashes params *)
  let (mb1, _) = build { c with brow_width = 0.5 } in
  let (mb2, _) = build { c with brow_width = 2. } in
  check "brow_width changes brow geometry"
    (mb1.Mesh.verts <> mb2.Mesh.verts);
  check "brow_width out of range loud"
    (raises (fun () -> build { c with brow_width = 5. }));
  let (ml0, _) = build { c with lash_length = 0. } in
  let (ml2, _) = build { c with lash_length = 2. } in
  check "lash_length adds/changes lash geometry"
    (Array.length ml2.Mesh.verts > Array.length ml0.Mesh.verts);
  check "lash_length out of range loud"
    (raises (fun () -> build { c with lash_length = 3. }));
  save path { c with brow_width = 1.7; lash_length = 0.5 };
  let back_b = load path in
  check "roundtrip brow_width/lash_length"
    (back_b.brow_width = 1.7 && back_b.lash_length = 0.5);

  (* blink articulation: margins meet, eyeball still *)
  let eye_only lid =
    let (mm, _) = build { default with
                          preset = Some "young_asian_female";
                          eyes = true; lid_close = lid } in
    mm.Mesh.verts in
  let ev0 = eye_only 0. and evh = eye_only 0.5
  and ev1 = eye_only 1. in
  (* layout per eye: ball+iris 763, upper lid 100,
     lower lid 100, lashes 210; margin centre = row0
     arc centre (index 12), lower at +100+12 *)
  let margin_gap vs =
    let base = 4497 + 763 in
    Math.len (Math.sub vs.(base + 12) vs.(base + 112)) in
  check "blink margins meet at lid_close=1"
    (margin_gap ev1 < 0.001
     && margin_gap evh < margin_gap ev0
     && margin_gap ev0 > 0.01);
  check "blink eyeball+skin bit-identical"
    (Array.sub ev0 0 (4497 + 763)
     = Array.sub ev1 0 (4497 + 763));
  check "blink lashes follow upper lid"
    (Array.sub ev0 (4497 + 763 + 200) 210
     <> Array.sub ev1 (4497 + 763 + 200) 210);
  check "lid_close out of range loud"
    (raises (fun () -> build { c with lid_close = 1.5 }));
  let (mblink, _) = build { c with pose = "blink" } in
  let (mopen, _) = build c in
  check "pose blink closes lids"
    (mblink.Mesh.verts <> mopen.Mesh.verts);
  save path { c with lid_close = 0.7 };
  check "roundtrip lid_close" ((load path).lid_close = 0.7);

  (* hair groom: density/noise/subdiv, short style *)
  let hair_only style density noise subdiv =
    let (mm, _) = build { default with
                          preset = Some "young_asian_female";
                          hair = style; hair_density = density;
                          hair_noise = noise;
                          hair_subdiv = subdiv } in
    mm in
  List.iter (fun style ->
    let m1 = hair_only style 1. 0.3 2 in
    let m2 = hair_only style 2. 0.3 2 in
    let m3 = hair_only style 1. 0. 2 in
    let m4 = hair_only style 1. 0.3 1 in
    check ("hair groom params act: " ^ style)
      (Array.length m2.Mesh.verts > Array.length m1.Mesh.verts
       && m3.Mesh.verts <> m1.Mesh.verts
       && Array.length m1.Mesh.verts
          > Array.length m4.Mesh.verts);
    let m1b = hair_only style 1. 0.3 2 in
    check ("hair groom deterministic: " ^ style)
      (m1.Mesh.verts = m1b.Mesh.verts))
    [ "short"; "long"; "ponytail" ];
  check "hair_density out of range loud"
    (raises (fun () -> build { c with hair_density = 9. }));
  check "hair_noise out of range loud"
    (raises (fun () -> build { c with hair_noise = -0.1 }));
  check "hair_subdiv out of range loud"
    (raises (fun () -> build { c with hair_subdiv = 0 }));
  save path { c with hair = "short"; hair_density = 1.6;
                     hair_noise = 0.8; hair_subdiv = 3 };
  let back_h = load path in
  check "roundtrip hair groom"
    (back_h.hair = "short" && back_h.hair_density = 1.6
     && back_h.hair_noise = 0.8 && back_h.hair_subdiv = 3);

  (* teeth arch-arc UV / tongue longitudinal UV *)
  let ((mtu, face_uv_t), _) =
    build_with_uv { default with
                    preset = Some "young_asian_female";
                    teeth = true; tongue = true } in
  let uv_arr = Array.of_list face_uv_t in
  (* skin faces 4468, upper 48, lower 48, tongue 224 *)
  let teeth_uv =
    Array.sub uv_arr 4468 96 |> Array.to_list
    |> List.concat in
  let tongue_uv =
    Array.sub uv_arr (4468 + 96) 224 |> Array.to_list
    |> List.concat in
  let uv_range uvs =
    List.fold_left (fun (a, b, cc, d) (u, v) ->
      (min a u, max b u, min cc v, max d v))
      (infinity, neg_infinity, infinity, neg_infinity) uvs in
  let (tu0, tu1, tv0, tv1) = uv_range teeth_uv in
  let (gu0, gu1, gv0, gv1) = uv_range tongue_uv in
  check "teeth arch UV spans u and v"
    (tu0 < 0.2 && tu1 > 0.8 && tv1 -. tv0 > 0.5);
  check "tongue UV spans u and v"
    (gu1 -. gu0 > 0.5 && gv1 -. gv0 > 0.5);
  (* arch probe: same-x front vs molar verts differ in u
     (bbox UV would give them the same u) *)
  let arch_diff = ref 0. in
  let teeth_verts =
    Array.sub mtu.Mesh.verts 4497 136 in
  let teeth_corner_uv = Array.of_list teeth_uv in
  (* corner uv order follows helper faces, not verts;
     use per-face first corner against its first vert *)
  let teeth_faces =
    List.filteri (fun i _ -> i >= 4468 && i < 4468 + 96)
      mtu.Mesh.faces in
  let samples =
    List.mapi (fun fi f ->
      (mtu.Mesh.verts.(List.hd f),
       fst (List.hd (List.nth face_uv_t (4468 + fi)))))
      teeth_faces in
  ignore teeth_verts; ignore teeth_corner_uv;
  List.iter (fun (a, ua) ->
    List.iter (fun (b, ub) ->
      if abs_float (a.Math.x -. b.Math.x) < 0.001
         && abs_float (a.Math.y -. b.Math.y) > 0.01 then
        arch_diff := max !arch_diff (abs_float (ua -. ub)))
      samples) samples;
  check "teeth u follows arch, not bbox x" (!arch_diff > 0.05);

  (* generic OBJ export carries vt on every face *)
  let box = Mesh.make_box 0.2 0.1 0.3 in
  let obj_generic = Export.obj [ ("box", box) ] in
  let lines = String.split_on_char '\n' obj_generic in
  let count_p p =
    List.length (List.filter (fun l ->
      String.length l >= String.length p
      && String.sub l 0 (String.length p) = p) lines) in
  check "generic OBJ planar vt full coverage"
    (count_p "vt " = Array.length box.Mesh.verts
     && List.for_all (fun l ->
          String.length l < 2 || String.sub l 0 2 <> "f "
          || String.contains l '/') lines);
  let quad_uv =
    List.map (fun f -> List.map (fun _ -> (0.25, 0.75)) f)
      box.Mesh.faces in
  let obj_uv =
    Export.obj_with_uv [ ("box", box, Some quad_uv) ] in
  let lines2 = String.split_on_char '\n' obj_uv in
  check "obj_with_uv corner vt count = face corners"
    (List.length (List.filter (fun l ->
       String.length l >= 3 && String.sub l 0 3 = "vt ")
       lines2)
     = List.fold_left (fun a f -> a + List.length f) 0
         box.Mesh.faces);

  if !failures > 0 then begin
    Printf.printf "%d FAILURES\n" !failures; exit 1
  end else print_endline "MPFB_CHARACTER_TEST_OK"
