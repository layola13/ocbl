(* test_gate.ml -- synthetic tests for src/gate.ml.
   Build: ocamlopt -I src -o /tmp/test_gate src/gate.ml bench/test_gate.ml
   (run from plugin root; gate.ml is dependency-free) *)
let fails = ref 0
let check name cond =
  if cond then Printf.printf "ok %s\n" name
  else begin incr fails; Printf.printf "FAIL %s\n" name end

let box lo hi = { Gate.lo; hi }
let cube name cx cy cz s =
  let h = s /. 2. in
  let v dx dy dz = (cx+.dx, cy+.dy, cz+.dz) in
  let quads =
    [ (v (-.h) (-.h) h, v h (-.h) h, v h h h, v (-.h) h h);
      (v (-.h) (-.h) (-.h), v (-.h) h (-.h), v h h (-.h),
       v h (-.h) (-.h));
      (v (-.h) (-.h) (-.h), v h (-.h) (-.h), v h (-.h) h,
       v (-.h) (-.h) h);
      (v (-.h) h (-.h), v (-.h) h h, v h h h, v h h (-.h));
      (v (-.h) (-.h) (-.h), v (-.h) (-.h) h, v (-.h) h h,
       v (-.h) h (-.h));
      (v h (-.h) (-.h), v h h (-.h), v h h h, v h (-.h) h) ] in
  { Gate.name;
    bbox = box (cx-.h, cy-.h, cz-.h) (cx+.h, cy+.h, cz+.h);
    tris = List.concat_map (fun (a,b,c,d) -> [(a,b,c);(a,c,d)])
             quads }

let () =
  (* spec parse: all line kinds + loud errors *)
  let spec = Gate.parse_spec_text
    "camera fov=36 az=4 el=17 dist=1.55 cx=0.50 cy=0.52\n\
     part body 0.3 0.4 0.7 0.86\n\
     missing cup 0.84 0.4 1.0 0.6\n\
     poly 0.3,0.86 0.7,0.86 0.7,0.4 0.3,0.4\n\
     anchor part=body size=0.23 unit=m\n\
     material body kind=glaze uv=cylindrical layers=base+band\n" in
  check "spec parts" (List.length spec.Gate.parts = 1);
  check "spec poly" (List.length spec.Gate.poly = 4);
  check "spec anchor" (spec.Gate.anchor <> None);
  check "spec bad line loud"
    (try ignore (Gate.parse_spec_text "bogus x\n"); false
     with Failure _ -> true);
  check "spec no parts loud"
    (try ignore (Gate.parse_spec_text "camera fov=30\n"); false
     with Failure _ -> true);
  (* iou / keypoint identities *)
  let b = { Gate.x0=0.3; y0=0.4; x1=0.7; y1=0.86 } in
  check "iou self=1" (Gate.iou2 b b = 1.);
  check "key self=1" (Gate.keypoint_score b b = 1.);
  (* perfect model: project its box, feed back as reference,
     sketch+coarse must pass >=95 *)
  let model = [cube "body" 0. 0. 0.25 0.5] in
  let cam = { Gate.fov=36.; az=0.; el=10.; dist=1.6;
              cx=0.5; cy=0.5 } in
  let pb = match Gate.project_box cam (0.,0.,0.25) (4./.3.)
             (List.hd model).Gate.bbox with
    | Some b -> b | None -> failwith "project" in
  let spec2 = { spec with
    Gate.cam0 = cam;
    parts = [("body", pb)];
    missing = [];
    poly = [(pb.Gate.x0,pb.Gate.y1); (pb.Gate.x1,pb.Gate.y1);
            (pb.Gate.x1,pb.Gate.y0); (pb.Gate.x0,pb.Gate.y0)] } in
  let r = Gate.run ~stage:Gate.All ~spec:spec2 ~model ~img:None in
  Printf.printf "%s" r.Gate.report;
  check "perfect sketch >=95" (r.Gate.sketch >= 95.);
  check "perfect coarse reported" (r.Gate.coarse > 0.);
  (* wrong model: half size, shifted -> sketch fails, coarse
     blocked in All mode *)
  (* two parts: relative layout cannot be camera-compensated *)
  let spec2 = { spec2 with Gate.parts =
    spec2.Gate.parts @ [("lid", { Gate.x0=0.40; y0=0.10; x1=0.60; y1=0.25 })] } in
  let model = model @ [cube "lid" 0. 0. 0.58 0.2] in
  let r1b = Gate.run ~stage:Gate.Sketch ~spec:spec2 ~model ~img:None in
  check "two-part sketch sane" (r1b.Gate.sketch > 50.);
  let bad = [cube "body" 0. 0. 0.25 0.5; cube "lid" 0.45 0. 0.35 0.2] in
  let r2 = Gate.run ~stage:Gate.All ~spec:spec2 ~model:bad
             ~img:None in
  Printf.printf "%s" r2.Gate.report;
  check "bad sketch <95" (r2.Gate.sketch < 95.);
  check "bad not passed" (not r2.Gate.passed);
  check "bad coarse blocked" (r2.Gate.coarse < 0.);
  check "redo guidance" (String.length r2.Gate.report > 0 &&
    (try ignore (String.index r2.Gate.report 'R'); true
     with Not_found -> false));
  (* children union: knob matches knob+knob_stem *)
  let kids = [cube "knob" 0. 0. 0.5 0.06;
              cube "knob_stem" 0. 0. 0.44 0.04] in
  (match Gate.part_for kids "knob" with
   | Some p ->
       let (_,_,lz) = p.Gate.bbox.Gate.lo in
       check "knob union" (lz < 0.43)
   | None -> check "knob union" false);
  (* material scaffold on synthetic image *)
  let img = { Gate.w = 64; h = 48;
              px = Bytes.make (64*48*3) '\240' } in
  let spec3 = { spec2 with Gate.parts =
    [("body", { Gate.x0=0.1; y0=0.1; x1=0.9; y1=0.9 })] } in
  let r3 = Gate.run ~stage:Gate.Material ~spec:spec3
             ~model ~img:(Some img) in
  Printf.printf "%s" r3.Gate.report;
  check "material scaffold" (String.length r3.Gate.report > 100);
  if !fails > 0 then begin
    Printf.printf "%d FAILURES\n" !fails; exit 1
  end else print_endline "ALL PASS"
