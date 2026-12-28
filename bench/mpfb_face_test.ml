(* Standalone test: ocamlopt -o /tmp/mpfb_face_test \
     src/mpfb_face.ml bench/mpfb_face_test.ml && /tmp/mpfb_face_test
   Uses synthetic target names in the real MPFB naming shape;
   no upstream data files needed. *)
open Mpfb_face

let failures = ref 0
let check name cond =
  if cond then Printf.printf "ok %s\n" name
  else begin incr failures; Printf.printf "FAIL %s\n" name end

let entries =
  [ (Nose, "nose/nose-width1-incr.target", "nose-width1-incr");
    (Nose, "nose/nose-width1-decr.target", "nose-width1-decr");
    (Nose, "nose/nose-hump-incr.target", "nose-hump-incr");
    (Nose, "nose/nose-hump-decr.target", "nose-hump-decr");
    (Mouth, "mouth/mouth-lowerlip-volume-incr.target",
     "mouth-lowerlip-volume-incr");
    (Mouth, "mouth/mouth-lowerlip-volume-decr.target",
     "mouth-lowerlip-volume-decr");
    (Mouth, "mouth/mouth-angles-down.target", "mouth-angles-down");
    (Chin, "chin/chin-prominent-incr.target", "chin-prominent-incr");
    (Chin, "chin/chin-prominent-decr.target", "chin-prominent-decr");
    (Chin, "chin/chin-triangle.target", "chin-triangle");
    (Eyes, "eyes/l-eye-scale-incr.target", "l-eye-scale-incr");
    (Eyes, "eyes/l-eye-scale-decr.target", "l-eye-scale-decr");
    (Eyes, "eyes/r-eye-scale-incr.target", "r-eye-scale-incr");
    (Eyes, "eyes/r-eye-scale-decr.target", "r-eye-scale-decr");
    (Forehead, "forehead/forehead-temple-incr.target",
     "forehead-temple-incr");
    (Forehead, "forehead/forehead-temple-decr.target",
     "forehead-temple-decr");
    (Head, "head/head-scale-horiz-incr.target",
     "head-scale-horiz-incr");
    (Head, "head/head-scale-horiz-decr.target",
     "head-scale-horiz-decr");
    (Head, "head/head-oval.target", "head-oval") ]

let () =
  let cat = build_catalog entries in
  Printf.printf "%s\n" (summary cat);
  check "six categories counted"
    (contains_sub (summary cat) "nose=4"
     && contains_sub (summary cat) "eyes=4"
     && contains_sub (summary cat) "forehead=2");
  let has n = find_param cat n <> None in
  check "nose.width1 bipolar" (has "nose.width1");
  check "nose.width alias" (has "nose.width");
  check "mouth.lowerlip_volume" (has "mouth.lowerlip_volume");
  check "chin.prominent" (has "chin.prominent");
  check "chin.triangle unipolar"
    (match find_param cat "chin.triangle" with
     | Some p -> not p.bipolar && p.lo = 0. | None -> false);
  check "eyes.scale symmetric + sides"
    (has "eyes.scale" && has "eyes.scale_left"
     && has "eyes.scale_right");
  check "forehead.temple" (has "forehead.temple");
  check "head.width from scale-horiz" (has "head.width");
  (* positive value -> incr target only *)
  (match resolve cat [("nose.width", 0.5)] with
   | Ok ([(f, w)], []) ->
       check "resolve +0.5 incr"
         (f = "nose/nose-width1-incr.target" && w = 0.5)
   | _ -> check "resolve +0.5 incr" false);
  (* negative value -> decr target at |v| *)
  (match resolve cat [("nose.width1", -0.25)] with
   | Ok ([(f, w)], []) ->
       check "resolve -0.25 decr"
         (f = "nose/nose-width1-decr.target" && w = 0.25)
   | _ -> check "resolve -0.25 decr" false);
  (* symmetric eyes drive both sides *)
  (match resolve cat [("eyes.scale", 0.3)] with
   | Ok (ws, []) -> check "eyes symmetric both" (List.length ws = 2)
   | _ -> check "eyes symmetric both" false);
  (match resolve cat [("eyes.scale_left", 0.3)] with
   | Ok ([(f, _)], []) ->
       check "eyes left only" (contains_sub f "l-eye")
   | _ -> check "eyes left only" false);
  (* zero = base mesh, no weights *)
  (match resolve cat [("head.width", 0.)] with
   | Ok ([], []) -> check "zero is base" true
   | _ -> check "zero is base" false);
  (* clamp with warning *)
  (match resolve cat [("chin.prominent", 2.5)] with
   | Ok ([(_, 1.)], [_]) -> check "clamp+warn" true
   | _ -> check "clamp+warn" false);
  (* unknown name: loud error with suggestions *)
  (match resolve cat [("nose.wdith", 0.5)] with
   | Error msg ->
       check "unknown loud+suggest"
         (contains_sub msg "unknown parameter nose.wdith"
          && contains_sub msg "nose.width1")
   | Ok _ -> check "unknown loud+suggest" false);
  (* discovery JSON *)
  let j = catalog_json cat in
  check "json interface"
    (contains_sub j "\"interface\":\"mpfb_face\""
     && contains_sub j "\"name\":\"nose.width1\""
     && contains_sub j "\"range\":[-1,1]");
  (* scan: missing dirs loud, present dirs classified *)
  let root = Filename.temp_file "mpfb_face" "" in
  Sys.remove root; Unix.mkdir root 0o755;
  (match scan root with
   | Error msg -> check "scan missing loud"
       (contains_sub msg "missing target dirs")
   | Ok _ -> check "scan missing loud" false);
  List.iter (fun c ->
    Unix.mkdir (Filename.concat root (dir_of_category c)) 0o755)
    all_categories;
  let oc = open_out (Filename.concat root
                       "nose/nose-width1-incr.target") in
  close_out oc;
  (match scan root with
   | Ok cat2 -> check "scan ok"
       (find_param cat2 "nose.width1" <> None)
   | Error _ -> check "scan ok" false);
  (* antonym pair folds bipolar: mouth.angles up/down *)
  let cat3 = build_catalog
    [ (Mouth, "mouth-angles-up", "mouth-angles-up");
      (Mouth, "mouth-angles-down", "mouth-angles-down") ] in
  (match resolve cat3 [("mouth.angles", -0.4)] with
   | Ok ([("mouth-angles-down", w)], []) ->
       check "antonym down" (abs_float (w -. 0.4) < 1e-9)
   | _ -> check "antonym down" false);
  (* real imported data, when present *)
  if Sys.file_exists "assets/mpfb/targets" then
    (match scan "assets/mpfb/targets" with
     | Ok real ->
         Printf.printf "real: %s\n" (summary real);
         check "real 204 face targets"
           (List.length real.targets = 204);
         (match resolve real
            [("nose.width", 0.5); ("eyes.scale", -0.2);
             ("chin.prominent", 0.3); ("mouth.lowerlip_volume", 0.4);
             ("forehead.temple", -0.1); ("head.width", 0.2)] with
          | Ok (ws, []) ->
              Printf.printf "real resolve: %s\n"
                (String.concat ", "
                   (List.map (fun (f, w) ->
                      Printf.sprintf "%s=%.2f" f w) ws));
              check "real resolve nonempty" (ws <> [])
          | Ok (_, ws) -> check ("real resolve warns "
              ^ String.concat ";" ws) false
          | Error e -> check ("real resolve: " ^ e) false)
     | Error e -> check ("real scan: " ^ e) false);
  if !failures > 0 then begin
    Printf.printf "%d FAILURES\n" !failures; exit 1
  end else Printf.printf "ALL PASS\n"
