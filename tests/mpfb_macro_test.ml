(* mpfb_macro_test.ml -- macrodetails + expression layer checks.
   Build: ocamlopt -O3 -I src -ccopt -O3 -ccopt -ffp-contract=off
     -o mpfb_macro_test unix.cmxa src/math.ml src/morph.ml
     src/mpfb_macro.ml src/morph_kernel.c tests/mpfb_macro_test.ml
     -cclib -lpthread
   Run from repo root (uses assets/mpfb/targets if present). *)
open Mpfb_macro

let failures = ref 0
let check name cond =
  if cond then Printf.printf "ok   %s\n" name
  else (incr failures; Printf.printf "FAIL %s\n" name)

let approx a b = abs_float (a -. b) < 1e-9
let sum_w l = List.fold_left (fun s (_, _, w) -> s +. w) 0. l
let fam_sum fam l =
  List.fold_left (fun s (f, _, w) -> if f = fam then s +. w else s) 0. l

let () =
  (* age slider <-> years sculpt points *)
  check "age 0 = 1y" (approx (age_years 0.) 1.);
  check "age .1875 = 11y" (approx (age_years 0.1875) 11.);
  check "age .5 = 25y" (approx (age_years 0.5) 25.);
  check "age 1 = 90y" (approx (age_years 1.) 90.);
  check "25y -> .5" (approx (age_of_years 25.) 0.5);
  check "age roundtrip" (approx (age_of_years (age_years 0.73)) 0.73);

  (* tent weights sum to 1 inside the sculpt range *)
  let tent_sum pts x =
    List.fold_left (fun s (_, w) -> s +. w) 0. (tent pts x) in
  let age_pts = [ (0., "baby"); (0.1875, "child"); (0.5, "young");
                  (1., "old") ] in
  check "age tent sums 1"
    (List.for_all (fun x -> approx (tent_sum age_pts x) 1.)
       [ 0.; 0.1; 0.1875; 0.34; 0.5; 0.75; 1. ]);
  check "age .34 splits child/young"
    (match tent age_pts 0.34375 with
     | [ ("child", a); ("young", b) ] -> approx a 0.5 && approx b 0.5
     | _ -> false);

  (* default params: race+universal families each sum to 1,
     breast scaled by female weight 0.5, height/proportions 0 *)
  let d = macro_targets default_params in
  check "default race sum 1" (approx (fam_sum Race d) 1.);
  check "default universal sum 1" (approx (fam_sum Universal d) 1.);
  check "default breast sum .5" (approx (fam_sum Breast d) 0.5);
  check "default height none" (approx (fam_sum Height d) 0.);
  check "default proportions none" (approx (fam_sum Proportions d) 0.);
  check "default names"
    (List.exists (fun (_, n, w) ->
       n = "macrodetails/caucasian-female-young" && approx w 0.5) d
     && List.exists (fun (_, n, w) ->
       n = "macrodetails/universal-male-young-averagemuscle-averageweight"
       && approx w 0.5) d);

  (* extremes: male old max muscle/weight -> single universal target *)
  let p = { default_params with gender = 1.; age = 1.; muscle = 1.;
            weight = 1.; african = 1.; caucasian = 0. } in
  let t = macro_targets p in
  check "extreme universal single"
    (List.filter (fun (f, _, _) -> f = Universal) t
     = [ (Universal,
          "macrodetails/universal-male-old-maxmuscle-maxweight", 1.) ]);
  check "extreme race african-male-old"
    (List.exists (fun (_, n, w) ->
       n = "macrodetails/african-male-old" && approx w 1.) t);
  check "male: no breast" (approx (fam_sum Breast t) 0.);

  (* race mix normalizes *)
  let p = { default_params with african = 1.; asian = 1.;
            caucasian = 2. } in
  check "race mix sum 1" (approx (fam_sum Race (macro_targets p)) 1.);

  (* height/proportions neutral at .5, full at ends *)
  let p = { default_params with height = 1.; proportions = 0. } in
  let t = macro_targets p in
  check "height max sum 1" (approx (fam_sum Height t) 1.);
  check "proportions uncommon sum 1"
    (approx (fam_sum Proportions t) 1.);

  (* spec parsing incl. age years *)
  let p = parse_params "gender=1,age=25y,weight=0.8" in
  check "spec parse"
    (approx p.gender 1. && approx p.age 0.5 && approx p.weight 0.8);
  check "spec bad name loud"
    (try ignore (parse_params "bogus=1"); false
     with Morph.Morph_error _ -> true);
  check "spec bad number loud"
    (try ignore (parse_params "gender=x"); false
     with Morph.Morph_error _ -> true);

  (* registry resolution against shipped assets, if present *)
  if Sys.file_exists "assets/mpfb/targets" then begin
    let reg = Morph.load_dir "assets/mpfb/targets" in
    (* young male, average muscle, max weight: universal target
       is shipped; race/breast/height are not in the head subset
       and must be reported missing, not dropped *)
    let p = { default_params with gender = 1.; weight = 1. } in
    let (applied, missing) = resolve reg p in
    check "assets: universal-male-young-avg-max applied"
      (List.exists (fun (n, w) ->
         n = "universal-male-young-averagemuscle-maxweight"
         && approx w 1.) applied);
    check "assets: race reported missing"
      (List.exists (fun (f, _, _) -> f = Race) missing);
    (* weight interpolation between shipped min/average/max *)
    let p = { default_params with gender = 1.; weight = 0.75 } in
    let (applied, _) = resolve reg p in
    check "assets: weight .75 half maxweight, average is identity"
      (List.exists (fun (n, w) ->
         n = "universal-male-young-averagemuscle-maxweight"
         && approx w 0.5) applied);
    (* expression presets resolve on shipped detail targets *)
    let (applied, missing) = expression reg "smile" 1. in
    check "smile applied, none missing"
      (List.length applied = 3 && missing = []);
    check "unknown expression loud"
      (try ignore (expression reg "bogus" 1.); false
       with Morph.Morph_error _ -> true);
    (* end-to-end eval on synthetic base *)
    let base = Array.make (3 * 20000) 0. in
    let (out, _, expr_missing) =
      eval_spec reg ~base ~macro:"gender=1,age=25y,weight=0.9"
        ~expr:"smile" ~intensity:0.8 () in
    check "eval_spec moves verts, expr complete"
      (expr_missing = [] && Array.exists (fun f -> f <> 0.) out)
  end else
    Printf.printf "skip asset checks (assets/mpfb/targets absent)\n";

  if !failures > 0 then (Printf.printf "%d FAILURES\n" !failures; exit 1)
  else Printf.printf "all ok\n"
