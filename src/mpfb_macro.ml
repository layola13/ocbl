(* mpfb_macro.ml -- MPFB macrodetails + expression layer (thread 4/8).

   Clean-room reimplementation of the MakeHuman/MPFB macro model
   from its public specification: high-level phenotype sliders
   (gender/age/muscle/weight/height/proportions, breast
   cupsize/firmness, race mix african/asian/caucasian), each in
   [0,1], are turned into weights over pre-sculpted macro targets
   by a product of tent (hat) functions: for every axis, a target
   sculpted at slider value v contributes weight 1 at v, falling
   linearly to 0 at the neighbouring sculpted values; the weight
   of a combination target is the product over axes.  Target data
   itself is CC0 (MakeHuman system assets); no MPFB (GPL) code is
   copied.  Evaluation goes through Morph (src/morph.ml).

   Axis sculpt points (MakeHuman macrodetails):
     gender      female 0, male 1
     age         baby 0 (1y), child 0.1875 (11y), young 0.5 (25y),
                 old 1 (90y)
     muscle      min 0, average 0.5, max 1
     weight      min 0, average 0.5, max 1
     cupsize     min 0, average 0.5, max 1   (female only)
     firmness    min 0, average 0.5, max 1   (female only)
     height      min 0, max 1 (no target at 0.5)
     proportions uncommon 0, ideal 1 (no target at 0.5)

   Combination target families generated:
     macrodetails/<race>-<gender>-<age>
     macrodetails/universal-<gender>-<age>-<muscle>muscle-<weight>weight
     breast/female-<age>-<muscle>muscle-<weight>weight-<cup>cup-<firm>firmness
     height/<gender>-<age>-<muscle>muscle-<weight>weight-<height>height
     proportions/<gender>-<age>-<muscle>muscle-<weight>weight-<prop>proportions

   Only targets actually present in the registry are applied;
   missing ones are reported (never silently dropped): the caller
   gets (applied, missing) and decides.  With [renormalize:true]
   the applied weights of each family are rescaled so the family
   sums to its intended total -- needed while the shipped asset
   subset only carries part of a family (e.g. universal-young
   cross terms).  Default is no renormalization: weights are the
   true MPFB weights.

   Expressions: MPFB drives shape keys from expression units
   (faceunits01 / expression/units/<race>/... in the full asset
   set).  Those unit targets are not in the current head asset
   subset, so this layer provides (a) dynamic discovery: any
   registry target under "expression/" is exposed by unit name,
   and (b) named presets composed from the detail targets that
   ARE shipped (mouth angles, dimples, laugh lines, brows), so
   AI callers get smile/sad/angry/surprised today and unit-level
   control when the data lands. *)

type params = {
  gender : float;      (* 0 female .. 1 male *)
  age : float;         (* 0 baby .. 0.1875 child .. 0.5 young .. 1 old *)
  muscle : float;
  weight : float;
  height : float;
  proportions : float;
  cupsize : float;
  firmness : float;
  african : float;
  asian : float;
  caucasian : float;
}

let default_params = {
  gender = 0.5; age = 0.5; muscle = 0.5; weight = 0.5;
  height = 0.5; proportions = 0.5; cupsize = 0.5; firmness = 0.5;
  african = 0.; asian = 0.; caucasian = 1.;
}

let clamp01 = Morph.clamp01

let normalize p =
  { gender = clamp01 p.gender; age = clamp01 p.age;
    muscle = clamp01 p.muscle; weight = clamp01 p.weight;
    height = clamp01 p.height; proportions = clamp01 p.proportions;
    cupsize = clamp01 p.cupsize; firmness = clamp01 p.firmness;
    african = clamp01 p.african; asian = clamp01 p.asian;
    caucasian = clamp01 p.caucasian }

(* age slider <-> years, piecewise linear through the sculpt points *)
let age_points = [ (0., 1.); (0.1875, 11.); (0.5, 25.); (1., 90.) ]

let interp points x =
  let rec go = function
    | (x0, y0) :: ((x1, y1) :: _ as rest) ->
        if x <= x1 then
          if x1 = x0 then y0
          else y0 +. (y1 -. y0) *. (x -. x0) /. (x1 -. x0)
        else go rest
    | [ (_, y) ] -> y
    | [] -> 0.
  in
  go points

let age_years age = interp age_points (clamp01 age)

let age_of_years years =
  interp (List.map (fun (a, y) -> (y, a)) age_points) years
  |> clamp01

(* tent weights over sculpt points [(value,label)]: weight 1 at the
   point, linear to 0 at neighbours, 0 outside.  Points must be
   sorted; endpoints hold weight 1 beyond the range end. *)
let tent points x =
  let x = clamp01 x in
  let arr = Array.of_list points in
  let n = Array.length arr in
  List.filter_map (fun i ->
    let (v, label) = arr.(i) in
    let w =
      if x = v then 1.
      else if x < v then
        if i = 0 then 1.
        else
          let (pv, _) = arr.(i - 1) in
          if x <= pv then 0. else (x -. pv) /. (v -. pv)
      else (* x > v *)
        if i = n - 1 then 1.
        else
          let (nv, _) = arr.(i + 1) in
          if x >= nv then 0. else (nv -. x) /. (nv -. v)
    in
    if w > 1e-9 then Some (label, w) else None)
    (List.init n (fun i -> i))

let gender_axis p = tent [ (0., "female"); (1., "male") ] p.gender
let age_axis p =
  tent [ (0., "baby"); (0.1875, "child"); (0.5, "young"); (1., "old") ]
    p.age
let muscle_axis p =
  tent [ (0., "minmuscle"); (0.5, "averagemuscle"); (1., "maxmuscle") ]
    p.muscle
let weight_axis p =
  tent [ (0., "minweight"); (0.5, "averageweight"); (1., "maxweight") ]
    p.weight
let cup_axis p =
  tent [ (0., "mincup"); (0.5, "averagecup"); (1., "maxcup") ] p.cupsize
let firm_axis p =
  tent [ (0., "minfirmness"); (0.5, "averagefirmness");
         (1., "maxfirmness") ] p.firmness
(* height/proportions have no sculpt at 0.5: weight is distance
   from the neutral middle, so 0.5 contributes nothing. *)
let height_axis p =
  if p.height < 0.5 then [ ("minheight", (0.5 -. p.height) *. 2.) ]
  else if p.height > 0.5 then [ ("maxheight", (p.height -. 0.5) *. 2.) ]
  else []
let proportions_axis p =
  if p.proportions < 0.5
  then [ ("uncommonproportions", (0.5 -. p.proportions) *. 2.) ]
  else if p.proportions > 0.5
  then [ ("idealproportions", (p.proportions -. 0.5) *. 2.) ]
  else []

(* cartesian product of axes -> (labels, product weight) *)
let combine axes =
  List.fold_left (fun acc axis ->
    List.concat_map (fun (labels, w) ->
      List.map (fun (label, aw) -> (label :: labels, w *. aw)) axis) acc)
    [ ([], 1.) ] axes
  |> List.map (fun (labels, w) -> (List.rev labels, w))
  |> List.filter (fun (_, w) -> w > 1e-9)

type family = Race | Universal | Breast | Height | Proportions

let family_name = function
  | Race -> "race" | Universal -> "universal" | Breast -> "breast"
  | Height -> "height" | Proportions -> "proportions"

(* All (family, target name, weight) the params ask for, before
   registry resolution.  Race weights are normalized to sum 1
   (all-zero race falls back to caucasian, the MPFB default). *)
let macro_targets p0 =
  let p = normalize p0 in
  let race_total = p.african +. p.asian +. p.caucasian in
  let races =
    if race_total <= 1e-9 then [ ("caucasian", 1.) ]
    else
      List.filter (fun (_, w) -> w > 1e-9)
        [ ("african", p.african /. race_total);
          ("asian", p.asian /. race_total);
          ("caucasian", p.caucasian /. race_total) ]
  in
  let g = gender_axis p and a = age_axis p in
  let m = muscle_axis p and w = weight_axis p in
  let race =
    combine [ races; g; a ]
    |> List.map (fun (l, wt) ->
         (Race, "macrodetails/" ^ String.concat "-" l, wt))
  in
  let universal =
    combine [ g; a; m; w ]
    |> List.map (fun (l, wt) ->
         (Universal, "macrodetails/universal-" ^ String.concat "-" l, wt))
  in
  (* breast family is female-only: scaled by female weight *)
  let female_w = 1. -. p.gender in
  (* breast/proportions sculpts start at child: the baby
     age component fades out instead of naming targets
     upstream does not ship *)
  let a_child = List.filter (fun (l, _) -> l <> "baby") a in
  let breast =
    if female_w <= 1e-9 then []
    else
      combine [ a_child; m; w; cup_axis p; firm_axis p ]
      |> List.map (fun (l, wt) ->
           (Breast, "breast/female-" ^ String.concat "-" l,
            wt *. female_w))
  in
  let height =
    combine [ g; a; m; w; height_axis p ]
    |> List.map (fun (l, wt) ->
         (Height, "height/" ^ String.concat "-" l, wt))
  in
  let proportions =
    combine [ g; a_child; m; w; proportions_axis p ]
    |> List.map (fun (l, wt) ->
         (Proportions, "proportions/" ^ String.concat "-" l, wt))
  in
  race @ universal @ breast @ height @ proportions

(* Resolve against a Morph registry.  A name resolves by full
   path or by bare basename (Morph.load_dir registers both).
   Returns (applied (name,weight) list, missing (family,name,weight)). *)
let resolve reg ?(renormalize = false) p =
  let wanted = macro_targets p in
  let applied = ref [] and missing = ref [] in
  List.iter (fun (fam, name, wt) ->
    let base = Filename.basename name in
    (* universal average-muscle/average-weight is the base mesh
       itself: identity, no target file exists or is needed *)
    if (fam = Universal
        && Morph.has_suffix name "averagemuscle-averageweight")
       || (fam = Breast
           && Morph.has_suffix name
                "averagecup-averagefirmness")
    then () (* average cup/firmness breast is the base identity
               for every muscle/weight (upstream ships no file) *)
    else if Hashtbl.mem reg name then applied := (fam, name, wt) :: !applied
    else if Hashtbl.mem reg base then
      applied := (fam, base, wt) :: !applied
    else missing := (fam, name, wt) :: !missing) wanted;
  let applied = List.rev !applied and missing = List.rev !missing in
  let applied =
    if not renormalize then applied
    else
      (* rescale each family so applied sums to wanted family sum *)
      let sum l fam =
        List.fold_left (fun s (f, _, wt) ->
          if f = fam then s +. wt else s) 0. l in
      List.map (fun (fam, name, wt) ->
        let have = sum applied fam and want = sum wanted fam in
        if have > 1e-9 && want > have
        then (fam, name, wt *. want /. have)
        else (fam, name, wt)) applied
  in
  (List.map (fun (_, n, wt) -> (n, wt)) applied, missing)

(* Evaluate macro params on a flat base vertex array.
   Returns (verts, missing). *)
let eval reg ?(renormalize = false) ~base p () =
  let (applied, missing) = resolve reg ~renormalize p in
  let weighted =
    List.map (fun (n, wt) -> (Morph.registry_find reg n, wt)) applied in
  (Morph.eval ~base weighted, missing)

(* ---------- AI-facing spec: "gender=1,age=25y,weight=0.8" ----------
   age accepts slider value or years with y suffix (age=25y).
   race accepts african/asian/caucasian weights individually. *)
let parse_params spec =
  let p = ref default_params in
  if String.trim spec <> "" then
    List.iter (fun part ->
      let part = String.trim part in
      match String.index_opt part '=' with
      | None -> Morph.error "macro spec item %S: expected name=value" part
      | Some i ->
          let name = String.trim (String.sub part 0 i) in
          let vs = String.trim
              (String.sub part (i + 1) (String.length part - i - 1)) in
          let num s =
            match float_of_string_opt s with
            | Some f when f = f && f <> infinity && f <> neg_infinity -> f
            | _ -> Morph.error "macro spec %S: bad number %S" name s in
          let v =
            if name = "age" && String.length vs > 0
               && vs.[String.length vs - 1] = 'y'
            then age_of_years (num (String.sub vs 0 (String.length vs - 1)))
            else num vs in
          p := (match name with
            | "gender" -> { !p with gender = v }
            | "age" -> { !p with age = v }
            | "muscle" -> { !p with muscle = v }
            | "weight" -> { !p with weight = v }
            | "height" -> { !p with height = v }
            | "proportions" -> { !p with proportions = v }
            | "cupsize" -> { !p with cupsize = v }
            | "firmness" -> { !p with firmness = v }
            | "african" -> { !p with african = v }
            | "asian" -> { !p with asian = v }
            | "caucasian" -> { !p with caucasian = v }
            | _ -> Morph.error "unknown macro parameter %S" name))
      (String.split_on_char ',' spec);
  normalize !p

let params_to_string p =
  Printf.sprintf
    "gender=%.3f,age=%.3f(%.0fy),muscle=%.3f,weight=%.3f,height=%.3f,\
     proportions=%.3f,cupsize=%.3f,firmness=%.3f,african=%.3f,\
     asian=%.3f,caucasian=%.3f"
    p.gender p.age (age_years p.age) p.muscle p.weight p.height
    p.proportions p.cupsize p.firmness p.african p.asian p.caucasian

(* ---------- expressions ---------- *)

(* Unit targets shipped under expression/ as
   expression/<race>-<unit> (34 units x 3 races, CC0),
   exposed by bare unit name. *)
let expression_units reg =
  Morph.registry_names reg
  |> List.filter (fun n ->
       String.length n > 11 && String.sub n 0 11 = "expression/")
  |> List.map (fun n -> (Filename.basename n, n))

let unit_names reg =
  expression_units reg
  |> List.map (fun (base, _) ->
       match String.index_opt base '-' with
       | Some i -> String.sub base (i + 1) (String.length base - i - 1)
       | None -> base)
  |> List.sort_uniq compare

(* units spec "eye-left-closure=0.8,mouth-open=0.5" with race
   weights [(race, weight)] -> weighted target list.  Unknown
   unit names are a loud error listing what is shipped. *)
let unit_weights reg races spec =
  let have = unit_names reg in
  if String.trim spec = "" then []
  else
    String.split_on_char ',' spec
    |> List.concat_map (fun part ->
         let part = String.trim part in
         match String.index_opt part '=' with
         | None -> Morph.error "units item %S: expected name=value" part
         | Some i ->
             let name = String.trim (String.sub part 0 i) in
             let vs = String.trim
                 (String.sub part (i + 1)
                    (String.length part - i - 1)) in
             let v = match float_of_string_opt vs with
               | Some f when f >= 0. && f <= 2. -> f
               | _ -> Morph.error
                        "units %S: value %S outside 0..2" name vs in
             if not (List.mem name have) then
               Morph.error "unknown expression unit %S (have: %s)"
                 name (String.concat ", " have);
             List.filter_map (fun (race, rw) ->
               let full = "expression/" ^ race ^ "-" ^ name in
               if rw > 1e-9 && Hashtbl.mem reg full
               then Some (full, clamp01 (v *. rw))
               else None) races)

(* Named presets composed from shipped detail targets.
   Weights are at intensity 1; scale linearly, clamp per target. *)
let expression_presets = [
  ("neutral", []);
  ("smile", [ ("mouth-angles-up", 0.7); ("mouth-dimples-in", 0.5);
              ("mouth-laugh-lines-in", 0.4) ]);
  ("grin", [ ("mouth-angles-up", 1.0); ("mouth-dimples-in", 0.8);
             ("mouth-laugh-lines-in", 0.7);
             ("mouth-scale-horiz-incr", 0.3) ]);
  ("sad", [ ("mouth-angles-down", 0.7);
            ("eyebrows-angle-up", 0.4) ]);
  ("angry", [ ("eyebrows-angle-down", 0.8);
              ("eyebrows-trans-down", 0.5);
              ("mouth-angles-down", 0.4) ]);
  ("surprised", [ ("eyebrows-trans-up", 0.8);
                  ("mouth-scale-vert-incr", 0.4) ]);
  ("frown", [ ("mouth-angles-down", 0.6);
              ("mouth-laugh-lines-in", 0.3) ]);
]

let expression_names = List.map fst expression_presets

(* Resolve a preset at [intensity] (0..1, may exceed for
   exaggeration; per-target weight clamped to [0,1] by Morph
   spec convention -- here we clamp explicitly).
   Returns (applied, missing names). *)
let expression reg name intensity =
  match List.assoc_opt name expression_presets with
  | None ->
      Morph.error "unknown expression %S (have: %s)" name
        (String.concat ", " expression_names)
  | Some items ->
      let applied = ref [] and missing = ref [] in
      List.iter (fun (n, wt) ->
        if Hashtbl.mem reg n
        then applied := (n, clamp01 (wt *. intensity)) :: !applied
        else missing := n :: !missing) items;
      (List.rev !applied, List.rev !missing)

(* Full AI entry: macro spec + expression -> weighted target list
   ready for Morph.eval, plus everything that was missing. *)
let eval_spec reg ?(renormalize = false) ~base ~macro ~expr ~intensity () =
  let p = parse_params macro in
  let (macro_applied, macro_missing) = resolve reg ~renormalize p in
  let (expr_applied, expr_missing) =
    if expr = "" || expr = "neutral" then ([], [])
    else expression reg expr intensity in
  let weighted =
    List.map (fun (n, wt) -> (Morph.registry_find reg n, wt))
      (macro_applied @ expr_applied) in
  (Morph.eval ~base weighted, macro_missing, expr_missing)
